(* Tests for dwitter: pure functions first, then the store on a scratch
   database, then the LLM client and the whole pipeline against a fake
   OpenAI-compatible server (no real model needed). *)

open Dwitter
open Types

let check = Alcotest.check
let case name f = Alcotest.test_case name `Quick f

let temp_dir prefix =
  let d = Filename.temp_file prefix "" in
  Sys.remove d; Sys.mkdir d 0o755; d

let repeat n s = String.concat "" (List.init n (fun _ -> s))

(* --- Generate: chunking --- *)

let diagram = [
  case "diagrams: labels quoted, boxes without arrows dropped, blocks split out" (fun () ->
    (match Diagram.clean "flowchart LR\n    A[Rates (high)] --> B[Borrowing: costs]" with
     | Some d ->
       check Alcotest.bool ("quoted: " ^ d) true
         (Util.contains d {|"Rates (high)"|} && Util.contains d {|"Borrowing: costs"|})
     | None -> Alcotest.fail "dropped");
    check Alcotest.bool "no arrows" true (Diagram.clean "flowchart LR\n    A[\"One\"]\n    B[\"Two\"]" = None);
    let block n = "```mermaid\nflowchart LR\n    A --> " ^ n ^ "\n```" in
    let text, first = Diagram.split_out ("Prose.\n\n" ^ block "B" ^ "\n" ^ block "C") in
    check Alcotest.string "text" "Prose." text;
    check Alcotest.(option string) "first" (Some "flowchart LR\n    A --> B") first);
]

let generate = [
  case "repetition loops are caught in any language, and in diagram code" (fun () ->
    check Alcotest.bool "chinese loop" true (Generate.is_repetitive (repeat 12 "知识必须通过行动才能获得真正的认识。"));
    let block = "```mermaid\nflowchart LR\n    A[\"口头论述\"] -->|\"缺乏行动支撑\"| B[\"虚假的知\"]\n    C[\"实际行动\"] -->|\"完成认知过程\"| D[\"真正的知\"]\n```\n" in
    check Alcotest.bool "repeated diagram" true
      (Generate.is_repetitive ("王阳明提出知是行的另一种过程，强调行以求知。他反对脱离实践的泛泛空谈。\n\n" ^ repeat 30 block));
    check Alcotest.bool "chinese prose" false (Generate.is_repetitive
      "王阳明提出知是行的另一种过程，强调行以求知。他反对脱离实践的泛泛空谈。这种观点纠正了当时学者只重口耳讲说的弊端。\n\n它确立了从实际行动中获取真知的认识论基础。真正的知体现在行动之中。虚假的知停留在口头论述上。"));

  case "short text is one chunk" (fun () ->
    check Alcotest.(list string) "chunks" ["hello"] (Generate.chunk_text "hello"));

  case "chunks cover the text with overlap, none too long" (fun () ->
    let s = String.init 50_000 (fun i -> Char.chr (97 + i mod 26)) in
    let cs = Generate.chunk_text s in
    check Alcotest.int "count" 5 (List.length cs);   (* ceil 50000 / 10800 *)
    List.iter (fun c -> check Alcotest.bool "<= 12000" true (String.length c <= 12_000)) cs;
    check Alcotest.bool "starts at 0" true (String.starts_with ~prefix:(List.hd cs) s);
    check Alcotest.bool "ends at the end" true
      (String.ends_with ~suffix:(List.nth cs (List.length cs - 1)) s));

  case "chunks never split a UTF-8 character" (fun () ->
    let s = repeat 9_000 "中文" in   (* 3-byte characters, 54 KB *)
    List.iter (fun c -> check Alcotest.bool "valid UTF-8" true (String.is_valid_utf_8 c))
      (Generate.chunk_text s));

  case "settled chunks of a prefix are the text's chunks" (fun () ->
    let s = repeat 4_000 "The fox jumps. 狐狸跳。" in
    let full = Generate.chunk_text s in
    List.iter (fun n ->
      let settled = Generate.settled_chunks (String.sub s 0 n) in
      List.iteri (fun i c -> check Alcotest.string (Printf.sprintf "prefix %d chunk %d" n i)
                               (List.nth full i) c) settled)
      [100; 12_000; 12_001; 25_000; 33_333; String.length s - 1]);

  case "a prefix too short to settle a chunk settles none" (fun () ->
    check Alcotest.int "settled" 0 (List.length (Generate.settled_chunks (repeat 100 "abc"))));

  case "detect_lang" (fun () ->
    check Alcotest.string "zh" "zh" (Generate.detect_lang (repeat 50 "鄉土中國的社會結構"));
    check Alcotest.string "en" "en" (Generate.detect_lang (repeat 50 "plain English text ")));
]

(* --- Util --- *)

let util = [
  case "PBKDF2-HMAC-SHA256 matches RFC 7914 vectors" (fun () ->
    let p i = Util.pbkdf2_sha256 ~password:"password" ~salt:"salt" ~iterations:i in
    check Alcotest.string "1" "120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b" (p 1);
    check Alcotest.string "4096" "c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a" (p 4096));

  case "display width counts CJK as two columns" (fun () ->
    check Alcotest.int "width" 6 (Util.display_width "中文ab"));

  case "utf8_prefix never cuts a character" (fun () ->
    check Alcotest.string "prefix" "中" (Util.utf8_prefix "中文" 4));
]

(* --- Task payloads --- *)

let task = [
  case "every kind survives its stored form" (fun () ->
    List.iter (fun k ->
      check Alcotest.bool (Task.kind_name k) true
        (Task.kind_of_name_payload (Task.kind_name k) (Task.payload_of_kind k) = Some k))
      Task.[Extract; Render; OcrPage { page_n = 3 }; CompileChunk { chunk_idx = 7 };
            GenerateDweet { poi_id = 9 }; Synthesize { poi_id = 4 }]);

  case "old compile payloads with a total still load" (fun () ->
    check Alcotest.bool "decoded" true
      (Task.kind_of_name_payload "compile_chunk" {|{"chunk_idx":2,"total":0}|}
       = Some (Task.CompileChunk { chunk_idx = 2 })));

  case "unknown kinds are skipped" (fun () ->
    check Alcotest.bool "none" true (Task.kind_of_name_payload "embed_poi" {|{"poi_id":1}|} = None));
]

(* --- Configuration parsing --- *)

let backend_ok s =
  match Llm.parse_backend s with Ok b -> b | Error e -> Alcotest.failf "%s: %s" s e

let config = [
  case "backend with options" (fun () ->
    let b = backend_ok "http://h:11434/v1, qwen3 ,concurrency=3,reasoning_effort=none" in
    check Alcotest.string "url" "http://h:11434/v1" b.url;
    check Alcotest.string "model" "qwen3" b.model;
    check Alcotest.int "concurrency" 3 b.concurrency;
    check Alcotest.(option string) "effort" (Some "none") b.reasoning_effort);

  case "backend: bare number is concurrency" (fun () ->
    check Alcotest.int "concurrency" 2 (backend_ok "http://h/v1,m,2").concurrency);

  case "backend errors" (fun () ->
    List.iter (fun s ->
      check Alcotest.bool s true (Result.is_error (Llm.parse_backend s)))
      ["http://h/v1"; "http://h/v1,m,concurrency=0"; "http://h/v1,m,colour=red";
       "http://h/v1,m,reasoning_effort="]);
]

let sources env = [
  case "dir source: created, trailing slash ignored" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    let dir = Filename.concat data_dir "papers" in
    let src spec = match Source.of_spec ~env ~data_dir spec with
      | Ok s -> s | Error e -> Alcotest.fail e in
    let a = src ("dir:" ^ dir) and b = src ("dir:" ^ dir ^ "/?interval=2") in
    check Alcotest.bool "created" true (Sys.is_directory dir);
    check Alcotest.string "same name" a.name b.name;
    check (Alcotest.float 0.) "interval" 2. b.poll_interval);

  case "S3 and RSS caches live in the data dir" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    let cache spec = match Source.of_spec ~env ~data_dir spec with
      | Ok { cache_dir = Some d; _ } -> d | _ -> Alcotest.fail spec in
    check Alcotest.bool "s3" true
      (String.starts_with ~prefix:(Filename.concat data_dir "s3/") (cache "s3://bucket/pre?endpoint=http://x&region=r"));
    check Alcotest.bool "rss" true
      (String.starts_with ~prefix:(Filename.concat data_dir "rss/") (cache "rss:https://example.org/feed")));

  case "bad specs are refused" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    List.iter (fun spec ->
      check Alcotest.bool spec true (Result.is_error (Source.of_spec ~env ~data_dir spec)))
      ["nope:x"; "dir:"; "dir:x?interval=0"; "dir:x?colour=red"; "s3://"; "rss:ftp://x"; "noscheme"]);

  case "a folder takes uploads, never replacing a file" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    let dir = Filename.concat data_dir "papers" in
    let up = match Source.of_spec ~env ~data_dir ("dir:" ^ dir) with
      | Ok { upload = Some up; _ } -> up | _ -> Alcotest.fail "no upload" in
    let send name data = up ~name (fun f -> f data; f "!") in
    check Alcotest.bool "stored" true (send "a.txt" "hello" = Ok ());
    check Alcotest.string "content" "hello!" (In_channel.with_open_bin (Filename.concat dir "a.txt") In_channel.input_all);
    check Alcotest.bool "exists" true (send "a.txt" "other" = Error Upload_exists);
    check Alcotest.string "kept" "hello!" (In_channel.with_open_bin (Filename.concat dir "a.txt") In_channel.input_all);
    List.iter (fun name ->
      check Alcotest.bool name true (match send name "x" with Error (Upload_invalid _) -> true | _ -> false))
      [""; ".hidden"; "../escape"; "a/b"; "tab\there"];
    check (Alcotest.list Alcotest.string) "no leftovers" ["a.txt"] (Array.to_list (Sys.readdir dir)));

  case "a feed item whose article can't be read notes why" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    let port = 40000 + Random.int 10000 in
    let feed = Printf.sprintf {|<?xml version="1.0"?><rss version="2.0"><channel><title>T</title>
      <item><title>Blocked</title><guid>g1</guid><link>http://127.0.0.1:%d/article</link>
      <description>Comments</description></item></channel></rss>|} port in
    Eio.Switch.run @@ fun sw ->
    Eio.Fiber.first
      (fun () -> Http_server.run ~env ~sw ~port (fun flow (req : Http_server.request) ->
         if req.path = "/feed" then Http_server.write_response flow 200 feed
         else Http_server.write_response flow 403 "Forbidden"))
      (fun () ->
        let src = match Source.of_spec ~env ~data_dir (Printf.sprintf "rss:http://127.0.0.1:%d/feed" port) with
          | Ok s -> s | Error e -> Alcotest.fail e in
        let item = List.hd (src.list_docs ()) in
        let text = In_channel.with_open_bin (src.fetch_doc item) In_channel.input_all in
        check Alcotest.bool text true (Util.contains text "couldn't be read: HTTP 403")));

  case "a bucket refusing an upload says why" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    let port = 40000 + Random.int 10000 in
    let bucket endpoint = match Source.of_spec ~env ~data_dir
                                  ("s3://papers/inbox?region=r&endpoint=" ^ endpoint) with
      | Ok { upload = Some up; _ } -> up | _ -> Alcotest.fail "no upload" in
    let send up = up ~name:"a.pdf" (fun f -> f "%PDF-1.4 ...") in
    Eio.Switch.run @@ fun sw ->
    Eio.Fiber.first
      (fun () -> Http_server.run ~env ~sw ~port (fun flow (req : Http_server.request) ->
         req.read_body ignore;
         Http_server.write_response flow 403
           {|<?xml version="1.0" encoding="UTF-8"?><Error><Code>AccessDenied</Code><Message>Access Denied</Message></Error>|}))
      (fun () ->
        (match send (bucket (Printf.sprintf "http://127.0.0.1:%d" port)) with
         | Error (Upload_failed m) ->
           check Alcotest.string "refused" "the bucket refused it: AccessDenied: Access Denied (HTTP 403)" m
         | _ -> Alcotest.fail "expected Upload_failed");
        (* nothing listens on port 9 *)
        check Alcotest.bool "unreachable" true
          (match send (bucket "http://127.0.0.1:9") with
           | Error (Upload_failed m) -> Util.contains m "couldn't reach the bucket"
           | _ -> false);
        check (Alcotest.list Alcotest.string) "staging cleaned up" []
          (List.concat_map (fun d -> Array.to_list (Sys.readdir (Filename.concat (Filename.concat data_dir "s3") d)))
             (Array.to_list (Sys.readdir (Filename.concat data_dir "s3"))))));

  case "each workspace has an inbox folder, Default too" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    let default = Source.inbox ~data_dir default_workspace and other = Source.inbox ~data_dir (WorkspaceId 7) in
    check Alcotest.string "default" (Filename.concat data_dir "workspaces/1/inbox") (Source.inbox_dir ~data_dir default_workspace);
    check Alcotest.string "other" (Filename.concat data_dir "workspaces/7/inbox") (Source.inbox_dir ~data_dir (WorkspaceId 7));
    check Alcotest.bool "created" true (Sys.is_directory (Source.inbox_dir ~data_dir (WorkspaceId 7)));
    check Alcotest.bool "its workspace" true (other.workspace = WorkspaceId 7 && default.workspace = default_workspace);
    check Alcotest.bool "takes uploads" true (other.upload <> None));

  case "a feed takes no uploads" (fun () ->
    let data_dir = temp_dir "dwitter-src" in
    check Alcotest.bool "none" true
      (match Source.of_spec ~env ~data_dir "rss:https://example.org/feed" with
       | Ok { upload = None; _ } -> true | _ -> false));
]

(* --- HTML to text: which region is the article --- *)

let html_text = [
  case "main region: its one article, all of it beside cards, else the largest article" (fun () ->
    let page body = "<html><body><nav>Menu</nav>" ^ body ^ "<footer>Foot</footer></body></html>" in
    let has text s = Util.contains (Html_text.of_html (page s)) text in
    let post = "<p>The post itself.</p>" and card n = "<article>Card " ^ n ^ "</article>" in
    (* a post with related-post cards: the post is in <main>, not an <article> *)
    let p = "<main>" ^ post ^ card "a" ^ card "b" ^ "</main>" in
    check Alcotest.bool "post kept" true (has "The post itself." p);
    (* the one article in <main>: comments beside it are left out *)
    let p = "<main><article>" ^ post ^ "</article><section>A comment</section></main>" in
    check Alcotest.bool "article" true (has "The post itself." p);
    check Alcotest.bool "comments out" false (has "A comment" p);
    (* no <main>: the largest article *)
    let p = card "x" ^ "<article>" ^ post ^ "</article>" in
    check Alcotest.bool "largest" true (has "The post itself." p);
    check Alcotest.bool "nav out" false (has "Menu" p));
]

(* --- HTTP --- *)

let of_hex h = String.init (String.length h / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

(* "hello gzip " x 2000, compressed by Python's gzip and zlib modules *)
let gzipped  = of_hex "1f8b0800000000000203edc6b10d00200800b05778ce880989ce5ecf0fccedd45c5537f63f2f52555555555555555555555555555555555555555555555555555555555555555555555555555555555555e76d17d00508f0550000"
let zlibbed  = of_hex "789cedc6b10d00200800b05778ce880989ce5ecf0fccedd45c5537f63f2f52555555555555555555555555555555555555555555555555555555555555555555555555555555555555e76df786af32"

let http env ~port = [
  case "compressed responses are decoded; an unknown encoding is an error" (fun () ->
    let expected = String.concat "" (List.init 2000 (fun _ -> "hello gzip ")) in
    Eio.Switch.run @@ fun sw ->
    Eio.Fiber.first
      (fun () ->
        Http_server.run ~env ~sw ~port (fun flow (req : Http_server.request) ->
          match req.path with
          | "/gz-bytes" ->
            (* chunked, a byte per chunk: a server's gzip header can arrive
               split like this *)
            Eio.Flow.copy_string
              ("HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n\r\n"
               ^ String.concat "" (List.init (String.length gzipped) (fun i ->
                   Printf.sprintf "1\r\n%c\r\n" gzipped.[i]))
               ^ "0\r\n\r\n") flow
          | path ->
            let coding, body = match path with
              | "/gz" -> "gzip", gzipped | "/zl" -> "deflate", zlibbed | _ -> "br", "x" in
            Http_server.write_response flow 200 body ~headers:["Content-Encoding", coding]))
      (fun () ->
        let get path = Http_client.get ~env ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
                         ~path ~headers:[] in
        check Alcotest.string "gzip" expected (snd (get "/gz"));
        check Alcotest.string "deflate" expected (snd (get "/zl"));
        check Alcotest.string "gzip, byte by byte" expected (snd (get "/gz-bytes"));
        check Alcotest.bool "br refused" true
          (match get "/br" with _ -> false | exception Failure _ -> true)));

  case "a streamed body larger than the read buffer arrives whole" (fun () ->
    let file = Filename.concat (temp_dir "dwitter-http") "big" in
    let data = String.init (20 * 1024 * 1024) (fun i -> Char.chr (i * 7 mod 251)) in
    Out_channel.with_open_bin file (fun oc -> Out_channel.output_string oc data);
    let got = Buffer.create (String.length data) in
    Eio.Switch.run @@ fun sw ->
    Eio.Fiber.first
      (fun () ->
        Http_server.run ~env ~sw ~port
          (fun flow (req : Http_server.request) ->
            req.read_body (Buffer.add_string got);
            Http_server.write_json flow 201 "{}"))
      (fun () ->
        let status, _ = Http_client.put_file ~env ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
                          ~path:"/up" ~headers:[] ~src:file in
        check Alcotest.int "status" 201 status;
        check Alcotest.int "length" (String.length data) (Buffer.length got);
        check Alcotest.bool "bytes" true (Buffer.contents got = data)));
]

(* --- Store --- *)

let with_store f =
  let dir = temp_dir "dwitter-store" in
  f (Store.open_db (Filename.concat dir "test.db"))

let add_doc store name =
  let hash = DocHash (Digest.to_hex (Digest.string name)) in
  Store.insert_doc store ~workspace:default_workspace ~source:"dir:test"
    { file_name = name; file_path = "/nowhere/" ^ name; hash };
  (Option.get (Store.get_doc_id store ~workspace:default_workspace hash), hash)

let poi fact = { fact; tags = ["t"]; fields = [ ("why", Field.Text_v "because") ]; cite = None }

let meaning_tests = [
  case "a point's text for a model: its claim and its text fields, nothing else" (fun () ->
    let p = { fact = "Ann signed."; tags = ["x"]; cite = None; fields =
      [ ("why", Field.Text_v "It binds her."); ("n", Field.Number_v 3.); ("hook", Field.Text_v "Why?") ] } in
    check Alcotest.string "text" "Ann signed.\nIt binds her.\nWhy?" (Meaning.embed_text p));

  case "a unit vector has length 1; the zero vector is left alone" (fun () ->
    let v = Meaning.unit [| 3.; 4. |] in
    check (Alcotest.float 1e-9) "length" 1. (sqrt (v.(0) *. v.(0) +. v.(1) *. v.(1)));
    check Alcotest.bool "zero" true (Meaning.unit [| 0.; 0. |] = [| 0.; 0. |]));

  case "a vector kept as a blob reads back, to float32" (fun () ->
    let v = [| 0.5; -1.25; 3.0e-3; 0. |] in
    let back = Meaning.of_blob (Meaning.to_blob v) in
    check Alcotest.int "four floats of four bytes" 16 (String.length (Meaning.to_blob v));
    Array.iteri (fun i x -> check (Alcotest.float 1e-6) "component" x back.(i)) v);

  case "nearest: best first, at most k, only what keep accepts, ties by id" (fun () ->
    let ix = Meaning.index
      [ (1, 10, [| 1.; 0. |]); (2, 10, [| 0.9; 0.1 |]); (3, 20, [| 0.; 1. |]); (4, 20, [| 0.9; 0.1 |]); (5, 30, [| -1.; 0. |]) ] in
    let all _ _ = true in
    check Alcotest.(list int) "best first; a tie to the earlier id" [ 1; 2; 4 ] (Meaning.nearest ix ~k:3 ~keep:all [| 1.; 0. |]);
    check Alcotest.(list int) "k" [ 1 ] (Meaning.nearest ix ~k:1 ~keep:all [| 1.; 0. |]);
    check Alcotest.(list int) "not a document's own" [ 4; 3; 5 ]
      (Meaning.nearest ix ~k:5 ~keep:(fun _ doc -> doc <> 10) [| 1.; 0. |]);
    check Alcotest.(list int) "nothing kept" [] (Meaning.nearest ix ~k:3 ~keep:(fun _ _ -> false) [| 1.; 0. |]);
    check Alcotest.int "size" 5 (Meaning.size ix));

  case "vectors in the store: per model, a workspace's only, not a removed doc's, purged with it" (fun () -> with_store (fun st ->
    ignore (Sqlite3.exec st.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Other', 0)");
    let other = WorkspaceId 2 in
    let doc_in workspace name =
      let hash = DocHash name in
      Store.insert_doc st ~workspace ~source:"x" { file_name = name; file_path = "/" ^ name; hash };
      Option.get (Store.get_doc_id st ~workspace hash) in
    let a = doc_in default_workspace "a" and b = doc_in default_workspace "b" and c = doc_in other "c" in
    let p doc n = Option.get (Pipeline.save_poi st ~doc_id:doc ~chunk:0 (poi n)) in
    let pa = p a "one" and pb = p b "two" and pc = p c "three" in
    let model = "m1" in
    check Alcotest.(list int) "none yet: the docs of the workspace" [ a; b ] (Store.docs_without_vectors st default_workspace ~model);
    check Alcotest.int "its points to embed" 1 (List.length (Store.pois_without_vector st ~doc_id:a ~model));
    Store.set_poi_vectors st ~model [ (pa, [| 1.; 0. |]); (pb, [| 0.; 1. |]); (pc, [| 1.; 1. |]) ];
    check Alcotest.(list int) "all done" [] (Store.docs_without_vectors st default_workspace ~model);
    check Alcotest.int "another model has none" 1 (List.length (Store.pois_without_vector st ~doc_id:a ~model:"m2"));
    check Alcotest.(list int) "the workspace's points only" [ pa; pb ]
      (List.map (fun (id, _, _) -> id) (Store.workspace_vectors st default_workspace ~model));
    check Alcotest.bool "read back, with the doc" true
      (List.mem (pb, b, [| 0.; 1. |]) (Store.workspace_vectors st default_workspace ~model));
    Store.update_doc_status st b Doc_status.Removed;
    check Alcotest.(list int) "not a removed doc's" [ pa ]
      (List.map (fun (id, _, _) -> id) (Store.workspace_vectors st default_workspace ~model));
    let count sql = let n = ref 0 in
      ignore (Sqlite3.exec_not_null_no_headers st.db sql ~cb:(fun r -> n := int_of_string r.(0))); !n in
    let vectors poi = count (Printf.sprintf "SELECT COUNT(*) FROM poi_vectors WHERE poi_id = %d" poi) in
    Store.purge_workspace st other;
    check Alcotest.int "its vector went with it" 0 (vectors pc);
    check Alcotest.int "another workspace's stays" 1 (vectors pa)));

  case "a lab's test files: for its trials only, in nothing that lists the workspace's documents, gone when it starts" (fun () -> with_store (fun st ->
    let own, _ = add_doc st "own.txt" in
    Store.save_doc_text st (DocHash (Digest.to_hex (Digest.string "own.txt"))) (repeat 50 "own text. ") "plaintext";
    let hash = DocHash "labhash" in
    Store.save_doc_text st hash (repeat 50 "test text. ") "plaintext";
    let lab = Store.add_lab_doc st default_workspace ~name:"test.txt" ~path:"/lab/test.txt" ~hash in
    check Alcotest.int "the same content again: the same file" lab
      (Store.add_lab_doc st default_workspace ~name:"again.txt" ~path:"/lab/again.txt" ~hash);
    check Alcotest.(list int) "the lab may try both" [ own; lab ]
      (List.sort compare (List.map (fun (id, _, _) -> id) (Store.docs_with_text st default_workspace)));
    check Alcotest.(list int) "marked as the lab's" [ lab ] (Store.lab_doc_ids st default_workspace);
    check Alcotest.(list int) "the watcher never sees it (it would remove it)" [ own ]
      (List.map (fun (id, _, _, _) -> id) (Store.live_docs st));
    check Alcotest.int "the workspace's counts leave it out" 1 (Store.get_workspace_stats st default_workspace).doc_total;
    check Alcotest.bool "nor is it a source" false (List.mem "lab" (Store.doc_source_names st));
    check Alcotest.(list string) "started: gone, its file named for deleting" [ "/lab/test.txt" ] (Store.clear_lab st default_workspace);
    check Alcotest.(list int) "no test file left" [] (Store.lab_doc_ids st default_workspace);
    check Alcotest.bool "nor its text" true (Store.get_doc_text st hash = None);
    check Alcotest.bool "the workspace's own document stays" true (Store.get_doc_by_id st own <> None)));

  case "stats of a workspace: its own docs, points and tasks; the workspaces' numbers make the instance's" (fun () -> with_store (fun st ->
    ignore (Sqlite3.exec st.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Other', 0)");
    let other = WorkspaceId 2 in
    let doc_in workspace name =
      let hash = DocHash name in
      Store.insert_doc st ~workspace ~source:"x" { file_name = name; file_path = "/" ^ name; hash };
      Option.get (Store.get_doc_id st ~workspace hash) in
    let a = doc_in default_workspace "a" and b = doc_in default_workspace "b" and c = doc_in other "c" in
    List.iteri (fun i d -> ignore (Pipeline.save_poi st ~doc_id:d ~chunk:0 (poi (Printf.sprintf "fact %d about doc %d" i d)))) [ a; a; b; c ];
    ignore (Store.insert_task st ~doc_id:a ~kind:Task.Extract);
    ignore (Store.insert_task st ~doc_id:c ~kind:Task.Extract);
    ignore (Store.insert_task st ~doc_id:c ~kind:Task.Render);
    let mine = Store.get_workspace_stats st default_workspace and theirs = Store.get_workspace_stats st other in
    let all = Store.get_stats st in
    check Alcotest.(pair int int) "docs" (2, 1) (mine.doc_total, theirs.doc_total);
    check Alcotest.(pair int int) "points" (3, 1) (mine.poi_count, theirs.poi_count);
    check Alcotest.(pair int int) "tasks waiting" (1, 2) (mine.task_pending, theirs.task_pending);
    check Alcotest.int "the instance: the sum of docs" all.doc_total (mine.doc_total + theirs.doc_total);
    check Alcotest.int "of points" all.poi_count (mine.poi_count + theirs.poi_count);
    check Alcotest.int "of tasks" all.task_pending (mine.task_pending + theirs.task_pending)));

  case "seeds: from its own doc, a doc of two points; from other docs, a point with a vector, another doc having some" (fun () -> with_store (fun st ->
    let doc_in name =
      let hash = DocHash name in
      Store.insert_doc st ~workspace:default_workspace ~source:"x" { file_name = name; file_path = "/" ^ name; hash };
      Option.get (Store.get_doc_id st ~workspace:default_workspace hash) in
    let a = doc_in "a" and b = doc_in "b" in
    let p doc n = Option.get (Pipeline.save_poi st ~doc_id:doc ~chunk:0 (poi n)) in
    let a1 = p a "a one" and a2 = p a "a two" and b1 = p b "b only" in
    let seeds vectors = List.sort compare (List.map fst (Store.find_synthesis_seeds st default_workspace ~vectors ~limit:10)) in
    check Alcotest.(list int) "own doc: a doc of one point has none" [ a1; a2 ] (seeds None);
    check Alcotest.(list int) "other docs: no vectors yet" [] (seeds (Some "m"));
    Store.set_poi_vectors st ~model:"m" [ (a1, [| 1.; 0. |]); (a2, [| 1.; 0. |]) ];
    check Alcotest.(list int) "its own doc's points only: no other doc to look in" [] (seeds (Some "m"));
    Store.set_poi_vectors st ~model:"m" [ (b1, [| 0.; 1. |]) ];
    check Alcotest.(list int) "now all, each with another doc to look in" [ a1; a2; b1 ] (seeds (Some "m"));
    check Alcotest.(list int) "another model: none" [] (seeds (Some "m2"));
    Store.mark_pois_synthesized st [ a1 ];
    check Alcotest.(list int) "one used is no seed" [ a2; b1 ] (seeds (Some "m"))));
]

let store = [
  case "a point's fields: stored, indexed, re-indexed when merged, purged with their workspace" (fun () -> with_store (fun st ->
    Store.insert_doc st ~workspace:default_workspace ~source:"x" { file_name = "a.pdf"; file_path = "/a.pdf"; hash = DocHash "h" };
    let doc_id = Option.get (Store.get_doc_id st ~workspace:default_workspace (DocHash "h")) in
    let people names = Field.Entities_v (List.map (fun n -> { Field.entity = n; entity_kind = "person" }) names) in
    let point names = { fact = "Ann signed the lease in March."; tags = []; cite = None; fields =
        [ ("people", people names); ("date", Field.Date_v { iso = "2021-03"; as_written = "March 2021" }) ] } in
    let id = Option.get (Pipeline.save_poi st ~doc_id:doc_id ~chunk:0 (point ["Ann"])) in
    let keys field = let r = ref [] in
      ignore (Sqlite3.exec_not_null_no_headers st.db
        (Printf.sprintf "SELECT key FROM poi_values WHERE poi_id = %d AND field = '%s' ORDER BY key" id field)
        ~cb:(fun row -> r := row.(0) :: !r)); List.rev !r in
    check Alcotest.(list string) "indexed: the date" ["2021-03"] (keys "date");
    check Alcotest.(list string) "and the people" ["ann"] (keys "people");
    check Alcotest.bool "read back" true ((Option.get (Store.get_poi_by_id st id)).fields = (point ["Ann"]).fields);
    let post = { id = 0; content = "a post"; tags = []; source_doc = "a.pdf"; created_at = 0.; diagram = None; doc_position = None } in
    let first = Store.insert_dweet st ~poi_id:id ~doc_id post in
    check Alcotest.int "a point's post made again (a retried task): the same one" first.id
      (Store.insert_dweet st ~poi_id:id ~doc_id { post with content = "again" }).id;
    check Alcotest.bool "found again: merged" true (Pipeline.save_poi st ~doc_id:doc_id ~chunk:0 (point ["Bob"]) = None);
    check Alcotest.(list string) "re-indexed" ["ann"; "bob"] (keys "people");
    Store.purge_workspace st default_workspace;
    check Alcotest.(list string) "purged" [] (keys "people")));

  case "the same file in two workspaces: two documents, one shared text" (fun () -> with_store (fun st ->
    ignore (Sqlite3.exec st.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Other', 0)");
    let hash = DocHash "same-content" in
    let doc workspace source =
      Store.insert_doc st ~workspace ~source { file_name = "a.pdf"; file_path = "/" ^ source ^ "/a.pdf"; hash };
      Option.get (Store.get_doc_id st ~workspace hash) in
    let other = WorkspaceId 2 in
    let one = doc default_workspace "one" and two = doc other "two" in
    check Alcotest.bool "two documents" true (one <> two);
    (* points: each document's own *)
    ignore (Pipeline.save_poi st ~doc_id:one ~chunk:0 (poi "Only in the first workspace"));
    check Alcotest.int "first's points" 1 (Store.new_pois_this_pass st one);
    check Alcotest.int "second's points" 0 (Store.new_pois_this_pass st two);
    (* local copies: each workspace's entries *)
    let entry workspace path =
      Store.save_source_entry st ~workspace ~source:"dir:/x"
        { se_id = path; se_name = "a.pdf"; se_fingerprint = "f"; se_hash = hash; se_path = path } in
    entry default_workspace "/one/a.pdf"; entry other "/two/a.pdf";
    check Alcotest.(list string) "first's copy" ["/one/a.pdf"] (Store.entry_paths st one);
    check Alcotest.(list string) "second's copy" ["/two/a.pdf"] (Store.entry_paths st two);
    check Alcotest.int "listing per workspace" 1
      (List.length (Store.source_files st ~workspace:other ~source:"dir:/x"));
    (* the extracted text: shared by content *)
    Store.save_doc_text st hash "the text" "plaintext";
    check Alcotest.bool "shared text" true (Store.get_doc_text st hash = Some "the text")));

  case "feed order, offsets and cursors over dweets and syntheses with tied times" (fun () ->
    with_store (fun st ->
    let doc_id, _ = add_doc st "doc" in
    let sql q = ignore (Sqlite3.exec st.db q) in
    (* times with ties, within and across the two kinds *)
    let times = [5.; 3.; 3.; 8.; 1.; 5.; 7.; 3.; 2.; 9.; 6.; 4.] in
    List.iteri (fun i t ->
      if i mod 3 = 2 then
        ignore (Store.insert_synthesis st ~source_pois:[] ~source_doc_ids:[doc_id] ~source_docs:["doc"]
                  { id = 0; content = ""; tags = []; source_pois = []; source_docs = [];
                    created_at = t; diagram = None })
      else begin
        let poi_id = Option.get (Pipeline.save_poi st ~doc_id:doc_id ~chunk:i (poi (Printf.sprintf "fact %d" i))) in
        let d = Store.insert_dweet st ~poi_id ~doc_id
            { id = 0; content = ""; tags = []; source_doc = "doc"; created_at = 0.;
              diagram = None; doc_position = None } in
        Store.mark_posted st d.id;
        sql (Printf.sprintf "UPDATE dweets SET created_at = %f WHERE id = %d" t d.id)
      end) times;
    let key (i : Store.feed_item) = Store.Cursor.of_item i in
    let all = Store.get_feed st ~limit:100 ~offset:0 ~item_type:None ~tags:[] ~docs:[] () in
    let expected = List.sort (fun a b -> Store.Cursor.compare b a) (List.map key all) in
    let keys = List.map key in
    let cursor_t = Alcotest.testable (fun ppf c -> Format.pp_print_string ppf (Store.Cursor.to_string c)) ( = ) in
    check Alcotest.int "every item" (List.length times) (List.length all);
    check (Alcotest.list cursor_t) "newest first, then type, then id" expected (keys all);
    let page ?cursor offset = Store.get_feed st ?cursor ~limit:5 ~offset ~item_type:None ~tags:[] ~docs:[] () in
    check (Alcotest.list cursor_t) "offset pages"
      expected (keys (page 0 @ page 5 @ page 10));
    (* walk back with before=, then forward from the oldest with after= *)
    let rec back c acc = match page ~cursor:(`Before c) 0 with
      | [] -> List.rev acc | p -> back (key (List.nth p (List.length p - 1))) (List.rev_append (keys p) acc) in
    let first = List.hd expected in
    check (Alcotest.list cursor_t) "before walk" expected (first :: back first []);
    let oldest = List.nth expected (List.length expected - 1) in
    let rec fwd c acc = match page ~cursor:(`After c) 0 with
      | [] -> List.rev acc | p -> fwd (key (List.nth p (List.length p - 1))) (List.rev_append (keys p) acc) in
    check (Alcotest.list cursor_t) "after walk" (List.rev expected) (oldest :: fwd oldest [])));

  case "removed docs nothing refers to are evicted after the grace" (fun () -> with_store (fun st ->
    let removed ~ago name =
      let doc_id, hash = add_doc st name in
      ignore (Store.insert_task st ~doc_id ~kind:Task.Extract);
      Store.save_doc_text st hash ("text of " ^ name) "plaintext";
      ignore (Store.mark_doc_removed st doc_id);
      ignore (Sqlite3.exec st.db (Printf.sprintf "UPDATE docs SET removed_at = %f WHERE id = %d"
                                    (Unix.gettimeofday () -. ago) doc_id));
      doc_id, hash in
    let day = 86400. in
    let lone, lone_hash = removed ~ago:(8. *. day) "lone" in
    let cited, _ = removed ~ago:(8. *. day) "cited" in
    ignore (Pipeline.save_poi st ~doc_id:cited ~chunk:0 (poi "a fact"));
    let recent, _ = removed ~ago:day "recent" in
    let in_synth, _ = removed ~ago:(8. *. day) "in a synthesis" in
    ignore (Store.insert_synthesis st ~source_pois:[] ~source_doc_ids:[in_synth] ~source_docs:["x"]
              { id = 0; content = "s"; tags = []; source_pois = []; source_docs = [];
                created_at = 0.; diagram = None });
    let n = Store.evict_removed_docs st ~before:(Unix.gettimeofday () -. Gc.removed_doc_grace) in
    check Alcotest.int "one evicted" 1 n;
    check Alcotest.bool "synthesis source kept" true
      (Store.get_doc_status st in_synth = Some Doc_status.Removed);
    check Alcotest.bool "lone gone" true (Store.get_doc_status st lone = None);
    check Alcotest.bool "its text gone" false (Store.has_doc_text st lone_hash);
    check Alcotest.bool "its tasks gone" false (Store.any_task_exists st lone);
    check Alcotest.bool "cited kept" true (Store.get_doc_status st cited = Some Doc_status.Removed);
    check Alcotest.bool "recent kept" true (Store.get_doc_status st recent = Some Doc_status.Removed);
    (* revived: no longer counts as removed *)
    ignore (Store.revive_doc st recent);
    check Alcotest.int "revived not evicted" 0
      (Store.evict_removed_docs st ~before:(Unix.gettimeofday () +. day))));

  case "free pages go back to the disk, a step at a time" (fun () ->
    let dir = temp_dir "dwitter-store" in
    let path = Filename.concat dir "test.db" in
    let st = Store.open_db path in
    let one sql = let r = ref "" in
      ignore (Sqlite3.exec_not_null_no_headers st.db sql ~cb:(fun row -> r := row.(0))); !r in
    check Alcotest.string "incremental" "2" (one "PRAGMA auto_vacuum");
    let big = String.make 4000 'x' in
    for i = 1 to 2000 do
      Store.set_setting st (string_of_int i) big
    done;
    ignore (one "PRAGMA wal_checkpoint(TRUNCATE)");
    let size () = (Unix.stat path).st_size in
    let full = size () in
    ignore (one "DELETE FROM settings");
    let free, _ = Store.db_pages st in
    check Alcotest.bool "pages freed" true (free > 1000);
    let returned = Store.reclaim_free_space st ~max_pages:500 in
    check Alcotest.int "a step" (500 * 4096) returned;
    ignore (one "PRAGMA wal_checkpoint(TRUNCATE)");
    check Alcotest.bool "file smaller" true (size () < full);
    (* not in incremental mode: left alone *)
    ignore (one "PRAGMA auto_vacuum=NONE"); ignore (one "VACUUM");
    check Alcotest.int "none" 0 (Store.reclaim_free_space st ~max_pages:500));

  case "feed items carry their sources and filter by them" (fun () -> with_store (fun st ->
    let post source name =
      let hash = DocHash (Digest.to_hex (Digest.string name)) in
      Store.insert_doc st ~workspace:default_workspace ~source { file_name = name; file_path = "/srv/" ^ name; hash };
      let doc_id = Option.get (Store.get_doc_id st ~workspace:default_workspace hash) in
      let poi_id = Option.get (Pipeline.save_poi st ~doc_id:doc_id ~chunk:0 (poi ("fact of " ^ name))) in
      let d = Store.insert_dweet st ~poi_id ~doc_id
          { id = 0; content = name; tags = []; source_doc = name; created_at = 0.;
            diagram = None; doc_position = None } in
      Store.mark_posted st d.id in
    post "dir:/srv/papers" "a.txt";
    post "rss:https://ex.org/feed?a=1,2" "b.txt";
    let feed ?sources () = Store.get_feed st ~limit:10 ~offset:0 ~item_type:None ~tags:[] ~docs:[] ?sources () in
    let contents items = List.sort compare (List.map (fun (i : Store.feed_item) -> i.fi_content) items) in
    check Alcotest.(list string) "all" ["a.txt"; "b.txt"] (contents (feed ()));
    check Alcotest.(list string) "one" ["b.txt"] (contents (feed ~sources:["rss:https://ex.org/feed?a=1,2"] ()));
    check Alcotest.(list string) "sources" ["dir:/srv/papers"]
      (List.concat_map (fun (i : Store.feed_item) -> if i.fi_content = "a.txt" then i.fi_sources else []) (feed ()));
    check Alcotest.(list string) "labels hide paths" ["dir papers"; "rss ex.org/feed?a=1,2"]
      (List.map Source.label ["dir:/srv/papers"; "rss:https://ex.org/feed?a=1,2"]);
    (* searching for a kind finds every source of it, ahead of chance matches *)
    post "rss:https://other.net/x" "c.txt";
    post "dir:/srv/resources" "d.txt";
    (* a feed whose docs have no posts yet is found too *)
    Store.insert_doc st ~workspace:default_workspace ~source:"rss:https://quiet.org/f"
      { file_name = "q"; file_path = "/q"; hash = DocHash "quiet" };
    let hits q = (Store.search_filters st ~cache:(ref None) ~workspace:default_workspace ~source_label:Source.label ~query:q).hit_sources in
    check Alcotest.(list string) "rss first"
      ["rss ex.org/feed?a=1,2"; "rss other.net/x"; "rss quiet.org/f"]
      (List.sort compare (List.filteri (fun i _ -> i < 3) (hits "rss")));
    check Alcotest.(list string) "dir" ["dir papers"; "dir resources"] (List.sort compare (hits "dir"))));

  case "settings" (fun () -> with_store (fun st ->
    check Alcotest.(option string) "unset" None (Store.get_setting st "k");
    Store.set_setting st "k" "a"; Store.set_setting st "k" "b";
    check Alcotest.(option string) "overwritten" (Some "b") (Store.get_setting st "k")));

  case "text so far: leading pages, then the stored text" (fun () -> with_store (fun st ->
    let id, hash = add_doc st "scan.pdf" in
    check Alcotest.bool "nothing yet" true (Store.doc_text_so_far st ~doc_id:id hash = None);
    List.iter (fun n -> ignore (Store.save_page_text st id n (Printf.sprintf "page %d" n))) [1; 2; 4];
    check Alcotest.(option (pair string bool)) "pages 1-2, page 4 waits for 3"
      (Some ("page 1" ^ Cite.page_join ^ "page 2", false)) (Store.doc_text_so_far st ~doc_id:id hash);
    Store.save_doc_text st hash "the whole text" "vision";
    check Alcotest.(option (pair string bool)) "complete"
      (Some ("the whole text", true)) (Store.doc_text_so_far st ~doc_id:id hash)));

  case "next chunk index follows the highest queued" (fun () -> with_store (fun st ->
    let id, _ = add_doc st "a.pdf" in
    check Alcotest.int "none" 0 (Store.next_chunk_idx st id);
    ignore (Store.insert_tasks st ~doc_id:id Task.[CompileChunk { chunk_idx = 0 }; CompileChunk { chunk_idx = 4 }]);
    ignore (Store.insert_tasks st ~doc_id:id Task.[CompileChunk { chunk_idx = 1 }]);   (* a re-pass *)
    check Alcotest.int "max + 1" 5 (Store.next_chunk_idx st id)));

  case "a similar POI merges into the existing one" (fun () -> with_store (fun st ->
    let id, _ = add_doc st "a.pdf" in
    check Alcotest.bool "new" true (Pipeline.save_poi st ~doc_id:id ~chunk:0 (poi "Water boils at 100 C") <> None);
    check Alcotest.bool "merged" true (Pipeline.save_poi st ~doc_id:id ~chunk:0 (poi "water boils at 100 C at sea level") = None);
    check Alcotest.bool "other chunk is new" true (Pipeline.save_poi st ~doc_id:id ~chunk:1 (poi "Water boils at 100 C") <> None)));

  case "a POI's source chunk, while OCR is still going and after" (fun () -> with_store (fun st ->
    let id, hash = add_doc st "scan.pdf" in
    let page = repeat 600 "word " in   (* 3000 bytes a page *)
    List.iter (fun n -> ignore (Store.save_page_text st id n page)) [1; 2; 3; 4; 5; 6];
    let so_far = Store.join_pages (List.init 6 (fun _ -> page)) in
    let pid = Option.get (Pipeline.save_poi st ~doc_id:id ~chunk:0 (poi "a fact")) in
    let chunk () = match Pipeline.poi_chunk st pid with
      | Some (_, c, _, _) -> c | None -> Alcotest.fail "no source" in
    check Alcotest.string "from pages" (List.hd (Generate.settled_chunks so_far)) (chunk ());
    Store.save_doc_text st hash (so_far ^ "\n\nmore") "vision";
    check Alcotest.string "from the text" (List.hd (Generate.chunk_text (so_far ^ "\n\nmore"))) (chunk ())));

  case "feed cursors round-trip" (fun () ->
    let c = (1796757698.19188, "dweet", 2873) in
    check Alcotest.bool "round trip" true
      (Store.Cursor.of_string (Store.Cursor.to_string c) = Some c);
    check Alcotest.bool "synthesis" true
      (Store.Cursor.of_string "1796757698.5_s12" = Some (1796757698.5, "synthesis", 12));
    check Alcotest.bool "garbage" true (Store.Cursor.of_string "nope" = None));
]

(* --- A fake OpenAI-compatible server ---
   Answers chat completions as a server-sent-event stream.  By default it
   plays a sensible model: POIs for a compile prompt, a post for a dweet
   prompt.  [next_reply] overrides the next answer. *)

let next_reply : string option ref = ref None
let prompts : string list ref = ref []   (* every request's messages, newest first *)
let requests = ref 0

let next_finish = ref "stop"   (* finish_reason of the next reply *)

let sse content =
  let finish = !next_finish in
  next_finish := "stop";
  let event c = Printf.sprintf "data: %s\n\n"
      (Yojson.Basic.to_string (`Assoc ["choices", `List [`Assoc [
         "delta", `Assoc ["content", `String c]; "finish_reason", `Null]]])) in
  let half = String.length content / 2 in
  event (String.sub content 0 half) ^ event (String.sub content half (String.length content - half))
  ^ Printf.sprintf "data: %s\n\ndata: [DONE]\n\n"
      (Yojson.Basic.to_string (`Assoc ["choices", `List [`Assoc [
         "delta", `Assoc []; "finish_reason", `String finish]]]))

let model_reply system =
  let has s = Util.contains system s in
  (* the fixed part of every compile prompt: whatever its template says *)
  if has {|{"pois":|} then
    {|{"pois":[{"fact":"Foxes are quick and jump over dogs.","quote":"The quick brown fox jumps over the lazy dog.","why":"Speed matters.","hook":"How fast?","tags":["foxes"]},
               {"fact":"Dogs are often lazy in the afternoon.","quote":"Dogs nap in the afternoon sun.","why":"Rest matters.","hook":"Why rest?","tags":["dogs"]}]}|}
  else
    {|{"content":"Foxes jump over **dogs**. That is the whole story, told plainly and briefly for the test.","tags":["animals"]}|}

(* A text's vector: its words hashed into 16 places, so texts sharing words
   are near each other (unit length is the client's to make). *)
let fake_vector text =
  let v = Array.make 16 0. in
  String.split_on_char ' ' (String.lowercase_ascii text)
  |> List.iter (fun w -> if w <> "" then (let i = Hashtbl.hash w mod 16 in v.(i) <- v.(i) +. 1.));
  v

let embeddings_requests = ref 0

let fake_embeddings body =
  incr embeddings_requests;
  let open Yojson.Basic.Util in
  Yojson.Basic.from_string body |> member "input" |> to_list |> List.map to_string
  |> List.mapi (fun i text ->
         `Assoc [ ("index", `Int i)
                ; ("embedding", `List (Array.to_list (Array.map (fun x -> `Float x) (fake_vector text)))) ])
  |> fun data -> Yojson.Basic.to_string (`Assoc [ ("data", `List (List.rev data)) ])   (* out of order, as a server may *)

let fake_llm ~env ~sw ~port =
  Http_server.run ~env ~sw ~port (fun flow (req : Http_server.request) ->
    if Util.contains req.path "/embeddings" then Http_server.write_response flow 200 (fake_embeddings (req.body ()))
        ~headers:["Content-Type", "application/json"]
    else begin
    incr requests;
    let system =
      try
        let open Yojson.Basic.Util in
        Yojson.Basic.from_string (req.body ()) |> member "messages" |> to_list
        |> List.map (fun m -> m |> member "content" |> to_string) |> String.concat "\n"
      with _ -> "" in
    prompts := system :: !prompts;
    let reply = match !next_reply with
      | Some r -> next_reply := None; r
      | None   -> model_reply system in
    Http_server.write_response flow 200 (sse reply) ~headers:["Content-Type", "text/event-stream"]
    end)

let test_cfg ~port ~data_dir = {
  llm_api_key = ""; ocr_model = "none"; embed_model = "test-embed"; local_concurrency = 1;
  llm_backends = [{ url = Printf.sprintf "http://127.0.0.1:%d/v1" port; model = "fake";
                    concurrency = 1; reasoning_effort = None }];
  db_path = Filename.concat data_dir "dwitter.db"; data_dir; port = 0; verbose = false;
  lang_map = [];
}

(* --- LLM replies --- *)

(* --- Liveness: the rule GC follows --- *)

let live_t = Alcotest.testable
    (fun ppf (l : Liveness.live) -> Format.fprintf ppf "{copy=%b; work_dir=%b; page_texts=%b}"
        l.source_copy l.work_dir l.page_texts) ( = )

let live ~copy ~work_dir ~pages : Liveness.live =
  { source_copy = copy; work_dir; page_texts = pages }

let liveness = Task.[
  case "a doc removed mid-OCR keeps its page texts, not its files" (fun () ->
    check live_t "weak roots"
      (live ~copy:false ~work_dir:false ~pages:true)
      (Liveness.of_roots ~has_text:false
         [OcrPage { page_n = 5 }, Status.Cancelled; CompileChunk { chunk_idx = 0 }, Status.Cancelled]));

  case "OCR that will run keeps the PDF, the work dir and the page texts" (fun () ->
    check live_t "strong roots"
      (live ~copy:true ~work_dir:true ~pages:true)
      (Liveness.of_roots ~has_text:false [OcrPage { page_n = 3 }, Status.Running]));

  case "a dead-lettered extraction keeps its source for the retry" (fun () ->
    check live_t "failed is strong"
      (live ~copy:true ~work_dir:true ~pages:false)
      (Liveness.of_roots ~has_text:false [Extract, Status.Failed]));

  case "once the text is stored, page texts are superseded" (fun () ->
    check live_t "compile reads the stored text"
      Liveness.nothing
      (Liveness.of_roots ~has_text:true
         [CompileChunk { chunk_idx = 2 }, Status.Pending; Synthesize { poi_id = 1 }, Status.Pending]));

  case "a scan still being read: compile and OCR both reach the page texts" (fun () ->
    check live_t "mixed"
      (live ~copy:true ~work_dir:true ~pages:true)
      (Liveness.of_roots ~has_text:false
         [CompileChunk { chunk_idx = 0 }, Status.Pending; OcrPage { page_n = 9 }, Status.Pending]));

  case "nothing runnable, nothing live" (fun () ->
    check live_t "no roots" Liveness.nothing (Liveness.of_roots ~has_text:false []);
    check live_t "dweets read only POIs" Liveness.nothing
      (Liveness.of_roots ~has_text:false [GenerateDweet { poi_id = 3 }, Status.Pending]));
]

(* --- Gc: the collector, on a real store and real files --- *)

(* A doc held by a cached copy in a source's cache dir, with a work dir. *)
let with_gc f = with_store (fun st ->
  let dir = temp_dir "dwitter-gc" in
  let cache = Filename.concat dir "s3/abc" and tmp = Filename.concat dir "tmp" in
  Util.mkdir_p cache; Util.mkdir_p tmp;
  let gc = Gc.create ~store:st ~data_dir:dir ~tmp_dir:tmp ~cache_dirs:[cache] ~cache_roots:[Filename.concat dir "s3"] in
  let doc_id, (DocHash h as hash) = add_doc st "scan.pdf" in
  let copy = Filename.concat cache "scan.pdf" and work = Filename.concat tmp h in
  Out_channel.with_open_bin copy (fun oc -> output_string oc "%PDF-");
  Util.mkdir_p work;
  Store.save_source_entry st ~workspace:default_workspace ~source:"s3:abc"
    { se_id = "scan.pdf"; se_name = "scan.pdf"; se_fingerprint = "e1"; se_hash = hash; se_path = copy };
  f st gc ~dir ~doc_id ~hash ~copy ~work)

let pages st doc_id = List.length (Store.get_page_texts st doc_id)

(* A workspace with one posted dweet and one synthesis from a doc holding
   [hash]: -> the doc's id. *)
let workspace_with_post st (WorkspaceId n as w) hash =
  if w <> default_workspace then
    ignore (Sqlite3.exec st.Store.db
              (Printf.sprintf "INSERT INTO workspaces (id, name, created_at) VALUES (%d, 'w%d', 0)" n n));
  let file_name = Printf.sprintf "doc%d.pdf" n in
  Store.insert_doc st ~workspace:w ~source:"dir:/x" { file_name; file_path = "/x/" ^ file_name; hash };
  let doc_id = Option.get (Store.get_doc_id st ~workspace:w hash) in
  let poi_id = Option.get (Pipeline.save_poi st ~doc_id:doc_id ~chunk:0 (poi (Printf.sprintf "fact in %d" n))) in
  let d = Store.insert_dweet st ~poi_id ~doc_id
      { id = 0; content = Printf.sprintf "post in %d" n; tags = ["t"]; source_doc = "a.pdf";
        created_at = 0.; diagram = None; doc_position = None } in
  Store.mark_posted st d.id;
  ignore (Store.insert_synthesis st ~source_pois:[poi_id] ~source_doc_ids:[doc_id] ~source_docs:["a.pdf"]
            { id = 0; content = Printf.sprintf "synthesis in %d" n; tags = []; source_pois = [];
              source_docs = []; created_at = 1.; diagram = None });
  doc_id

let feed_contents st =
  List.sort compare (List.map (fun (i : Store.feed_item) -> i.fi_content)
    (Store.get_feed st ~limit:50 ~offset:0 ~item_type:None ~tags:[] ~docs:[] ()))

(* A doc in [w] with [n] dweets queued, not posted: -> the doc's id. *)
let doc_with_queued st (WorkspaceId k as w) name n =
  if w <> default_workspace && Store.get_workspace st w = None then
    ignore (Sqlite3.exec st.Store.db
              (Printf.sprintf "INSERT INTO workspaces (id, name, created_at) VALUES (%d, 'w%d', 0)" k k));
  Store.insert_doc st ~workspace:w ~source:"dir:/x" { file_name = name; file_path = "/x/" ^ name; hash = DocHash name };
  let doc_id = Option.get (Store.get_doc_id st ~workspace:w (DocHash name)) in
  for i = 1 to n do
    let poi_id = Option.get (Pipeline.save_poi st ~doc_id:doc_id ~chunk:i (poi (Printf.sprintf "%s fact %d" name i))) in
    ignore (Store.insert_dweet st ~poi_id ~doc_id
              { id = 0; content = Printf.sprintf "%s %d" name i; tags = []; source_doc = name;
                created_at = float_of_int i; diagram = None; doc_position = None })
  done;
  doc_id

let cite_tests = [
  case "a quote found as people read: case, spacing, curly quotes, a word broken across lines" (fun () ->
    let text = "Page one ends here.\x0cOn page two the Court held that the\nlease was\n  void ab initio, and that the land-\nlord\u{2019}s notice was late.\x0cPage three." in
    let at quote = Cite.find text ~quote in
    check Alcotest.bool "found" true (at "the court held that the lease was void" <> None);
    check Alcotest.bool "hyphenated at a line end, curly quote" true (at "the landlord's notice was late" <> None);
    check Alcotest.bool "not there" true (at "the lease was valid from the start" = None);
    check Alcotest.bool "too short to place" true (at "the" = None);
    let page quote = Option.bind (at quote) (Cite.page_at text) in
    check Alcotest.(option int) "its page" (Some 2) (page "the court held that the lease was void");
    check Alcotest.(option int) "the first page" (Some 1) (page "page one ends here");
    check Alcotest.(option int) "no page breaks, no pages" None (Cite.page_at "plain text" 3);
    (* only within the chunk it came from *)
    let page_two = String.index text '\x0c' + 1 in
    check Alcotest.bool "outside its chunk: not found" true
      (Cite.locate ~text ~start:0 ~stop:page_two "the court held that the lease was void" = None);
    check Alcotest.(option int) "within it: cited, with its page" (Some 2)
      (Option.bind (Cite.locate ~text ~start:page_two ~stop:(String.length text) "the court held that the lease was void")
         (fun (c : Cite.t) -> c.page)));
]

let field_tests = [
  case "a field's value: shown for people, indexed for grouping, merged when a point is found again" (fun () ->
    let date iso = Field.Date_v { iso; as_written = iso } in
    check Alcotest.(list string) "dates, as precise as they are" ["2021"; "March 2021"; "4 March 2021"]
      (List.map (fun d -> Field.show (date d)) ["2021"; "2021-03"; "2021-03-04"]);
    check Alcotest.string "an amount" "USD 1,234,567.50"
      (Field.show (Field.Amount_v { amount = 1234567.5; currency = "USD"; as_written = "" }));
    check Alcotest.string "a whole one" "EUR 1,200"
      (Field.show (Field.Amount_v { amount = 1200.; currency = "EUR"; as_written = "" }));
    let people names = Field.Entities_v (List.map (fun n -> { Field.entity = n; entity_kind = "person" }) names) in
    check Alcotest.(list string) "entities: by lower-cased name" ["ann roe"; "bob"]
      (List.map fst (Field.index (people ["Ann Roe"; "Bob"])));
    check Alcotest.(list (pair string (option (float 0.)))) "an amount: its currency and sum" [("USD", Some 5.)]
      (Field.index (Field.Amount_v { amount = 5.; currency = "USD"; as_written = "" }));
    check Alcotest.int "text: nothing to group by" 0 (List.length (Field.index (Field.Text_v "a sentence")));
    check Alcotest.string "entities joined" "Ann Roe, Bob, Cy"
      (Field.show (Field.merge (people ["Ann Roe"; "Bob"]) (people ["bob"; "Cy"])));
    check Alcotest.string "the more precise date kept" "4 March 2021" (Field.show (Field.merge (date "2021-03") (date "2021-03-04")));
    check Alcotest.bool "stored values read back" true
      (let vs = [ ("d", date "2021-03"); ("p", people ["Ann"]); ("r", Field.Choice_v "high"); ("u", Field.Yes_no_v false) ] in
       Field.values_of_json (Field.values_to_json vs) = vs));

  case "a field's spec: a known kind and a valid name, or refused" (fun () ->
    let spec kv = Field.spec_of_json (`Assoc kv) in
    let base = [ ("name", `String "risk"); ("label", `String "Risk"); ("description", `String "how risky") ] in
    check Alcotest.bool "a choice with its choices" true
      (Result.is_ok (spec (base @ [ ("kind", `String "choice"); ("choices", `List [ `String "high"; `String "low" ]) ])));
    check Alcotest.bool "a choice without" true (Result.is_error (spec (base @ [ ("kind", `String "choice") ])));
    check Alcotest.bool "an unknown kind" true (Result.is_error (spec (base @ [ ("kind", `String "colour") ])));
    check Alcotest.bool "the core's own name" true
      (Result.is_error (Field.spec_of_json (`Assoc [ ("name", `String "fact"); ("label", `String "F");
                                                     ("description", `String "d"); ("kind", `String "text") ])));
    check Alcotest.bool "a name with capitals" true
      (Result.is_error (Field.spec_of_json (`Assoc [ ("name", `String "Risk"); ("label", `String "R");
                                                     ("description", `String "d"); ("kind", `String "text") ]))));
]

let mode_tests = [
  case "a synthesis's source: format 1 reads as its own document; format 2 holds the choice; another value is refused" (fun () ->
    let set k v kv = (k, v) :: List.remove_assoc k kv in
    let edited edit = match Mode.to_json Mode.research with `Assoc kv -> `Assoc (edit kv) | j -> j in
    let from_ json = Result.map (fun (m : Mode.t) -> m.synthesis_from) (Mode.of_json json) in
    check Alcotest.bool "a built-in: its own document" true (Mode.research.synthesis_from = Mode.This_document);
    check Alcotest.bool "written as format 2, with its source" true
      (match Mode.to_json Mode.research with
       | `Assoc kv -> List.assoc "format" kv = `Int 2 && List.assoc "synthesis_from" kv = `String "this_document"
       | _ -> false);
    let format_1 = edited (fun kv -> set "format" (`Int 1) (List.remove_assoc "synthesis_from" kv)) in
    check Alcotest.bool "format 1, as it was stored: its own document" true (from_ format_1 = Ok Mode.This_document);
    let elsewhere = edited (set "synthesis_from" (`String "other_documents")) in
    check Alcotest.bool "other documents" true (from_ elsewhere = Ok Mode.Other_documents);
    check Alcotest.bool "kept through JSON text" true
      (Result.map (fun (m : Mode.t) -> m.synthesis_from)
         (Mode.of_string (Yojson.Basic.to_string elsewhere)) = Ok Mode.Other_documents);
    check Alcotest.bool "anywhere is no source" true (Result.is_error (from_ (edited (set "synthesis_from" (`String "anywhere")))));
    check Alcotest.bool "nor a number" true (Result.is_error (from_ (edited (set "synthesis_from" (`Int 1))))));

  case "a mode as JSON: every built-in reads back as written; a bad one is refused, saying why" (fun () ->
    List.iter (fun (m : Mode.t) ->
      check Alcotest.bool (m.id ^ " round trip") true (Mode.of_json (Mode.to_json m) = Ok m))
      Mode.built_in;
    let with_ edit = match Mode.to_json Mode.research with
      | `Assoc kv -> `Assoc (edit kv) | j -> j in
    let set k v kv = (k, v) :: List.remove_assoc k kv in
    let refused why json = match Mode.of_json json with
      | Ok _ -> Alcotest.failf "accepted: %s" why
      | Error e -> check Alcotest.bool (why ^ ": " ^ e) true (e <> "") in
    refused "a later format" (with_ (set "format" (`Int (Mode.format + 1))));
    refused "no format" (with_ (List.remove_assoc "format"));
    refused "an id with spaces" (with_ (set "id" (`String "my mode")));
    refused "no name" (with_ (set "name" (`String " ")));
    refused "an empty instruction"
      (with_ (set "instructions" (`Assoc [ ("compile", `String ""); ("post", `String "p"); ("synthesis", `String "s") ])));
    refused "an instruction over the limit"
      (with_ (set "instructions" (`Assoc [ ("compile", `String (String.make (Mode.max_chars + 1) 'x'));
                                          ("post", `String "p"); ("synthesis", `String "s") ])));
    check Alcotest.(list string) "the five built in" ["research"; "litigation"; "due-diligence"; "contract-review"; "accounting"]
      (List.map (fun (m : Mode.t) -> m.id) Mode.built_in);
    List.iter (fun (m : Mode.t) ->
      (* the reply format is Generate's, never a mode's *)
      check Alcotest.bool (m.id ^ " leaves the format to dwitter") false (Util.contains m.instructions.compile {|{"pois":|}))
      Mode.built_in);

  case "the library: built-in ids taken; a saved mode replaced or deleted by its saver, or the owner" (fun () ->
    with_store (fun st ->
      let mine = { (Option.get (Mode.find st "litigation")) with id = "my-lit"; name = "My litigation" } in
      check Alcotest.bool "a built-in's id" true
        (Result.is_error (Mode.save st ~by:"cy" ~any:false { mine with id = "litigation" }));
      check Alcotest.bool "saved" true (Mode.save st ~by:"cy" ~any:false mine = Ok ());
      check Alcotest.(option string) "in the library" (Some "My litigation")
        (Option.map (fun (m : Mode.t) -> m.name) (Mode.find st "my-lit"));
      check Alcotest.bool "replaced by its saver" true (Mode.save st ~by:"cy" ~any:false { mine with about = "v2" } = Ok ());
      check Alcotest.bool "not by another" true (Result.is_error (Mode.save st ~by:"bob" ~any:false mine));
      check Alcotest.bool "nor deleted by another" true (Result.is_error (Mode.delete st ~by:"bob" ~any:false "my-lit"));
      check Alcotest.bool "the owner may" true (Mode.save st ~by:"ann" ~any:true mine = Ok ());
      check Alcotest.bool "a built-in stays" true (Result.is_error (Mode.delete st ~by:"ann" ~any:true "research"));
      check Alcotest.bool "deleted" true (Mode.delete st ~by:"ann" ~any:false "my-lit" = Ok ());
      check Alcotest.bool "gone" true (Mode.find st "my-lit" = None)));

  case "a workspace starts once, with a library mode; its mode is fixed from then on" (fun () ->
    with_store (fun st ->
      let two = WorkspaceId 2 in
      ignore (Sqlite3.exec st.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Case', 0)");
      check Alcotest.bool "in setup: no mode" true (Mode.of_workspace st two = None);
      let lit = Option.get (Mode.find st "litigation") in
      check Alcotest.bool "started" true (Mode.start st two lit = Ok ());
      check Alcotest.(option string) "its mode" (Some "litigation")
        (Option.map (fun (m : Mode.t) -> m.id) (Mode.of_workspace st two));
      check Alcotest.bool "never again" true (Result.is_error (Mode.start st two Mode.research));
      check Alcotest.(option string) "still litigation" (Some "litigation")
        (Option.map (fun (m : Mode.t) -> m.id) (Mode.of_workspace st two));
      check Alcotest.bool "Default untouched" true (Mode.of_workspace st default_workspace = None);
      ignore (Sqlite3.exec st.db "UPDATE workspaces SET deleted_at = 1 WHERE id = 1");
      check Alcotest.bool "a deleted one can't start" true (Result.is_error (Mode.start st default_workspace Mode.research));
      check Alcotest.bool "no such workspace" true (Result.is_error (Mode.start st (WorkspaceId 9) Mode.research))));
]

let audit_tests = [
  case "an entry that can't be written doesn't stop what it records" (fun () -> with_store (fun st ->
    (* as on a database the audit table was never added to *)
    ignore (Sqlite3.exec st.db "DROP TABLE audit");
    check Alcotest.bool "no exception" true
      (match Audit.record st ~actor:"ann" ~activity:Activity.sign_in Audit.Done with () -> true | exception _ -> false)));
]

let delivery_tests = [
  case "each workspace's queue is its own: next post, finished docs, rewind" (fun () -> with_store (fun st ->
    let two = WorkspaceId 2 in
    let a = doc_with_queued st default_workspace "a" 2 in
    ignore (doc_with_queued st two "b" 2);
    let c = doc_with_queued st two "c" 3 in
    let content = Option.map (fun (d : dweet) -> d.content) in
    check Alcotest.(option string) "Default's next is its own" (Some "a 1")
      (content (Store.dequeue_spread st ~workspace:default_workspace));
    check Alcotest.bool "2's next is 2's" true
      (match content (Store.dequeue_spread st ~workspace:two) with Some s -> s.[0] <> 'a' | None -> false);
    (* at once: only docs that are done, in the order they were made *)
    check Alcotest.(list string) "none done yet" []
      (List.map (fun (d : dweet) -> d.content) (Store.queued_of_done_docs st ~workspace:two));
    Store.update_doc_status st c Doc_status.Done;
    Store.update_doc_status st a Doc_status.Done;
    check Alcotest.(list string) "c's, all of them, in order; not Default's a" ["c 1"; "c 2"; "c 3"]
      (List.map (fun (d : dweet) -> d.content) (Store.queued_of_done_docs st ~workspace:two));
    (* rewind: 2's feed starts over, Default's doesn't *)
    List.iter (fun (d : dweet) -> Store.mark_posted st d.id) (Store.queued_of_done_docs st ~workspace:two);
    List.iter (fun (d : dweet) -> Store.mark_posted st d.id) (Store.queued_of_done_docs st ~workspace:default_workspace);
    Store.reset_feed st ~workspace:two;
    check Alcotest.(list string) "2's posts queued again" ["c 1"; "c 2"; "c 3"]
      (List.map (fun (d : dweet) -> d.content) (Store.queued_of_done_docs st ~workspace:two));
    check Alcotest.(list string) "Default's stay posted" []
      (List.map (fun (d : dweet) -> d.content) (Store.queued_of_done_docs st ~workspace:default_workspace))));

  case "the poster: a finished doc's posts at once; a drip a post a minute, per workspace" (fun () ->
    with_store (fun st ->
    let two = WorkspaceId 2 and three = WorkspaceId 3 in
    ignore (doc_with_queued st default_workspace "a" 3);
    Store.update_doc_status st (doc_with_queued st two "c" 3) Doc_status.Done;
    ignore (doc_with_queued st two "d" 2);           (* not done: waits *)
    ignore (doc_with_queued st three "e" 3);
    Store.set_delivery st two At_once;
    let clock = Eio_mock.Clock.make () in
    let posted = ref [] in
    let on_post (d : dweet) = posted := d.content :: !posted in
    (* run the poster until the clock reads [t] (it moves alarm to alarm) *)
    let until t =
      while Eio.Time.now clock < t do Eio_mock.Clock.advance clock; for _ = 1 to 5 do Eio.Fiber.yield () done done in
    let first = function [] -> "" | s :: _ -> String.sub s 0 1 in
    let by p = List.filter (fun s -> first [s] = p) !posted in
    Eio.Fiber.first
      (fun () -> Poster.run ~clock ~store:st ~on_post ~log:(fun _ _ _ -> ()) ~interval:60.)
      (fun () ->
        until 5.;
        check Alcotest.(list string) "at once: c's three, at the first look" ["c 1"; "c 2"; "c 3"] (List.rev !posted);
        until 60.;   (* the poster looks every 5 s: at 60 a drip seen at 5 still waits *)
        check Alcotest.int "drips wait their minute" 3 (List.length !posted);
        until 65.;
        check Alcotest.(pair int int) "then one each: Default and 3" (1, 1) (List.length (by "a"), List.length (by "e"));
        until 125.;
        check Alcotest.(pair int int) "a minute on, one more each" (2, 2) (List.length (by "a"), List.length (by "e"));
        check Alcotest.int "d, not done, still waits" 0 (List.length (by "d")))));
]

let workspace_tests = [
  case "deleting: Default never, not under a hold, not twice; restoring" (fun () -> with_store (fun st ->
    let other = WorkspaceId 2 in
    ignore (workspace_with_post st other (DocHash "h"));
    let err r = Result.is_error r in
    check Alcotest.bool "Default" true (err (Workspace.delete st default_workspace));
    ignore (Workspace.set_legal_hold st other true);
    check Alcotest.bool "held" true (err (Workspace.delete st other));
    ignore (Workspace.set_legal_hold st other false);
    check Alcotest.bool "deleted" true (Workspace.delete st other = Ok ());
    check Alcotest.bool "twice" true (err (Workspace.delete st other));
    check Alcotest.bool "restored" true (Workspace.restore st other = Ok ());
    check Alcotest.bool "not deleted" true (err (Workspace.restore st other))));

  case "a deleted workspace leaves the feed at once, and comes back restored" (fun () -> with_store (fun st ->
    let other = WorkspaceId 2 in
    ignore (workspace_with_post st default_workspace (DocHash "h1"));
    ignore (workspace_with_post st other (DocHash "h2"));
    check Alcotest.(list string) "both" ["post in 1"; "post in 2"; "synthesis in 1"; "synthesis in 2"] (feed_contents st);
    ignore (Workspace.delete st other);
    check Alcotest.(list string) "only Default" ["post in 1"; "synthesis in 1"] (feed_contents st);
    ignore (Workspace.restore st other);
    check Alcotest.int "back" 4 (List.length (feed_contents st))));

  case "a workspace's feed, random item and search are its own" (fun () -> with_store (fun st ->
    let other = WorkspaceId 2 in
    ignore (workspace_with_post st default_workspace (DocHash "h1"));
    ignore (workspace_with_post st other (DocHash "h2"));
    let feed w = List.sort compare (List.map (fun (i : Store.feed_item) -> i.fi_content)
      (Store.get_feed st ~workspace:w ~limit:50 ~offset:0 ~item_type:None ~tags:[] ~docs:[] ())) in
    check Alcotest.(list string) "Default's" ["post in 1"; "synthesis in 1"] (feed default_workspace);
    check Alcotest.(list string) "the other's" ["post in 2"; "synthesis in 2"] (feed other);
    for _ = 1 to 10 do
      match Store.random_feed_item ~workspace:other st with
      | Some i -> check Alcotest.bool "random from it" true (i.fi_workspace = other)
      | None -> Alcotest.fail "nothing"
    done;
    let docs w = (Store.search_filters st ~cache:(ref None) ~workspace:w ~source_label:Source.label ~query:"doc").hit_docs in
    check Alcotest.(list string) "search: its docs" ["doc2.pdf"] (docs other);
    check Alcotest.(list string) "search: Default's" ["doc1.pdf"] (docs default_workspace)));

  case "purged after the undo window: all it owned, nothing else" (fun () -> with_store (fun st ->
    let dir = temp_dir "dwitter-purge" in
    let other = WorkspaceId 2 in
    ignore (workspace_with_post st default_workspace (DocHash "shared"));
    let doc = workspace_with_post st other (DocHash "shared") in
    ignore (Store.insert_task st ~doc_id:doc ~kind:Task.Extract);
    ignore (Store.save_page_text st doc 1 "a page");
    Store.save_doc_text st (DocHash "shared") "shared text" "plaintext";
    Store.add_source st ~workspace:other ~name:"rss:https://x.org/f" ~spec:"rss:https://x.org/f";
    let inbox = Source.inbox_dir ~data_dir:dir other in
    Util.mkdir_p inbox;
    Out_channel.with_open_bin (Filename.concat inbox "a.pdf") (fun oc -> output_string oc "x");
    let gc = Gc.create ~store:st ~data_dir:dir ~tmp_dir:(Filename.concat dir "tmp") ~cache_dirs:[] ~cache_roots:[] in
    ignore (Workspace.delete st other);
    check Alcotest.int "within the window: kept" 0 (Gc.sweep gc ~grace:0.).purged;
    Store.set_workspace_deleted st other (Some 0.);   (* deleted long ago *)
    check Alcotest.int "purged" 1 (Gc.sweep gc ~grace:0.).purged;
    let count sql = let n = ref 0 in
      ignore (Sqlite3.exec_not_null_no_headers st.db sql ~cb:(fun r -> n := int_of_string r.(0))); !n in
    check Alcotest.bool "workspace gone" true (Store.get_workspace st other = None);
    List.iter (fun (what, sql, n) -> check Alcotest.int what n (count sql)) [
      "its doc gone, Default's stays", "SELECT COUNT(*) FROM docs", 1;
      "points",   "SELECT COUNT(*) FROM pois", 1;
      "posts",    "SELECT COUNT(*) FROM dweets", 1;
      "syntheses","SELECT COUNT(*) FROM syntheses", 1;
      "tags",     "SELECT COUNT(*) FROM feed_tags WHERE item_type = 'dweet'", 1;
      "tasks",    "SELECT COUNT(*) FROM tasks", 0;
      "pages",    "SELECT COUNT(*) FROM doc_pages", 0;
      "sources",  "SELECT COUNT(*) FROM sources", 0;
    ];
    check Alcotest.bool "shared text stays" true (Store.has_doc_text st (DocHash "shared"));
    check Alcotest.bool "folder gone" false (Sys.file_exists (Source.workspace_dir ~data_dir:dir other))));

  case "evicting a removed doc keeps a text another workspace's doc holds" (fun () -> with_store (fun st ->
    let other = WorkspaceId 2 in
    ignore (Sqlite3.exec st.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'w2', 0)");
    let doc w = Store.insert_doc st ~workspace:w ~source:"dir:/x" { file_name = "a"; file_path = "/x/a"; hash = DocHash "same" };
      Option.get (Store.get_doc_id st ~workspace:w (DocHash "same")) in
    let _kept = doc default_workspace and gone = doc other in
    Store.save_doc_text st (DocHash "same") "text" "plaintext";
    ignore (Store.mark_doc_removed st gone);
    check Alcotest.int "evicted" 1 (Store.evict_removed_docs st ~before:(Unix.gettimeofday () +. 1.));
    check Alcotest.bool "text stays" true (Store.has_doc_text st (DocHash "same"))));
]

let gc_tests = [
  case "removed mid-OCR: files go, page texts stay, and come back needed" (fun () ->
    with_gc (fun st gc ~dir:_ ~doc_id ~hash ~copy ~work ->
      let ids = Store.insert_tasks st ~doc_id (List.init 5 (fun i -> Task.OcrPage { page_n = i + 1 })) in
      List.iteri (fun i id ->
        if i < 3 then begin
          ignore (Store.save_page_text st doc_id (i + 1) "page text");
          Store.mark_task_done st id
        end) ids;
      ignore (Store.mark_doc_removed st doc_id);        (* pages 4-5: cancelled *)
      Gc.collect gc ~doc_id hash;
      check Alcotest.int "page texts kept" 3 (pages st doc_id);
      check Alcotest.bool "copy collected" false (Sys.file_exists copy);
      check Alcotest.bool "work dir collected" false (Sys.file_exists work);
      ignore (Store.revive_doc st doc_id);              (* the content is back *)
      check Alcotest.bool "copy needed again (the watcher re-fetches it)" true
        (Liveness.trace st hash).source_copy;
      check Alcotest.int "still 3 pages, none re-OCR'd" 3 (pages st doc_id)));

  case "a finished doc loses its copy, work dir and page texts" (fun () ->
    with_gc (fun st gc ~dir:_ ~doc_id ~hash ~copy ~work ->
      let ids = Store.insert_tasks st ~doc_id Task.[OcrPage { page_n = 1 }; CompileChunk { chunk_idx = 0 }] in
      ignore (Store.save_page_text st doc_id 1 "page");
      Store.save_doc_text st hash "page" "vision";
      List.iter (Store.mark_task_done st) ids;
      Gc.collect gc ~doc_id hash;
      check Alcotest.bool "copy" false (Sys.file_exists copy);
      check Alcotest.bool "work dir" false (Sys.file_exists work);
      check Alcotest.int "page texts" 0 (pages st doc_id)));

  case "a dead-lettered task keeps what its retry will read" (fun () ->
    with_gc (fun st gc ~dir:_ ~doc_id ~hash ~copy ~work ->
      (match Store.insert_tasks st ~doc_id Task.[Extract] with
       | [id] -> Store.mark_task_dead st id "boom"
       | _ -> Alcotest.fail "one task");
      Gc.collect gc ~doc_id hash;
      check Alcotest.bool "copy kept" true (Sys.file_exists copy);
      check Alcotest.bool "work dir kept" true (Sys.file_exists work)));

  case "the sweep: dead owners, old orphans and removed sources go; fresh orphans stay" (fun () ->
    with_gc (fun _st gc ~dir ~doc_id:_ ~hash:_ ~copy ~work:_ ->
      let cache = Filename.dirname copy in
      let touch p = Out_channel.with_open_bin p (fun oc -> output_string oc "x") in
      let old_orphan = Filename.concat cache "old.part" and fresh = Filename.concat cache "new.part" in
      touch old_orphan; touch fresh;
      Unix.utimes old_orphan 1000.0 1000.0;   (* 0.0 would mean "now" *)
      let gone_source = Filename.concat dir "s3/removed-source" in
      Util.mkdir_p gone_source; touch (Filename.concat gone_source "x.pdf");
      ignore (Gc.sweep gc ~grace:60.0);
      check Alcotest.bool "copy of a doc with no task" false (Sys.file_exists copy);
      check Alcotest.bool "old orphan" false (Sys.file_exists old_orphan);
      check Alcotest.bool "fresh orphan (a download in progress)" true (Sys.file_exists fresh);
      check Alcotest.bool "cache of a source no longer configured" false (Sys.file_exists gone_source)));

  case "startup repair: done OCR pages whose text was lost run again" (fun () ->
    with_store (fun st ->
      let a, _ = add_doc st "a.pdf" and b, _ = add_doc st "b.pdf" in
      let one doc_id = match Store.insert_tasks st ~doc_id Task.[OcrPage { page_n = 1 }; OcrPage { page_n = 2 }] with
        | [p1; p2] -> ignore (Store.save_page_text st doc_id 1 "kept");
          Store.mark_task_done st p1; Store.mark_task_done st p2
        | _ -> Alcotest.fail "two tasks" in
      one a; one b;
      ignore (Store.mark_doc_removed st b);
      check Alcotest.int "one lost page per doc" 2 (Store.repair_lost_ocr_pages st);
      check Alcotest.int "live doc: page 2 pending again" 1 (Store.pending_task_count st a);
      check Alcotest.int "removed doc: page 2 cancelled, not run" 0 (Store.pending_task_count st b)));
]

let llm env ~port =
  let cfg = test_cfg ~port ~data_dir:(temp_dir "dwitter-llm") in
  let backend = List.hd cfg.llm_backends in
  let compile_as (m : Mode.t) reply =
    next_reply := Some reply;
    Generate.compile_chunk ~env ~cfg ~backend ~instructions:m.instructions.compile ~fields:m.fields ~reject:m.reject
      ~corrections:[] ~lang:"English" "some text" in
  let compile = compile_as Mode.research in
  let dweet reply =
    next_reply := Some reply;
    Generate.generate_dweet ~env ~cfg ~backend ~instructions:Mode.research.instructions.post ~fields:Mode.research.fields
      ~source_doc:"a.pdf" ~lang:"English" (poi "a fact") in
  [
    case "embed: a vector for each text, in the texts' order whatever order the server answers in" (fun () ->
      let ep = Llm.endpoint cfg backend in
      match Llm.embed ~env ep ~model:"m" [ "alpha beta"; "gamma"; "alpha beta" ] with
      | Ok [ a; b; c ] ->
          check Alcotest.bool "the first and the third are the same text" true (a = c);
          check Alcotest.bool "the second differs" true (a <> b);
          check Alcotest.bool "each is its text's vector" true (a = fake_vector "alpha beta" && b = fake_vector "gamma")
      | Ok vs -> Alcotest.failf "%d vectors" (List.length vs)
      | Error e -> Alcotest.fail e);

    case "compile: a mode's fields read and checked; a bad value dropped, a point missing a required one too" (fun () ->
      let lit = Option.get (List.find_opt (fun (m : Mode.t) -> m.id = "litigation") Mode.built_in) in
      prompts := [];
      let reply = {|{"pois":[
          {"fact":"Ann signed the lease.","date":{"date":"2021-03","as_written":"March 2021"},
           "people":[{"name":"Ann Roe","kind":"person"},{"name":"ann roe","kind":"person"},{"name":"Acme Ltd","kind":"organization"}],
           "why":"It binds her.","tags":["lease"]},
          {"fact":"Rent was paid late.","date":"last spring","why":"A breach.","tags":[]},
          {"fact":"Bob called.","tags":[]}]}|} in
      (match compile_as lit reply with
       | Ok [ a; b ] ->
           check Alcotest.(option string) "a date, as precise as the text" (Some "March 2021")
             (Option.map Field.show (List.assoc_opt "date" a.fields));
           check Alcotest.(option string) "people, without repeats" (Some "Ann Roe, Acme Ltd")
             (Option.map Field.show (List.assoc_opt "people" a.fields));
           check Alcotest.bool "a date that isn't one: left out, the point kept" false (List.mem_assoc "date" b.fields)
       | Ok l -> Alcotest.failf "%d points (the one without its why should go)" (List.length l)
       | Error e -> Alcotest.fail e);
      check Alcotest.bool "the prompt asks for the mode's fields" true
        (List.exists (fun p -> Util.contains p {|"people":[{"name":"...","kind":"person"}]|}) !prompts);
      (match compile {|{"pois":[{"fact":"This document discusses rent.","why":"W","hook":"H","tags":[]},
                                {"fact":"Rent rose.","why":"W","hook":"H","tags":[]}]}|} with
       | Ok [ p ] -> check Alcotest.string "a phrase research rejects drops its point" "Rent rose." p.fact
       | _ -> Alcotest.fail "one point"));

    case "compile: POIs from JSON" (fun () ->
      match compile {|{"pois":[{"fact":"F","why":"W","hook":"H","tags":["x"]}]}|} with
      | Ok [p] -> check Alcotest.string "fact" "F" p.fact
      | _ -> Alcotest.fail "expected one POI");

    case "compile: JSON in a code fence" (fun () ->
      match compile "```json\n{\"pois\":[{\"fact\":\"F\",\"why\":\"W\",\"hook\":\"H\",\"tags\":[]}]}\n```" with
      | Ok [_] -> ()
      | _ -> Alcotest.fail "expected one POI");

    case "compile: a reply that isn't JSON is an error" (fun () ->
      check Alcotest.bool "error" true (Result.is_error (compile "I cannot help with that.")));

    case "dweet: content and tags from JSON" (fun () ->
      match dweet {|{"content":"A clear post about the fact, long enough.","tags":["a","b"]}|} with
      | Ok d -> check Alcotest.(list string) "tags" ["a"; "b"] d.tags
      | Error e -> Alcotest.fail e);

    case "dweet: plain prose is accepted" (fun () ->
      let prose = "Water boils at a lower temperature on a mountain. The air is thinner there, \
                   so there is less pressure pushing down on the surface of the water. Cooking \
                   pasta takes longer as a result." in
      match dweet prose with
      | Ok d -> check Alcotest.string "content" (String.trim prose) d.content
      | Error e -> Alcotest.fail e);

    case "dweet: a repetition loop is an error" (fun () ->
      check Alcotest.bool "error" true (Result.is_error (dweet (repeat 12 "the same sentence again. "))));

    case "a reply cut off at the output limit: an error for a post, salvaged by compile" (fun () ->
      next_finish := "length";
      check Alcotest.bool "post" true
        (Result.is_error (dweet {|{"content":"A complete looking post about the fact, long enough.","tags":[]}|}));
      next_finish := "length";
      check Alcotest.bool "compile" true
        (Result.is_ok (compile {|{"pois":[{"fact":"F","why":"W","hook":"H","tags":[]}]}|})));

    case "dweet: every diagram block leaves the text; the first is the diagram" (fun () ->
      let block n = Printf.sprintf "```mermaid\nflowchart LR\n    A[\"%s\"] --> B[\"B\"]\n```" n in
      let content = "A clear post about the fact, long enough to stand.\n\n"
                    ^ String.concat "\n" [block "First"; block "Second"; block "Third"] in
      match dweet (Yojson.Basic.to_string (`Assoc ["content", `String content; "tags", `List []])) with
      | Ok d ->
        check Alcotest.bool "no block left" false (Util.contains d.content "```");
        check Alcotest.bool "first kept" true
          (match d.diagram with Some g -> Util.contains g "First" | None -> false)
      | Error e -> Alcotest.fail e);

    case "dweet: empty content is an error" (fun () ->
      check Alcotest.bool "error" true (Result.is_error (dweet {|{"content":"","tags":[]}|})));
  ]

(* --- The whole pipeline --- *)

let pipeline env ~port = [
  case "a synthesis from other documents: the seed and its nearest in the workspace's other docs, never its own" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    ignore (Sqlite3.exec store.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Other', 0)");
    let in_ws workspace name =
      let hash = DocHash name in
      Store.insert_doc store ~workspace ~source:"x" { file_name = name; file_path = "/nowhere/" ^ name; hash };
      Store.save_doc_text store hash name (repeat 20 "Foxes jump far, and cats purr loudly. ");
      Option.get (Store.get_doc_id store ~workspace hash) in
    let a = in_ws default_workspace "a.txt" and b = in_ws default_workspace "b.txt" and z = in_ws (WorkspaceId 2) "z.txt" in
    let p doc chunk fact = Option.get (Pipeline.save_poi store ~doc_id:doc ~chunk:chunk (poi fact)) in
    let a1 = p a 0 "foxes jump high" and a2 = p a 1 "foxes jump higher" in
    let b1 = p b 0 "foxes jump far" and b2 = p b 1 "cats purr loudly" in
    let z1 = p z 0 "foxes jump far away" in
    let elsewhere = { Mode.research with synthesis_from = Mode.Other_documents } in
    Store.set_workspace_mode store default_workspace (Yojson.Basic.to_string (Mode.to_json elsewhere));
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    check Alcotest.(list int) "its docs to embed: the workspace's, not another's" [ a; b ]
      (Store.docs_without_vectors store default_workspace ~model:cfg.embed_model);
    List.iter (fun d -> ignore (Store.insert_task store ~doc_id:d ~kind:Task.Embed)) [ a; b; z ];
    check Alcotest.(list int) "an embed task waiting: not asked for twice" []
      (Store.docs_without_vectors store default_workspace ~model:cfg.embed_model);
    let sources () =
      let r = ref [] in
      ignore (Sqlite3.exec_not_null_no_headers store.db "SELECT source_pois FROM syntheses"
        ~cb:(fun row -> r := (Yojson.Basic.from_string row.(0) |> Yojson.Basic.Util.(to_list) |> List.map Yojson.Basic.Util.to_int) :: !r));
      !r in
    (* the pipeline takes up the tasks stored when it starts: run it for the
       embedding, then again for the synthesis *)
    let running until =
      Eio.Switch.run (fun sw ->
        Eio.Fiber.first
          (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore ~sources:[] ~log_fn:ignore ctl)
          until) in
    running (fun () ->
      wait 150 "the vectors" (fun () -> List.length (Store.workspace_vectors store default_workspace ~model:cfg.embed_model) = 4));
    ignore (Store.insert_task store ~doc_id:a ~kind:(Task.Synthesize { poi_id = a1 }));
    running (fun () ->
      wait 150 "the synthesis" (fun () -> sources () <> []);
      check Alcotest.(list (list int)) "the seed, then its nearest in the other doc; its own doc's other point and the other workspace's are left out"
        [ [ a1; b1; b2 ] ] (sources ());
      let docs = ref [] in
      ignore (Sqlite3.exec_not_null_no_headers store.db "SELECT source_doc_ids FROM syntheses" ~cb:(fun r -> docs := r.(0) :: !docs));
      check Alcotest.(list string) "from two docs" [ Printf.sprintf "[%d,%d]" a b ] !docs);
    ignore (a2, z1));

  case "an embed task: vectors for the doc's points that lack one, none made twice" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let doc, _ = add_doc store "fox.txt" in
    let ids = List.map (fun (chunk, fact) -> Option.get (Pipeline.save_poi store ~doc_id:doc ~chunk:chunk (poi fact)))
        [ (0, "foxes jump high"); (1, "dogs sleep long"); (2, "foxes jump far") ] in
    let model = cfg.embed_model in
    let vectors () = Store.workspace_vectors store default_workspace ~model in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    embeddings_requests := 0;
    ignore (Store.insert_task store ~doc_id:doc ~kind:Task.Embed);
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore ~sources:[] ~log_fn:ignore ctl)
        (fun () ->
          wait 150 "the vectors" (fun () -> List.length (vectors ()) = 3);
          check Alcotest.(list int) "one for each point" ids (List.map (fun (id, _, _) -> id) (vectors ()));
          check Alcotest.bool "unit length" true
            (List.for_all (fun (_, _, v) -> abs_float (Array.fold_left (fun s x -> s +. x *. x) 0. v -. 1.) < 1e-5) (vectors ()));
          let near = Meaning.nearest (Meaning.index (vectors ())) ~k:1 ~keep:(fun id _ -> id <> List.nth ids 0)
              (Meaning.unit (fake_vector (Meaning.embed_text (poi "foxes jump high")))) in
          check Alcotest.(list int) "by meaning: the other fox, not the dog" [ List.nth ids 2 ] near;
          check Alcotest.int "all three in one request" 1 !embeddings_requests;
          check Alcotest.int "nothing failed" 0
            (let n = ref 0 in ignore (Sqlite3.exec_not_null_no_headers store.db "SELECT COUNT(*) FROM tasks WHERE status = 'failed'"
              ~cb:(fun r -> n := int_of_string r.(0))); !n);
          (* a second task finds nothing missing and asks for nothing *)
          ignore (Store.insert_task store ~doc_id:doc ~kind:Task.Embed);
          Eio.Time.sleep clock 1.0;
          check Alcotest.int "none made twice" 1 !embeddings_requests)));

  case "deleting a workspace removes its documents; restoring brings them back" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let folder = Filename.concat data_dir "papers" in
    Util.mkdir_p folder;
    let file = Filename.concat folder "fox.txt" in
    Out_channel.with_open_text file (fun oc ->
      output_string oc (repeat 40 "The quick brown fox jumps over the lazy dog. "));
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let other = WorkspaceId 2 in
    ignore (Sqlite3.exec store.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Other', 0)");
    let spec = "dir:" ^ folder ^ "?interval=1" in
    let source = match Source.of_spec ~env ~data_dir spec with
      | Ok s -> { s with workspace = other } | Error e -> Alcotest.fail e in
    Store.add_source store ~workspace:other ~name:source.name ~spec;
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    let doc () = Store.get_doc_id store ~workspace:other (Watcher.hash_file file) in
    let status () = Option.bind (doc ()) (Store.get_doc_status store) in
    let ask make =
      let reply, r = Eio.Promise.create () in
      Eio.Stream.add ctl.commands (make r);
      Eio.Promise.await reply in
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[source] ~log_fn:ignore ctl)
        (fun () ->
          wait 100 "the doc" (fun () -> doc () <> None);
          check Alcotest.bool "deleted" true
            (ask (fun reply -> Delete_workspace { workspace = other; reply }) = Ok ());
          check Alcotest.bool "its doc removed" true (status () = Some Doc_status.Removed);
          check Alcotest.bool "Default can't" true
            (Result.is_error (ask (fun reply -> Delete_workspace { workspace = default_workspace; reply })));
          check Alcotest.bool "restored" true
            (ask (fun reply -> Restore_workspace { workspace = other; reply }) = Ok ());
          wait 100 "the doc back" (fun () -> status () <> Some Doc_status.Removed))));

  case "a text file in a folder becomes posts" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let docs = Filename.concat data_dir "docs" in
    Sys.mkdir docs 0o755;
    Out_channel.with_open_text (Filename.concat docs "fox.txt") (fun oc ->
      output_string oc (repeat 40 "The quick brown fox jumps over the lazy dog. "));
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    ignore (Mode.start store default_workspace Mode.research);
    let source = match Source.of_spec ~env ~data_dir ("dir:" ^ docs ^ "?interval=1") with
      | Ok s -> s | Error e -> Alcotest.fail e in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let count sql = let n = ref 0 in
      ignore (Sqlite3.exec_not_null_no_headers store.db sql ~cb:(fun r -> n := int_of_string r.(0))); !n in
    let clock = Eio.Stdenv.clock env in
    let rec wait_for_posts deadline =
      if count "SELECT COUNT(*) FROM dweets" >= 2 then ()
      else if Eio.Time.now clock > deadline then Alcotest.fail "no posts within 30 s"
      else (Eio.Time.sleep clock 0.2; wait_for_posts deadline) in
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[source] ~log_fn:ignore ctl)
        (fun () -> wait_for_posts (Eio.Time.now clock +. 30.)));
    check Alcotest.int "POIs" 2 (count "SELECT COUNT(*) FROM pois");
    check Alcotest.int "the quote in the text: cited" 1 (count "SELECT COUNT(*) FROM pois WHERE quote LIKE 'The quick brown fox%'");
    check Alcotest.int "the quote not in it: dropped, never invented" 0 (count "SELECT COUNT(*) FROM pois WHERE quote LIKE 'Dogs nap%'");
    check Alcotest.int "a plain text has no pages" 0 (count "SELECT COUNT(*) FROM pois WHERE page IS NOT NULL");
    check Alcotest.int "text stored" 1 (count "SELECT COUNT(*) FROM doc_texts");
    check Alcotest.int "nothing failed" 0 (count "SELECT COUNT(*) FROM tasks WHERE status = 'failed'"));

  case "a workspace in setup reads its text but makes no points; started, it reads with its mode" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let docs = Filename.concat data_dir "docs" in
    Sys.mkdir docs 0o755;
    Out_channel.with_open_text (Filename.concat docs "fox.txt") (fun oc ->
      output_string oc (repeat 40 "The quick brown fox jumps over the lazy dog. "));
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let source = match Source.of_spec ~env ~data_dir ("dir:" ^ docs ^ "?interval=1") with
      | Ok s -> s | Error e -> Alcotest.fail e in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let count sql = let n = ref 0 in
      ignore (Sqlite3.exec_not_null_no_headers store.db sql ~cb:(fun r -> n := int_of_string r.(0))); !n in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    let ask make =
      let reply, r = Eio.Promise.create () in
      Eio.Stream.add ctl.commands (make r);
      Eio.Promise.await reply in
    let start workspace mode = ask (fun reply -> Start_workspace { workspace; mode = `Library mode; reply }) in
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[source] ~log_fn:ignore ctl)
        (fun () ->
          wait 150 "the text, and nothing left to do" (fun () ->
            count "SELECT COUNT(*) FROM doc_texts" = 1
            && count "SELECT COUNT(*) FROM tasks WHERE status IN ('pending', 'running')" = 0
            && count "SELECT COUNT(*) FROM docs WHERE status = 'pending'" = 1);
          check Alcotest.int "no points in setup" 0 (count "SELECT COUNT(*) FROM pois");
          check Alcotest.int "no posts" 0 (count "SELECT COUNT(*) FROM dweets");
          check Alcotest.bool "no such mode" true (Result.is_error (start default_workspace "poetry"));
          check Alcotest.bool "still in setup" true (Mode.of_workspace store default_workspace = None);
          prompts := [];
          check Alcotest.bool "started: its doc queued" true (start default_workspace "litigation" = Ok 1);
          wait 150 "posts" (fun () ->
            count "SELECT COUNT(*) FROM dweets" >= 2 && count "SELECT COUNT(*) FROM docs WHERE status = 'done'" = 1);
          check Alcotest.bool "never twice" true (Result.is_error (start default_workspace "research"))));
    check Alcotest.bool "read with the litigation mode's instructions" true
      (List.exists (fun p -> Util.contains p "litigation team" && Util.contains p {|{"pois":|}) !prompts);
    check Alcotest.int "points" 2 (count "SELECT COUNT(*) FROM pois");
    check Alcotest.int "nothing failed" 0 (count "SELECT COUNT(*) FROM tasks WHERE status = 'failed'"));

  case "the lab: a trial reads with the draft, its output kept apart; starting from the draft clears it" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let docs = Filename.concat data_dir "docs" in
    Sys.mkdir docs 0o755;
    Out_channel.with_open_text (Filename.concat docs "fox.txt") (fun oc ->
      output_string oc (repeat 40 "The quick brown fox jumps over the lazy dog. "));
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let source = match Source.of_spec ~env ~data_dir ("dir:" ^ docs ^ "?interval=1") with
      | Ok s -> s | Error e -> Alcotest.fail e in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let count sql = let n = ref 0 in
      ignore (Sqlite3.exec_not_null_no_headers store.db sql ~cb:(fun r -> n := int_of_string r.(0))); !n in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    let ask make =
      let reply, r = Eio.Promise.create () in
      Eio.Stream.add ctl.commands (make r);
      Eio.Promise.await reply in
    let trial docs = ask (fun reply -> Start_trial { workspace = default_workspace; by = "ann"; docs; chunks = 1; reply }) in
    let lit = Option.get (Mode.find store "litigation") in
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[source] ~log_fn:ignore ctl)
        (fun () ->
          wait 150 "the text" (fun () -> Store.docs_with_text store default_workspace <> []);
          let doc = match Store.docs_with_text store default_workspace with [ (id, _, _) ] -> id | _ -> Alcotest.fail "one doc" in
          check Alcotest.bool "no draft yet: no trial" true (Result.is_error (trial [ doc ]));
          Store.set_lab_draft store default_workspace ~by:"ann" (Yojson.Basic.to_string (Mode.to_json lit));
          check Alcotest.bool "not its document" true (Result.is_error (trial [ doc + 100 ]));
          ctl.paused := true;   (* the pipeline paused: a trial is the lab's, it runs anyway *)
          let id = match trial [ doc ] with Ok id -> id | Error e -> Alcotest.fail e in
          wait 150 "the trial's posts" (fun () ->
            fst (Store.trial_progress store id) = 0 && List.length (Store.trial_posts store id) >= 2);
          let points = Store.trial_points store id in
          check Alcotest.int "its points" 2 (List.length points);
          check Alcotest.bool "read by the draft: litigation's why" true
            (List.for_all (fun (_, _, _, (p : poi)) -> List.mem_assoc "why" p.fields) points);
          check Alcotest.int "nothing of the doc's own: no points" 0 (count "SELECT COUNT(*) FROM pois");
          check Alcotest.int "no posts" 0 (count "SELECT COUNT(*) FROM dweets");
          check Alcotest.int "the doc still waits" 1 (count "SELECT COUNT(*) FROM docs WHERE status = 'pending'");
          (* syntheses: written once the points are in, each seed with the trial's other points of its doc *)
          wait 150 "the trial's syntheses" (fun () -> List.length (Store.trial_syntheses store id) >= 2);
          let ids = List.map (fun (i, _, _, _) -> i) points in
          List.iter (fun (seed, (sources, content, _)) ->
            check Alcotest.bool "the seed first, then the other point" true
              (sources = [ seed; List.find (( <> ) seed) ids ]);
            check Alcotest.bool "written" true (String.length content > 20))
            (Store.trial_syntheses store id);
          check Alcotest.int "none of the feed's" 0 (count "SELECT COUNT(*) FROM syntheses");
          (* posts again, by the draft as it is now: the points stay *)
          let again stage = ask (fun reply -> Rerun_trial { workspace = default_workspace; trial = id; stage; reply }) in
          check Alcotest.bool "no such trial" true
            (Result.is_error (ask (fun reply -> Rerun_trial { workspace = default_workspace; trial = id + 99; stage = `Posts; reply })));
          let changed = { lit with name = "Litigation, changed" } in
          Store.set_lab_draft store default_workspace ~by:"ann" (Yojson.Basic.to_string (Mode.to_json changed));
          check Alcotest.bool "posts again" true (again `Posts = Ok ());
          check Alcotest.bool "the trial is now the draft's" true
            (match Store.get_trial store id with Some t -> Util.contains t.trial_mode "Litigation, changed" | None -> false);
          wait 150 "its posts again" (fun () ->
            fst (Store.trial_progress store id) = 0 && List.length (Store.trial_posts store id) >= 2);
          check Alcotest.int "the same points" 2 (List.length (Store.trial_points store id));
          (* syntheses from other documents: one doc has no other to look in *)
          let elsewhere = { changed with synthesis_from = Mode.Other_documents } in
          Store.set_lab_draft store default_workspace ~by:"ann" (Yojson.Basic.to_string (Mode.to_json elsewhere));
          check Alcotest.bool "syntheses again" true (again `Syntheses = Ok ());
          check Alcotest.int "cleared" 0 (List.length (Store.trial_syntheses store id));
          wait 150 "the syntheses tried again" (fun () -> fst (Store.trial_progress store id) = 0);
          check Alcotest.int "one doc: nothing to write them with" 0 (List.length (Store.trial_syntheses store id));
          check Alcotest.int "and nothing failed" 0 (snd (Store.trial_progress store id));
          ctl.paused := false;   (* resumed: the workspace's own work goes on *)
          check Alcotest.bool "started from the draft" true
            (ask (fun reply -> Start_workspace { workspace = default_workspace; mode = `Draft; reply }) = Ok 1);
          check Alcotest.int "the lab cleared" 0 (List.length (Store.workspace_trials store default_workspace));
          check Alcotest.int "what trials left too" 0 (count "SELECT COUNT(*) FROM trial_points");
          check Alcotest.int "its syntheses too" 0 (count "SELECT COUNT(*) FROM trial_syntheses");
          check Alcotest.bool "a started workspace: no rerun" true
            (Result.is_error (ask (fun reply -> Rerun_trial { workspace = default_workspace; trial = id; stage = `Posts; reply })));
          check Alcotest.bool "a started workspace runs no trials" true (Result.is_error (trial [ doc ]));
          wait 150 "its own posts" (fun () -> count "SELECT COUNT(*) FROM dweets" >= 2)));
    check Alcotest.(option string) "its mode: the draft" (Some "litigation")
      (Option.map (fun (m : Mode.t) -> m.id) (Mode.of_workspace store default_workspace)));

  case "the lab: a trial's syntheses from other documents take their points from the trial's other docs" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let docs = Filename.concat data_dir "docs" in
    Sys.mkdir docs 0o755;
    List.iter (fun (name, text) ->
      Out_channel.with_open_text (Filename.concat docs name) (fun oc -> output_string oc (repeat 40 text)))
      [ ("fox.txt", "The quick brown fox jumps over the lazy dog. "); ("owl.txt", "The wise old owl hoots over the sleepy hill. ") ];
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let source = match Source.of_spec ~env ~data_dir ("dir:" ^ docs ^ "?interval=1") with
      | Ok s -> s | Error e -> Alcotest.fail e in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    let ask make =
      let reply, r = Eio.Promise.create () in
      Eio.Stream.add ctl.commands (make r);
      Eio.Promise.await reply in
    let draft = { Mode.research with synthesis_from = Mode.Other_documents } in
    Store.set_lab_draft store default_workspace ~by:"ann" (Yojson.Basic.to_string (Mode.to_json draft));
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[source] ~log_fn:ignore ctl)
        (fun () ->
          wait 150 "both texts" (fun () -> List.length (Store.docs_with_text store default_workspace) = 2);
          let both = List.map (fun (id, _, _) -> id) (Store.docs_with_text store default_workspace) in
          let id = match ask (fun reply -> Start_trial { workspace = default_workspace; by = "ann"; docs = both; chunks = 1; reply }) with
            | Ok id -> id | Error e -> Alcotest.fail e in
          wait 150 "the syntheses" (fun () ->
            fst (Store.trial_progress store id) = 0 && List.length (Store.trial_syntheses store id) >= 4);
          let doc_of point = List.find_map (fun (i, d, _, _) -> if i = point then Some d else None) (Store.trial_points store id) in
          List.iter (fun (seed, (sources, _, _)) ->
            check Alcotest.bool "the seed first" true (List.hd sources = seed);
            check Alcotest.int "with the other doc's two points" 2 (List.length (List.tl sources));
            List.iter (fun p -> check Alcotest.bool "each from the other doc" true (doc_of p <> doc_of seed)) (List.tl sources))
            (Store.trial_syntheses store id);
          check Alcotest.int "nothing failed" 0 (snd (Store.trial_progress store id)))));

  case "a new workspace from another: its sources again, inbox files linked, in setup" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let folder = Filename.concat data_dir "papers" in
    Util.mkdir_p folder;
    Out_channel.with_open_text (Filename.concat folder "fox.txt") (fun oc ->
      output_string oc (repeat 40 "The quick brown fox jumps over the lazy dog. "));
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let clock = Eio.Stdenv.clock env in
    let rec wait n what f = if not (f ()) then
        if n = 0 then Alcotest.fail ("timed out: " ^ what) else (Eio.Time.sleep clock 0.2; wait (n - 1) what f) in
    let ask make =
      let reply, r = Eio.Promise.create () in
      Eio.Stream.add ctl.commands (make r);
      Eio.Promise.await reply in
    let ok = function Ok v -> v | Error e -> Alcotest.fail e in
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[] ~log_fn:ignore ctl)
        (fun () ->
          let case = ok (ask (fun reply -> Create_workspace { name = "Case"; reply })) in
          let inbox = Source.inbox_dir ~data_dir case in
          Out_channel.with_open_text (Filename.concat inbox "letter.txt") (fun oc ->
            output_string oc (repeat 40 "Ann Roe wrote to Acme about the leak in March. "));
          ignore (ok (ask (fun reply -> Add_source { workspace = case; spec = "dir:" ^ folder ^ "?interval=1"; reply })));
          (* the folder is listed every second; the inboxes only every 5 s *)
          wait 150 "the case's text" (fun () -> Store.docs_with_text store case <> []);
          let copy, not_carried = ok (ask (fun reply -> Clone_workspace { from = case; name = "Case, again"; reply })) in
          check Alcotest.(list string) "every source carried over" [] not_carried;
          let copied = Filename.concat (Source.inbox_dir ~data_dir copy) "letter.txt" in
          check Alcotest.bool "the inbox file, linked: one file, two names" true
            ((Unix.stat copied).st_ino = (Unix.stat (Filename.concat inbox "letter.txt")).st_ino);
          check Alcotest.bool "in setup" true (Mode.of_workspace store copy = None);
          wait 150 "the copy's document, its text in" (fun () -> Store.docs_with_text store copy <> []);
          (* the same content: one text, shared, not extracted again *)
          let hash w = Store.live_docs store |> List.filter_map (fun (_, w', h, _) -> if w' = w then Some h else None) in
          check Alcotest.bool "the copy's document is the original's content" true
            (List.exists (fun h -> List.mem h (hash case)) (hash copy)))));

  case "a text too short to use fails, saying so" (fun () ->
    let data_dir = temp_dir "dwitter-e2e" in
    let docs = Filename.concat data_dir "docs" in
    Sys.mkdir docs 0o755;
    Out_channel.with_open_text (Filename.concat docs "short.txt") (fun oc -> output_string oc "Only a line.");
    let cfg = test_cfg ~port ~data_dir in
    let store = Store.open_db cfg.db_path in
    let source = match Source.of_spec ~env ~data_dir ("dir:" ^ docs ^ "?interval=1") with
      | Ok s -> s | Error e -> Alcotest.fail e in
    let ctl = { paused = ref false; commands = Eio.Stream.create 16;
                llm_active_docs = ref []; llm_status = ref []; source_status = ref [] } in
    let clock = Eio.Stdenv.clock env in
    let first sql = let r = ref None in
      ignore (Sqlite3.exec_not_null_no_headers store.db sql ~cb:(fun row -> r := Some row.(0))); !r in
    let error () = first "SELECT error FROM tasks WHERE status = 'failed'" in
    let rec wait deadline =
      if error () <> None then ()
      else if Eio.Time.now clock > deadline then Alcotest.fail "not failed within 20 s"
      else (Eio.Time.sleep clock 0.2; wait deadline) in
    Eio.Switch.run (fun sw ->
      Eio.Fiber.first
        (fun () -> Pipeline.watch ~env ~sw ~cfg ~store ~on_dweet:ignore ~on_synthesis:ignore
                     ~sources:[source] ~log_fn:ignore ctl)
        (fun () -> wait (Eio.Time.now clock +. 20.)));
    let e = Option.get (error ()) in
    check Alcotest.bool ("reason: " ^ e) true
      (Util.contains e "too little text" && Util.contains e "Only a line.");
    check Alcotest.bool "doc failed" true
      (first "SELECT status FROM docs" = Some "failed"));
]

(* --- Watcher: sources added and removed while it runs --- *)

let watcher env = [
  case "two workspaces holding the same file: two documents, apart" (fun () ->
    let data_dir = temp_dir "dwitter-watch" in
    let dir name = Filename.concat data_dir name in
    let src workspace name =
      match Source.of_spec ~env ~data_dir ("dir:" ^ dir name ^ "?interval=1") with
      | Ok s -> { s with workspace } | Error e -> Alcotest.fail e in
    let other = WorkspaceId 2 in
    let one = src default_workspace "one" and two = src other "two" in
    List.iter (fun d -> Out_channel.with_open_bin (Filename.concat (dir d) "a.txt")
                          (fun oc -> output_string oc "the same text")) ["one"; "two"];
    with_store @@ fun store ->
    ignore (Sqlite3.exec store.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Other', 0)");
    let queued = ref [] in
    let hooks = Watcher.{ log = (fun _ _ _ -> ()); queue = (fun _ id -> queued := id :: !queued);
                          requeue = (fun _ _ -> ()); drop = (fun _ _ ~also:_ -> ()) } in
    let w = Watcher.create ~store ~sources:[one; two] ~status:(ref []) ~hooks in
    let clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t) in
    let rec wait n f = if not (f ()) then
        if n = 0 then Alcotest.fail "timed out" else (Eio.Time.sleep clock 0.1; wait (n - 1) f) in
    Eio.Fiber.first (fun () -> Watcher.run w ~clock ~paused:(ref false)) (fun () ->
      wait 100 (fun () -> List.length !queued = 2);
      let id workspace = Option.get (Store.get_doc_id store ~workspace (Watcher.hash_file (Filename.concat (dir "one") "a.txt"))) in
      check Alcotest.bool "two documents" true (id default_workspace <> id other);
      (* the second workspace's folder goes: only its document is removed *)
      check Alcotest.bool "removed" true (Watcher.remove_source w ~workspace:other two.name);
      check Alcotest.bool "its doc removed" true (Store.get_doc_status store (id other) = Some Doc_status.Removed);
      check Alcotest.bool "the other stays" true (Store.get_doc_status store (id default_workspace) <> Some Doc_status.Removed)));

  case "a source added at run time is watched; removed, its docs are too" (fun () ->
    let data_dir = temp_dir "dwitter-watch" in
    let dir = Filename.concat data_dir "added" in
    let src = match Source.of_spec ~env ~data_dir ("dir:" ^ dir ^ "?interval=1") with
      | Ok s -> s | Error e -> Alcotest.fail e in
    Out_channel.with_open_bin (Filename.concat dir "a.txt") (fun oc -> output_string oc "some text");
    with_store @@ fun store ->
    let queued = ref [] in
    let hooks = Watcher.{ log = (fun _ _ _ -> ()); queue = (fun _ id -> queued := id :: !queued);
                          requeue = (fun _ _ -> ()); drop = (fun _ _ ~also:_ -> ()) } in
    let w = Watcher.create ~store ~sources:[] ~status:(ref []) ~hooks in
    let clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t) in
    let rec wait n f = if not (f ()) then
        if n = 0 then Alcotest.fail "timed out" else (Eio.Time.sleep clock 0.1; wait (n - 1) f) in
    Eio.Fiber.first (fun () -> Watcher.run w ~clock ~paused:(ref false)) (fun () ->
      check Alcotest.bool "added" true (Watcher.add_source w src = Ok ());
      check Alcotest.bool "twice" true (Result.is_error (Watcher.add_source w src));
      wait 100 (fun () -> !queued <> []);
      let doc_id = List.hd !queued in
      check Alcotest.int "listed" 1 (List.length (Store.source_files store ~workspace:src.workspace ~source:src.name));
      check Alcotest.bool "removed" true (Watcher.remove_source w ~workspace:src.workspace src.name);
      check Alcotest.bool "gone" false (Watcher.remove_source w ~workspace:src.workspace src.name);
      check Alcotest.bool "doc removed" true (Store.get_doc_status store doc_id = Some Doc_status.Removed);
      check Alcotest.int "no entries" 0 (List.length (Store.source_files store ~workspace:src.workspace ~source:src.name))));
]

(* --- Accounts --- *)

let accounts env = [
  case "setup, sign-in, passwords, invites" (fun () -> with_store (fun st ->
    let clock = Eio.Stdenv.clock env in
    let auth = Auth.create ~store:st ~password:"" ~api_tokens:[] in
    let ok = function Ok v -> v | Error e -> Alcotest.fail e in
    let err r = match r with Error _ -> true | Ok _ -> false in
    check Alcotest.bool "no users" false (Auth.has_users auth);
    check Alcotest.bool "sign-in needs setup" true
      (Auth.login ~clock auth ~name:"ann" ~password:"x" = Error `No_users);
    (* the owner, proven by the setup code *)
    check Alcotest.bool "wrong code" true
      (err (Auth.setup ~clock auth ~code:"nope" ~name:"ann" ~password:"password1" ~confirm:"password1"));
    let ann = ok (Auth.setup ~clock auth ~code:(Auth.setup_code auth)
                    ~name:"ann" ~password:"password1" ~confirm:"password1") in
    check Alcotest.bool "owner" true (ann.role = Role.Owner);
    check Alcotest.bool "only once" true
      (err (Auth.setup ~clock auth ~code:(Auth.setup_code auth)
              ~name:"bob" ~password:"password1" ~confirm:"password1"));
    check Alcotest.bool "sign in, any case" true
      (Result.is_ok (Auth.login ~clock auth ~name:"ANN" ~password:"password1"));
    check Alcotest.bool "wrong password" true
      (Auth.login ~clock auth ~name:"ann" ~password:"password2" = Error `Wrong);
    List.iter (fun (name, password) ->
      check Alcotest.bool (name ^ "/" ^ password) true
        (err (Auth.add_user auth ann ~name ~password)))
      ["", "password1"; "a b", "password1"; String.make 33 'a', "password1"; "bob", "short"; "Ann", "password1"];
    let bob_who = ok (Auth.add_user auth ann ~name:"bob" ~password:"password1") in
    (* one's own password: the current one is needed *)
    check Alcotest.bool "current needed" true
      (err (Auth.change_password ~clock auth bob_who ~session:None
              ~current:"wrong-one" ~password:"password2" ~confirm:"password2"));
    ok (Auth.change_password ~clock auth bob_who ~session:None
          ~current:"password1" ~password:"password2" ~confirm:"password2");
    check Alcotest.bool "new password" true
      (Result.is_ok (Auth.login ~clock auth ~name:"bob" ~password:"password2"));
    (* invites: once, for a user with no permission *)
    let token = ok (Auth.create_invite auth ann ()) in
    let cy = ok (Auth.accept_invite auth ~token ~name:"cy" ~password:"password1" ~confirm:"password1") in
    check Alcotest.bool "a user, granted nothing" true (cy.role = Role.User && cy.permissions = []);
    check Alcotest.bool "used up" true
      (err (Auth.accept_invite auth ~token ~name:"dee" ~password:"password1" ~confirm:"password1"));
    check Alcotest.bool "bad token" true
      (err (Auth.accept_invite auth ~token:"nope" ~name:"dee" ~password:"password1" ~confirm:"password1"))));

  case "permissions: the owner has all; a user what it is granted, never by itself; passwords are the owner's" (fun () -> with_store (fun st ->
    let clock = Eio.Stdenv.clock env in
    let auth = Auth.create ~store:st ~password:"" ~api_tokens:[] in
    let ok = function Ok v -> v | Error e -> Alcotest.fail e in
    let err r = match r with Error _ -> true | Ok _ -> false in
    let ann = ok (Auth.setup ~clock auth ~code:(Auth.setup_code auth)
                    ~name:"ann" ~password:"password1" ~confirm:"password1") in
    let id (w : who) = Option.get w.account in
    (* who someone is now, as a request would find them *)
    let now (w : who) = match Store.get_user st (id w) with
      | Some u -> { w with permissions = u.user_permissions } | None -> Alcotest.fail "gone" in
    let add name = ok (Auth.add_user auth ann ~name ~password:"password1") in
    check Alcotest.bool "the owner holds every permission" true (ann.permissions = Permission.all);
    let bob = add "bob" and cy = add "cy" in
    check Alcotest.bool "a new user holds none" true ((now bob).permissions = []);
    check Alcotest.bool "so manages no one" true (err (Auth.add_user auth (now bob) ~name:"eve" ~password:"password1"));
    ok (Auth.set_permissions auth ann ~id:(id bob) [ Permission.Manage_users ]);
    let bob = now bob in
    (* managing users: accounts, invites, others' permissions *)
    let eve = add "eve" in
    ignore (ok (Auth.add_user auth bob ~name:"fay" ~password:"password1"));
    ok (Auth.delete_user auth bob ~id:(id eve));
    ignore (ok (Auth.create_invite auth bob ()));
    ok (Auth.set_permissions auth bob ~id:(id cy) [ Permission.Create_workspaces ]);
    check Alcotest.bool "cy may now create workspaces" true (Policy.allows st (now cy) Policy.Create_workspace);
    (* never oneself, nor the owner; and no one's password *)
    check Alcotest.bool "not its own permissions" true
      (err (Auth.set_permissions auth bob ~id:(id bob) Permission.all));
    check Alcotest.bool "not delete itself" true (err (Auth.delete_user auth bob ~id:(id bob)));
    check Alcotest.bool "not the owner's permissions" true (err (Auth.set_permissions auth bob ~id:(id ann) []));
    check Alcotest.bool "not delete the owner" true (err (Auth.delete_user auth bob ~id:(id ann)));
    check Alcotest.bool "the owner can't be deleted at all" true (err (Auth.delete_user auth ann ~id:(id ann)));
    check Alcotest.bool "no one's password: it would make bob that account" true
      (err (Auth.reset_password auth bob ~id:(id cy) ~password:"password9"));
    ok (Auth.reset_password auth ann ~id:(id cy) ~password:"password9");
    (* a permission taken back takes effect at once *)
    ok (Auth.set_permissions auth ann ~id:(id bob) []);
    check Alcotest.bool "taken back" true (err (Auth.add_user auth (now bob) ~name:"gus" ~password:"password1"))));

  case "at the same moment: one owner, an invite used once" (fun () -> with_store (fun st ->
    let clock = Eio.Stdenv.clock env in
    let auth = Auth.create ~store:st ~password:"" ~api_tokens:[] in
    let setup name () = Auth.setup ~clock auth ~code:(Auth.setup_code auth)
                          ~name ~password:"password1" ~confirm:"password1" in
    let a, b = Eio.Fiber.pair (setup "ann") (setup "bob") in
    check Alcotest.int "one owner" 1 (List.length (List.filter Result.is_ok [a; b]));
    let owner = match a, b with Ok w, _ | _, Ok w -> w | _ -> Alcotest.fail "no owner" in
    let token = match Auth.create_invite auth owner () with
      | Ok t -> t | Error e -> Alcotest.fail e in
    let accept name () = Auth.accept_invite auth ~token ~name ~password:"password1" ~confirm:"password1" in
    let a, b = Eio.Fiber.pair (accept "cy") (accept "dee") in
    check Alcotest.int "one account" 1 (List.length (List.filter Result.is_ok [a; b]))));

  case "memberships: who may grant them, what they give, invites into a workspace" (fun () -> with_store (fun st ->
    let clock = Eio.Stdenv.clock env in
    let auth = Auth.create ~store:st ~password:"" ~api_tokens:[] in
    let ok = function Ok v -> v | Error e -> Alcotest.fail e in
    let err r = Result.is_error r in
    (* as the server does it: Policy, then Workspace *)
    let grant actor workspace user access =
      Result.bind (Policy.check st actor (Policy.Run_workspace workspace))
        (fun () -> Workspace.set_member st workspace ~user access) in
    let owner = ok (Auth.setup ~clock auth ~code:(Auth.setup_code auth) ~name:"ann" ~password:"password1" ~confirm:"password1") in
    let add name = ok (Auth.add_user auth owner ~name ~password:"password1") in
    let id (w : who) = Option.get w.account in
    let bob = add "bob" and cy = add "cy" in
    (* amy manages users *)
    let am = add "amy" in
    ok (Auth.set_permissions auth owner ~id:(id am) [ Permission.Manage_users ]);
    let am = { am with permissions = [ Permission.Manage_users ] } in
    let one = default_workspace and two = WorkspaceId 2 in
    ignore (Sqlite3.exec st.db "INSERT INTO workspaces (id, name, created_at) VALUES (2, 'Two', 0)");
    (* the owner grants anywhere; managing users grants no workspace *)
    ok (grant owner one (id bob) Access.Manager);
    check Alcotest.bool "managing users grants no membership" true
      (err (grant am one (id am) Access.Reader));
    check Alcotest.bool "nor shows a workspace" true (Policy.workspaces_of st (Some am) = []);
    check Alcotest.bool "the owner can't be made a member: it is in all" true
      (err (grant owner one (id owner) Access.Reader));
    (* a manager grants in its workspace only *)
    ok (grant bob one (id cy) Access.Reader);
    check Alcotest.bool "not in another" true (err (grant bob two (id cy) Access.Reader));
    check Alcotest.bool "cy reads one" true (Policy.access st (Some cy) one = Some Access.Reader);
    check Alcotest.bool "cy not two" true (Policy.access st (Some cy) two = None);
    check Alcotest.bool "the owner, everywhere" true (Policy.access st (Some owner) two = Some Access.Manager);
    (* the admin panel: a permission, or editing or running a workspace; not reading *)
    check Alcotest.bool "panel: am" true (Policy.may_use_panel st am);
    check Alcotest.bool "panel: bob" true (Policy.may_use_panel st bob);
    check Alcotest.bool "panel: not cy" false (Policy.may_use_panel st cy);
    (* invites into a workspace: from its manager or the owner, for a user *)
    let token = ok (Auth.create_invite auth bob ~membership:(one, Access.Editor) ()) in
    let dee = ok (Auth.accept_invite auth ~token ~name:"dee" ~password:"password1" ~confirm:"password1") in
    check Alcotest.bool "dee edits one" true (Policy.access st (Some dee) one = Some Access.Editor);
    check Alcotest.bool "not into another" true
      (err (Auth.create_invite auth bob ~membership:(two, Access.Reader) ()));
    check Alcotest.bool "a workspace's manager invites only into it" true (err (Auth.create_invite auth bob ()));
    check Alcotest.bool "managing users: no invites into a workspace (it could invite itself in)" true
      (err (Auth.create_invite auth am ~membership:(one, Access.Manager) ()));
    (* creating a workspace: a permission, not a side effect of managing one; the creator runs it *)
    check Alcotest.bool "a reader can't create" false (Policy.allows st cy Policy.Create_workspace);
    check Alcotest.bool "nor a manager without the permission" false (Policy.allows st bob Policy.Create_workspace);
    ok (Auth.set_permissions auth owner ~id:(id bob) [ Permission.Create_workspaces ]);
    let bob = { bob with permissions = [ Permission.Create_workspaces ] } in
    check Alcotest.bool "with it, bob can" true (Policy.allows st bob Policy.Create_workspace);
    Option.iter (fun user -> ignore (Workspace.set_member st two ~user Access.Manager)) (Policy.creator_member bob);
    check Alcotest.bool "bob runs two" true (Policy.access st (Some bob) two = Some Access.Manager);
    (* deleting an account takes its memberships *)
    ok (Auth.delete_user auth owner ~id:(id cy));
    check Alcotest.int "cy's membership gone" 0
      (List.length (List.filter (fun ((u : Store.user), _) -> u.user_name = "cy") (Store.members st ~workspace:one)))));

  case "the --owner-password account is an owner" (fun () -> with_store (fun st ->
    let clock = Eio.Stdenv.clock env in
    let auth = Auth.create ~store:st ~password:"from-the-flag" ~api_tokens:[] in
    check Alcotest.bool "an owner exists" true (Auth.has_users auth);
    let owner = match Auth.login ~clock auth ~name:"owner" ~password:"from-the-flag" with
      | Ok w -> check Alcotest.bool "stored nowhere" true (w.account = None); w
      | Error _ -> Alcotest.fail "sign in" in
    check Alcotest.bool "owner" true (owner.role = Role.Owner);
    check Alcotest.bool "manages users" true
      (Result.is_ok (Auth.add_user auth owner ~name:"bob" ~password:"password1"));
    check Alcotest.bool "its name is taken" true
      (Result.is_error (Auth.add_user auth owner ~name:"Owner" ~password:"password1"));
    check Alcotest.bool "password not changed here" true
      (Result.is_error (Auth.change_password ~clock auth owner ~session:None
         ~current:"from-the-flag" ~password:"password2" ~confirm:"password2"))));
]

(* --- Access: who may reach what, through the router --- *)

(* A store with Default and workspace 2 (a post in each); the owner ann,
   amy (account manager), bob (reader of 2), cy (manager of 2), and a bot
   reading 2; the router serving it on [port] while [f] runs. *)
type router = {
  st : Store.t; doc2 : int; item2 : int; broker : Server.broker;
  as_owner : (string * string) list; as_amy : (string * string) list; as_bob : (string * string) list;
  as_cy : (string * string) list; as_bot : (string * string) list; anyone : (string * string) list;
  status : ?meth:string -> ?body:string -> (string * string) list -> string -> int;
  get : (string * string) list -> string -> string;
}

let with_router env ~port f =
    with_store (fun st ->
    let two = WorkspaceId 2 in
    ignore (workspace_with_post st default_workspace (DocHash "h1"));
    let doc2 = workspace_with_post st two (DocHash "h2") in
    let bot_token = String.make 40 'b' in
    let auth = Auth.create ~store:st ~password:"" ~api_tokens:[(bot_token, (two, Access.Reader))] in
    let grant _ workspace user access = Workspace.set_member st workspace ~user access in
    let ok = function Ok v -> v | Error e -> Alcotest.fail e in
    let clock = Eio.Stdenv.clock env in
    let owner = ok (Auth.setup ~clock auth ~code:(Auth.setup_code auth) ~name:"ann" ~password:"password1" ~confirm:"password1") in
    let add name = ok (Auth.add_user auth owner ~name ~password:"password1") in
    let bob = add "bob" and amy = add "amy" and cy = add "cy" in
    (* amy manages users, and is a member of nothing *)
    ok (Auth.set_permissions auth owner ~id:(Option.get amy.account) [ Permission.Manage_users ]);
    let amy = { amy with permissions = [ Permission.Manage_users ] } in
    ok (grant owner two (Option.get bob.account) Access.Reader);
    ok (grant owner two (Option.get cy.account) Access.Manager);
    let cookie w = [("Cookie", "authId=" ^ Auth.start_session auth w)] in
    let as_owner = cookie owner and as_bob = cookie bob and as_amy = cookie amy and as_cy = cookie cy in
    let as_bot = [("Authorization", "Bearer " ^ bot_token)] and anyone = [] in
    let broker = Server.make_broker () in
    let ctx = Server.{
      store = st; broker; filter_cache = ref None; status_cache = make_status_cache ();
      ctl = { paused = ref false; commands = Eio.Stream.create 16;
              llm_active_docs = ref []; llm_status = ref []; source_status = ref [] };
      get_logs = (fun () -> []); post_now = (fun _ -> false); serve_mode = true; web_dir = None; data_dir = temp_dir "dwitter-router"; auth } in
    let base_url = Printf.sprintf "http://127.0.0.1:%d" port in
    let item2 = (List.hd (Store.get_feed st ~workspace:two ~limit:1 ~offset:0 ~item_type:(Some "dweet")
                            ~tags:[] ~docs:[] ())).fi_id in
    let get headers path = snd (Http_client.get ~env ~base_url ~path ~headers) in
    let status ?(meth = "GET") ?(body = "") headers path =
      if meth = "GET" then fst (Http_client.get ~env ~base_url ~path ~headers)
      else match Http_client.post ~env ~base_url ~path ~headers ~body with
        | _ -> 200
        | exception Http_client.Http_error (code, _) -> code in
    (* the server on a switch of its own: cancelled when [f] is done, it
       takes its connections with it, a stream waiting for its next event
       too *)
    Eio.Fiber.first
      (fun () -> Eio.Switch.run (fun sw -> Http_server.run ~env ~sw ~port (Server.make_handler ~env ctx)))
      (fun () -> f { st; doc2; item2; broker; as_owner; as_amy; as_bob; as_cy; as_bot; anyone; status; get }))

let access_tests env ~port = [
  case "each workspace's content, pipeline and the instance, by access and visibility" (fun () ->
    with_router env ~port (fun { st; doc2; item2; as_owner; as_amy; as_bob; as_cy; as_bot; anyone; status; _ } ->
        let expect name code headers ?meth path = check Alcotest.int name code (status ?meth headers path) in
        (* private workspaces: members only *)
        expect "anyone: Default's feed" 401 anyone "/api/feed";
        expect "the owner: any feed" 200 as_owner "/api/feed?workspace=2";
        expect "bob: his workspace" 200 as_bob "/api/feed?workspace=2";
        expect "bob: not Default" 403 as_bob "/api/feed";
        expect "bob: not Default's stream" 403 as_bob "/api/stream";
        expect "amy: no workspace at all" 403 as_amy "/api/feed?workspace=2";
        (* an item is found only by who may read its workspace *)
        expect "bob: an item of his" 200 as_bob (Printf.sprintf "/api/item?id=%d" item2);
        expect "anyone: not found" 404 anyone (Printf.sprintf "/api/item?id=%d" item2);
        (* a bot's token: its workspace, at its access *)
        expect "bot: its workspace" 200 as_bot "/api/feed?workspace=2";
        expect "bot: its own unless named" 200 as_bot "/api/feed";
        expect "bot: not another" 403 as_bot "/api/feed?workspace=1";
        expect "bot: a reader, not an editor" 403 as_bot "/api/sources?workspace=2";
        (* editing and running a workspace *)
        expect "bob, a reader: no sources" 403 as_bob "/api/sources?workspace=2";
        expect "cy, a manager: its jobs" 200 as_cy "/api/jobs?workspace=2";
        expect "cy: not Default's jobs" 403 as_cy "/api/jobs";
        expect "bob: no flags" 403 as_bob ~meth:"POST" (Printf.sprintf "/api/flag?id=%d" item2);
        expect "cy: no bump in Default" 403 as_cy ~meth:"POST" "/api/bump?id=1";
        expect "cy: bump in its own" 409 as_cy ~meth:"POST" (Printf.sprintf "/api/bump?id=%d" doc2);
        (* the instance is the owner's *)
        expect "cy: no stats" 403 as_cy "/api/stats";
        expect "cy: no pausing" 403 as_cy ~meth:"POST" "/api/pause";
        expect "cy: no retrying everything" 403 as_cy ~meth:"POST" "/api/retry";
        expect "the owner: stats" 200 as_owner "/api/stats";
        let weight who n = status ~meth:"POST" ~body:(Printf.sprintf {|{"id":2,"weight":%d}|} n) who "/api/workspaces/weight" in
        check Alcotest.int "cy: no weights, even its own workspace's" 403 (weight as_cy 3);
        check Alcotest.int "the owner sets weights" 200 (weight as_owner 3);
        check Alcotest.int "1 to 100" 400 (weight as_owner 0);
        check Alcotest.int "stored" 3 (Option.get (Store.get_workspace st (WorkspaceId 2))).ws_weight;
        (* its pipeline: paused and its strategy, by its managers *)
        let post who path body = status ~meth:"POST" ~body who path in
        check Alcotest.int "cy pauses 2" 200 (post as_cy "/api/workspaces/pause" {|{"id":2,"on":true}|});
        check Alcotest.int "cy sets 2's strategy" 200 (post as_cy "/api/workspaces/strategy" {|{"id":2,"strategy":"random"}|});
        check Alcotest.int "bob, a reader: no" 403 (post as_bob "/api/workspaces/pause" {|{"id":2,"on":false}|});
        check Alcotest.int "cy: not Default's" 403 (post as_cy "/api/workspaces/pause" {|{"id":1,"on":true}|});
        let ws2 = Option.get (Store.get_workspace st (WorkspaceId 2)) in
        check Alcotest.bool "paused, random" true (ws2.ws_paused && ws2.ws_strategy = Random);
        (* its feed: delivery, "more" and rewind, by its managers *)
        check Alcotest.int "cy: 2 at once" 200 (post as_cy "/api/workspaces/delivery" {|{"id":2,"delivery":"at_once"}|});
        check Alcotest.int "cy: 2's next post" 200 (post as_cy "/api/post?workspace=2" "");
        check Alcotest.int "cy: rewinds 2" 200 (post as_cy "/api/reset-feed?workspace=2" "");
        check Alcotest.int "cy: not Default's feed" 403 (post as_cy "/api/reset-feed" "");
        check Alcotest.bool "at once" true ((Option.get (Store.get_workspace st (WorkspaceId 2))).ws_delivery = At_once);
        (* the admin panel: amy (accounts) and cy (runs one), not bob *)
        expect "amy: the panel" 200 as_amy "/admin";
        expect "cy: the panel" 200 as_cy "/admin";
        expect "bob: no panel" 302 as_bob "/admin";
        (* visibility *)
        Store.set_visibility st default_workspace Visibility.Public;
        expect "public: anyone reads" 200 anyone "/api/feed";
        expect "public: reading only" 403 as_bob "/api/sources";
        Store.set_visibility st default_workspace Visibility.Internal;
        expect "internal: not anyone" 401 anyone "/api/feed";
        expect "internal: any user" 200 as_bob "/api/feed";
        expect "internal: any user, whatever their permissions" 200 as_amy "/api/feed";
        expect "internal: not another workspace's bot" 403 as_bot "/api/feed?workspace=1"));

  case "a workspace's mode: seen by its editors, started by its managers" (fun () ->
    with_router env ~port (fun { st; as_amy; as_bob; as_cy; anyone; status; get; _ } ->
      let start who = status ~meth:"POST" ~body:{|{"id":2,"mode":"litigation"}|} who "/api/workspaces/start" in
      check Alcotest.int "cy reads 2's" 200 (status as_cy "/api/mode?workspace=2");
      let body = get as_cy "/api/mode?workspace=2" in
      check Alcotest.bool "in setup, with the library" true
        (Util.contains body {|"mode":null|} && Util.contains body {|"id":"contract-review"|});
      check Alcotest.int "bob, a reader: no" 403 (status as_bob "/api/mode?workspace=2");
      check Alcotest.int "nor starts it" 403 (start as_bob);
      check Alcotest.int "amy: no" 403 (start as_amy);
      check Alcotest.int "not signed in: no" 401 (start anyone);
      check Alcotest.int "cy may, once the pipeline runs (serve mode here)" 409 (start as_cy);
      ignore (Mode.start st (WorkspaceId 2) (Option.get (Mode.find st "litigation")));
      check Alcotest.bool "its mode" true
        (Util.contains (get as_cy "/api/mode?workspace=2") {|"mode":{"format":2,"id":"litigation"|});
      check Alcotest.bool "the workspace list names it" true
        (Util.contains (get as_cy "/api/workspaces") {|"mode":{"id":"litigation","name":"Litigation"}|})));

  case "a source document: opened by its workspace's members, recorded" (fun () ->
    with_router env ~port (fun { st; as_owner; as_amy; as_bob; as_cy; anyone; status; get; _ } ->
      let dir = temp_dir "dwitter-docs" in
      let path = Filename.concat dir "memo.txt" in
      Out_channel.with_open_text path (fun oc -> output_string oc "the memo itself");
      Store.insert_doc st ~workspace:(WorkspaceId 2) ~source:("dir:" ^ dir) { file_name = "memo.txt"; file_path = path; hash = DocHash "memo" };
      let id = Option.get (Store.get_doc_id st ~workspace:(WorkspaceId 2) (DocHash "memo")) in
      let url = Printf.sprintf "/api/doc?id=%d" id in
      check Alcotest.string "cy, its manager: the file" "the memo itself" (get as_cy url);
      check Alcotest.int "bob, a reader, a member too" 200 (status as_bob url);
      check Alcotest.int "the owner" 200 (status as_owner url);
      check Alcotest.int "amy, no access to it: no" 403 (status as_amy url);
      check Alcotest.int "not signed in: no" 401 (status anyone url);
      check Alcotest.int "no such document" 404 (status as_cy "/api/doc?id=99999");
      Sys.remove path;
      check Alcotest.int "its file gone: said so" 404 (status as_cy url);
      ignore (status anyone "/api/me");
      let opened = List.filter (fun (e : Store.audit_entry) -> e.au_action = "GET /api/doc")
          (Store.audit_entries st ~scope:`All ~limit:50 ()) in
      check Alcotest.bool "each opening recorded, refusals too" true
        (List.exists (fun (e : Store.audit_entry) -> e.au_outcome = "ok") opened
         && List.exists (fun (e : Store.audit_entry) -> e.au_outcome = "refused") opened)));

  case "the library: saved by a workspace's managers, or those who may create workspaces" (fun () ->
    with_router env ~port (fun { as_owner; as_amy; as_bob; as_cy; status; _ } ->
      let lit = Option.get (List.find_opt (fun (m : Mode.t) -> m.id = "litigation") Mode.built_in) in
      let body id = Yojson.Basic.to_string (`Assoc [ ("mode", Mode.to_json { lit with id }) ]) in
      let save who id = status ~meth:"POST" ~body:(body id) who "/api/modes" in
      check Alcotest.int "cy, a manager" 200 (save as_cy "cy-lit");
      check Alcotest.int "bob, a reader: no" 403 (save as_bob "bob-lit");
      check Alcotest.int "amy, accounts only: no" 403 (save as_amy "amy-lit");
      check Alcotest.int "a built-in's id: refused" 400 (save as_cy "litigation");
      check Alcotest.int "the owner replaces cy's" 200 (save as_owner "cy-lit");
      check Alcotest.int "cy can't delete the owner's now" 400
        (status ~meth:"POST" ~body:{|{"id":"cy-lit"}|} as_cy "/api/modes/delete")));

  case "the audit log: every change and sign-in (not routine work), how it went, no passwords; who reads it" (fun () ->
    with_router env ~port (fun { st; item2; as_owner; as_amy; as_bob; as_cy; anyone; status; get; _ } ->
      let two = WorkspaceId 2 in
      ignore (status ~meth:"POST" ~body:"name=bob&password=nope" anyone "/api/login");
      ignore (status ~meth:"POST" ~body:{|{"name":"dee","role":"user","password":"secret-pass-1"}|} as_owner "/api/users/add");
      ignore (status ~meth:"POST" ~body:"wrong" as_bob (Printf.sprintf "/api/flag?id=%d" item2));
      ignore (status ~meth:"POST" ~body:{|{"id":2,"visibility":"internal"}|} as_cy "/api/workspaces/visibility");
      ignore (status ~meth:"POST" anyone "/api/pause");
      ignore (status ~meth:"POST" as_owner "/api/bump?id=1");
      (* an entry is written once its answer is sent: one more round trip, so
         the last one is in *)
      ignore (status anyone "/api/me");
      let entries scope = Store.audit_entries st ~scope ~limit:50 () in
      let find action = List.filter (fun (e : Store.audit_entry) -> e.au_action = action) (entries `All) in
      let one action = match find action with [e] -> e | l -> Alcotest.failf "%s: %d entries" action (List.length l) in
      let e = one "sign in" in
      check Alcotest.(pair string string) "a failed sign-in, by the name tried" ("bob", "refused") (e.au_actor, e.au_outcome);
      let e = one "POST /api/users/add" in
      check Alcotest.string "an account added: named, not its password" "name=dee role=user" e.au_target;
      check Alcotest.bool "no password anywhere" false
        (List.exists (fun (e : Store.audit_entry) ->
           let has s = Util.contains s "secret-pass" in has e.au_target || has e.au_detail) (entries `All));
      let e = one "POST /api/flag" in
      check Alcotest.(triple string string bool) "a refused flag: who, how, where" ("bob", "refused", true)
        (e.au_actor, e.au_outcome, Option.map fst e.au_workspace = Some two);
      let e = one "POST /api/workspaces/visibility" in
      check Alcotest.(pair string string) "visibility changed in 2" ("ok", "id=2 visibility=internal") (e.au_outcome, e.au_target);
      check Alcotest.(option string) "with the workspace's name" (Some "w2") (Option.map snd e.au_workspace);
      check Alcotest.string "pausing, not signed in" "refused" (one "POST /api/pause").au_outcome;
      check Alcotest.int "a bump is routine: not logged" 0 (List.length (find "POST /api/bump"));
      check Alcotest.bool "entries come with what a person reads" true
        (Util.contains (get as_owner "/api/audit?workspace=all") {|"label":"Added an account"|});
      (* who reads it: a workspace's managers its own, the owner all *)
      check Alcotest.int "cy reads 2's" 200 (status as_cy "/api/audit?workspace=2");
      check Alcotest.int "not Default's" 403 (status as_cy "/api/audit?workspace=1");
      check Alcotest.int "nor all" 403 (status as_cy "/api/audit?workspace=all");
      check Alcotest.int "bob, a reader: no" 403 (status as_bob "/api/audit?workspace=2");
      check Alcotest.int "amy: no" 403 (status as_amy "/api/audit?workspace=2");
      check Alcotest.int "the owner: all" 200 (status as_owner "/api/audit?workspace=all");
      (* a refusal from Policy is a 403, so a refused entry *)
      check Alcotest.int "cy: no members of Default" 403
        (status ~meth:"POST" ~body:{|{"id":1,"user":2,"access":"reader"}|} as_cy "/api/workspaces/members/set");
      ignore (status anyone "/api/me");
      let e = one "POST /api/workspaces/members/set" in
      check Alcotest.(pair string (option int)) "refused, in Default" ("refused", Some 1)
        (e.au_outcome, Option.map (fun (WorkspaceId n, _) -> n) e.au_workspace);
      (* invites: shown to whoever may revoke them, and revoked by them *)
      check Alcotest.int "cy invites into 2" 200
        (status ~meth:"POST" ~body:{|{"role":"user","workspace":2,"access":"reader"}|} as_cy "/api/invites");
      let invites who = match Yojson.Basic.from_string (get who "/api/users") with
        | `Assoc kv -> (match List.assoc_opt "invites" kv with
            | Some (`List l) -> List.filter_map (function
                | `Assoc i -> (match List.assoc_opt "id" i with Some (`Int n) -> Some n | _ -> None)
                | _ -> None) l
            | _ -> [])
        | _ -> [] in
      let id = match invites as_cy with [id] -> id | l -> Alcotest.failf "cy sees %d invites" (List.length l) in
      check Alcotest.(list int) "the owner sees it" [id] (invites as_owner);
      check Alcotest.(list int) "amy doesn't" [] (invites as_amy);
      check Alcotest.int "cy revokes it" 200
        (status ~meth:"POST" ~body:(Printf.sprintf {|{"id":%d}|} id) as_cy "/api/invites/delete");
      let csv = get as_cy "/api/audit?workspace=2&format=csv" in
      check Alcotest.bool "the export holds the flag" true (Util.contains csv "POST /api/flag");
      check Alcotest.int "and is recorded" 1 (List.length (find "export the audit log"));
      (* append-only, kept a year, outliving its workspace *)
      let sql q = Sqlite3.exec st.db q in
      check Alcotest.bool "no edits" true (sql "UPDATE audit SET outcome = 'ok'" <> Sqlite3.Rc.OK);
      check Alcotest.bool "no deletes within a year" true (sql "DELETE FROM audit" <> Sqlite3.Rc.OK);
      ignore (sql "INSERT INTO audit (at, actor, action, outcome) VALUES (unixepoch() - 400 * 86400, 'x', 'old', 'ok')");
      check Alcotest.int "past a year: forgotten" 1 (Store.forget_old_audit st);
      Store.purge_workspace st two;
      check Alcotest.bool "2 purged, its entries kept" true (entries (`Workspace two) <> [])));
]

(* --- Isolation: nothing crosses workspaces --- *)

(* An SSE client on [path]: -> a function giving each next event's data. *)
let sse_client ~env ~sw ~port ~headers path =
  let conn = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  Eio.Flow.copy_string
    (Printf.sprintf "GET %s HTTP/1.1\r\nHost: localhost\r\n%s\r\n" path
       (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers))) conn;
  let r = Eio.Buf_read.of_flow conn ~max_size:1_000_000 in
  let rec next () =
    let line = Eio.Buf_read.line r in
    if String.starts_with ~prefix:"data: " line then String.sub line 6 (String.length line - 6) else next () in
  next

let isolation_tests env ~port = [
  case "the live stream: each workspace hears its own posts" (fun () ->
    with_router env ~port (fun { st; item2; broker; as_owner; _ } ->
      Eio.Switch.run @@ fun sw ->
      let one = sse_client ~env ~sw ~port ~headers:as_owner "/api/stream?workspace=1"
      and two = sse_client ~env ~sw ~port ~headers:as_owner "/api/stream?workspace=2" in
      (* each is subscribed once its first (status) event is in *)
      ignore (one ()); ignore (two ());
      let item1 = (List.hd (Store.get_feed st ~workspace:default_workspace ~limit:1 ~offset:0
                             ~item_type:(Some "dweet") ~tags:[] ~docs:[] ())).fi_id in
      Server.broadcast_item broker st ~item_type:"dweet" item2;
      Server.broadcast_item broker st ~item_type:"dweet" item1;
      let content data = match Yojson.Basic.from_string data with
        | `Assoc kv -> (match List.assoc_opt "content" kv with Some (`String c) -> c | _ -> "")
        | _ -> "" in
      check Alcotest.string "Default's stream: only its post" "post in 1" (content (one ()));
      check Alcotest.string "2's stream: only its post" "post in 2" (content (two ()))));

  case "search, sources, feeds and the workspace list: one workspace's own" (fun () ->
    with_router env ~port (fun { st; as_owner; as_cy; get; _ } ->
      let two = WorkspaceId 2 in
      (* one search cache, asked about both workspaces in turn *)
      let cache = ref None in
      let docs w = (Store.search_filters st ~cache ~workspace:w ~source_label:Source.label ~query:"doc").hit_docs in
      check Alcotest.(list string) "Default's" ["doc1.pdf"] (docs default_workspace);
      check Alcotest.(list string) "then 2's, not Default's cached" ["doc2.pdf"] (docs two);
      check Alcotest.(list string) "and back" ["doc1.pdf"] (docs default_workspace);
      (* the same source name in both: counted apart *)
      check Alcotest.(list (pair string int)) "docs by source, per workspace"
        [("1 dir:/x", 1); ("2 dir:/x", 1)]
        (List.map (fun ((WorkspaceId n, name), k) -> (Printf.sprintf "%d %s" n name, k))
           (Store.get_stats st).docs_by_source);
      (* a feed of the same name in both: removed from one, the other stays *)
      Store.add_source st ~workspace:default_workspace ~name:"rss:x" ~spec:"rss:http://x";
      Store.add_source st ~workspace:two ~name:"rss:x" ~spec:"rss:http://x";
      Store.remove_source st ~workspace:two ~name:"rss:x";
      check Alcotest.(list string) "Default's feed stays" ["1 rss:x"]
        (List.map (fun (WorkspaceId n, name, _) -> Printf.sprintf "%d %s" n name) (Store.added_sources st));
      (* the workspace list: those one may see *)
      let names who = match Yojson.Basic.from_string (get who "/api/workspaces") with
        | `Assoc [("workspaces", `List l)] ->
          List.map (function `Assoc kv -> (match List.assoc_opt "name" kv with Some (`String n) -> n | _ -> "") | _ -> "") l
        | _ -> [] in
      check Alcotest.(list string) "cy: 2 only" ["w2"] (names as_cy);
      check Alcotest.(list string) "the owner: both" ["Default"; "w2"] (names as_owner)));
]

(* --- Task queue: workspaces take turns by weight, then the strategy --- *)

(* A queue over docs [ws_of] places in workspaces with [weights] (1 when
   unlisted), those in [paused] paused, Spread within each. *)
let queue ?(weights = []) ?(paused = ref []) ws_of =
  Task_queue.create ~workspace_of:(fun d -> WorkspaceId (List.assoc d ws_of))
    ~settings_of:(fun (WorkspaceId w) ->
      { Task_queue.weight = Option.value ~default:1 (List.assoc_opt w weights); paused = List.mem w !paused;
        strategy = Spread })

let fill q doc_id n =
  Task_queue.push_many q doc_id (List.init n (fun i ->
    { Task.id = doc_id * 1000 + i; doc_id; kind = Task.CompileChunk { chunk_idx = i };
      doc = { file_name = "d"; file_path = "d"; hash = DocHash "h" } }))

(* the docs of the next [n] tasks served *)
let serve q n = List.init n (fun _ -> (Task_queue.pop q).Task.doc_id)
let count x l = List.length (List.filter (( = ) x) l)

let task_queue_tests = [
  case "workspaces take equal turns, however much each has queued" (fun () ->
    let q = queue [(1, 1); (2, 2)] in
    fill q 1 100; fill q 2 10;
    let served = serve q 20 in
    check Alcotest.(pair int int) "10 each" (10, 10) (count 1 served, count 2 served);
    check Alcotest.(list int) "then the rest of 1's" (List.init 5 (fun _ -> 1)) (serve q 5));

  case "by weight: 3 to 1" (fun () ->
    let q = queue ~weights:[(1, 3)] [(1, 1); (2, 2)] in
    fill q 1 100; fill q 2 100;
    let served = serve q 40 in
    check Alcotest.(pair int int) "30 and 10" (30, 10) (count 1 served, count 2 served));

  case "back from idle: level with the others, no turns banked" (fun () ->
    let q = queue [(1, 1); (2, 2)] in
    fill q 1 100;
    ignore (serve q 50);
    fill q 2 100;
    let served = serve q 10 in
    check Alcotest.(pair int int) "5 each, not 10 for 2" (5, 5) (count 1 served, count 2 served));

  case "a bump goes first within its workspace, not before another's turn" (fun () ->
    let q = queue [(1, 1); (2, 2); (3, 2)] in
    fill q 1 10; fill q 2 10; fill q 3 10;
    Task_queue.set_boost q 3 Boost.Up;
    let served = serve q 6 in
    check Alcotest.int "1 keeps its turns" 3 (count 1 served);
    check Alcotest.(pair int int) "2's turns go to the bumped doc" (3, 0) (count 3 served, count 2 served));

  case "a trial goes before every workspace's turn, its own workspace paused or not" (fun () ->
    let paused = ref [1] in
    let q = queue ~paused [(1, 1); (2, 2)] in
    fill q 1 5; fill q 2 50;
    let trial i = { Task.id = 9000 + i; doc_id = 1; kind = Task.TrialCompile { trial_id = 7; chunk_idx = i };
                    doc = { file_name = "d"; file_path = "d"; hash = DocHash "h" } } in
    Task_queue.push_many q 1 [ trial 0; trial 1 ];
    let first = List.init 2 (fun _ -> Task_queue.pop q) in
    check Alcotest.bool "the two trial tasks first" true (List.for_all (fun (t : Task.t) -> Task.is_trial t.kind) first);
    check Alcotest.int "then only the workspace not paused" 0 (count 1 (serve q 10)));

  case "a paused workspace waits; resumed, it doesn't catch up" (fun () ->
    let paused = ref [1] in
    let q = queue ~paused [(1, 1); (2, 2)] in
    fill q 1 50; fill q 2 50;
    check Alcotest.int "only 2 while 1 is paused" 0 (count 1 (serve q 10));
    paused := []; Task_queue.wake q;
    (* level with the others: at most a turn ahead (it starts at the
       virtual time of the task being served), not catching up the ten
       turns it missed *)
    let served = serve q 10 in
    check Alcotest.bool "then turns, no catching up" true (count 1 served <= 6 && count 2 served >= 4));

  case "within a workspace, the strategy still spreads across its docs" (fun () ->
    let q = queue [(1, 1); (4, 1); (2, 2)] in
    fill q 1 10; fill q 4 10; fill q 2 10;
    let ones = List.filter (( <> ) 2) (serve q 8) in
    check Alcotest.(pair int int) "1's turns: its two docs in turn" (2, 2) (count 1 ones, count 4 ones));
]

let () =
  Eio_main.run @@ fun env ->
  let env = (env :> Eio_unix.Stdenv.base) in
  let port = 20000 + Random.State.int (Random.State.make_self_init ()) 20000 in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.first
    (fun () -> fake_llm ~env ~sw ~port)
    (fun () ->
      Alcotest.run ~and_exit:false "dwitter" [
        "generate", generate;
        "diagram",  diagram;
        "util",     util;
        "task",     task;
        "config",   config;
        "sources",  sources env;
        "html",     html_text;
        "accounts", accounts env;
        "http",     http env ~port:(port + 1);
        "access",   access_tests env ~port:(port + 2);
        "isolation", isolation_tests env ~port:(port + 3);
        "queue",    task_queue_tests;
        "delivery", delivery_tests;
        "audit",    audit_tests;
        "mode",     mode_tests;
        "field",    field_tests;
        "cite",     cite_tests;
        "watcher",  watcher env;
        "meaning",  meaning_tests;
        "store",    store;
        "liveness", liveness;
        "gc",       gc_tests;
        "workspace", workspace_tests;
        "llm",      llm env ~port;
        "pipeline", pipeline env ~port;
      ])
