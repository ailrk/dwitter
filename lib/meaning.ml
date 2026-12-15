open Types

let embed_text (p : poi) =
  let text = function Field.Text_v s -> Some s | _ -> None in
  String.concat "\n" (p.fact :: List.filter_map (fun (_, v) -> text v) p.fields)

let unit v =
  let norm = sqrt (Array.fold_left (fun sum x -> sum +. x *. x) 0. v) in
  if norm = 0. then v else Array.map (fun x -> x /. norm) v

let to_blob v =
  let b = Bytes.create (4 * Array.length v) in
  Array.iteri (fun i x -> Bytes.set_int32_le b (4 * i) (Int32.bits_of_float x)) v;
  Bytes.to_string b

let of_blob s =
  Array.init (String.length s / 4) (fun i -> Int32.float_of_bits (String.get_int32_le s (4 * i)))

type index = { ids : int array; docs : int array; vecs : float array array }

let index points =
  let points = Array.of_list points in
  { ids = Array.map (fun (id, _, _) -> id) points
  ; docs = Array.map (fun (_, doc, _) -> doc) points
  ; vecs = Array.map (fun (_, _, v) -> v) points }

let size i = Array.length i.ids

let dot a b =
  let sum = ref 0. in
  for k = 0 to min (Array.length a) (Array.length b) - 1 do
    sum := !sum +. a.(k) *. b.(k)
  done;
  !sum

let nearest i ~k ~keep query =
  let scored =
    List.init (size i) Fun.id
    |> List.filter (fun n -> keep i.ids.(n) i.docs.(n))
    |> List.map (fun n -> (dot i.vecs.(n) query, i.ids.(n)))
  in
  (* best first; a tie goes to the earlier point, so a search is repeatable *)
  List.sort (fun (a, ia) (b, ib) -> match compare b a with 0 -> compare ia ib | c -> c) scored
  |> List.filteri (fun n _ -> n < k)
  |> List.map snd
