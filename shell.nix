{ pkgs ? import <nixpkgs> {} }:
let
  op = pkgs.ocamlPackages;
in
pkgs.mkShell {
  buildInputs = with op; [
    ocaml dune_3 findlib utop ocaml-lsp ocamlformat
    eio eio_main yojson ppx_deriving_yojson
    base64 digestif ssl ocaml_sqlite3 ppx_deriving cstruct alcotest
  ] ++ [
    pkgs.pkg-config pkgs.openssl pkgs.sqlite pkgs.mupdf pkgs.poppler-utils pkgs.just
    pkgs.sqlite-vec
  ];
  shellHook = ''
    export SQLITE_VEC_PATH="${pkgs.sqlite-vec}/lib/vec0.so"
  '';
}
