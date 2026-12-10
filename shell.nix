{ pkgs ? import <nixpkgs> {} }:
let
  op = pkgs.ocamlPackages;
in
pkgs.mkShell {
  buildInputs = with op; [
    ocaml dune_3 findlib utop ocaml-lsp ocamlformat
    eio eio_main yojson
    base64 digestif ssl ocaml_sqlite3 cstruct decompress alcotest
  ] ++ [
    pkgs.pkg-config pkgs.openssl pkgs.sqlite pkgs.mupdf pkgs.poppler-utils pkgs.just
  ];
}
