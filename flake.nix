{
  description = "dwitter";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/48652e9d5aea46e555b3df87354280d4f29cd3a3";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs      = nixpkgs.legacyPackages.${system};
        ocamlPkgs = pkgs.ocamlPackages;
      in
      {
        devShells.default = pkgs.mkShell {
          buildInputs = with ocamlPkgs; [
            # toolchain
            ocaml
            dune_3
            findlib
            utop
            ocaml-lsp
            ocamlformat

            # runtime deps
            eio
            eio_main
            yojson
            base64
            digestif
            ssl
            ocaml_sqlite3
            cstruct
            alcotest
          ] ++ [
            pkgs.pkg-config
            pkgs.openssl
            pkgs.sqlite
            pkgs.mupdf
            pkgs.poppler-utils
            pkgs.just
          ];
        };

        packages.default = ocamlPkgs.buildDunePackage {
          pname   = "dwitter";
          version = builtins.head   # one place for the version: dune-project
            (builtins.match ".*\\(version ([^)]+)\\).*" (builtins.readFile ./dune-project));
          src     = ./.;
          buildInputs = with ocamlPkgs; [
            eio eio_main
            yojson base64 digestif ssl
            ocaml_sqlite3 cstruct
          ];
          nativeBuildInputs = [ pkgs.makeWrapper ];
          # the PDF tools dwitter runs: pdftotext, pdfinfo (poppler), mutool (mupdf)
          postFixup = ''
            wrapProgram $out/bin/dwitter \
              --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.poppler-utils pkgs.mupdf ]}
          '';
        };
      }) // {
    nixosModules.default = import ./module.nix;
  };
}
