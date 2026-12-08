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
            ppx_deriving_yojson
            base64
            digestif
            ssl
            ocaml_sqlite3
            ppx_deriving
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
          version = "0.1.0";
          src     = ./.;
          buildInputs = with ocamlPkgs; [
            eio eio_main
            yojson ppx_deriving_yojson base64 digestif ssl
            ocaml_sqlite3 ppx_deriving cstruct
          ];
          postInstall = ''
            mkdir -p $out/share/dwitter/js
            cp -r js/dist $out/share/dwitter/js/dist
          '';
        };
      }) // {
    nixosModules.default = import ./module.nix;
  };
}
