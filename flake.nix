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
        version   = builtins.head   # one place for the version: dune-project
          (builtins.match ".*\\(version ([^)]+)\\).*" (builtins.readFile ./dune-project));

        dwitter = ocamlPkgs.buildDunePackage {
          pname   = "dwitter";
          inherit version;
          src     = ./.;
          buildInputs = with ocamlPkgs; [
            eio eio_main
            yojson base64 digestif ssl
            ocaml_sqlite3 cstruct decompress
          ];
          nativeBuildInputs = [ pkgs.makeWrapper ];
          # the PDF tools dwitter runs: pdftotext, pdfinfo (poppler), mutool (mupdf)
          postFixup = ''
            wrapProgram $out/bin/dwitter \
              --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.poppler-utils pkgs.mupdf ]}
          '';
        };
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
            decompress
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

        packages = {
          default = dwitter;
          inherit dwitter;
        } // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          # docker load < $(nix build .#docker --print-out-paths)
          docker = pkgs.dockerTools.buildLayeredImage {
            name = "dwitter";
            tag  = version;
            # /data: everything dwitter keeps; /tmp for the tools it runs
            fakeRootCommands = ''
              mkdir -p data tmp
              chown 1000:1000 data
              chmod 1777 tmp
            '';
            config = {
              Entrypoint   = [ "${dwitter}/bin/dwitter" ];
              User         = "1000:1000";
              WorkingDir   = "/data";
              Env = [
                "DWITTER_DATA_DIR=/data"
                "HOME=/data"
                "SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt"
              ];
              ExposedPorts = { "8080/tcp" = { }; };
              Volumes      = { "/data" = { }; };
            };
          };
        };
      }) // {
    nixosModules.default = import ./module.nix;
  };
}
