default:
    @just --list

build:
    dune build

# serves the web UI from js/dist, so edits show without a rebuild
dev *args:
    dune build --watch &
    dune exec bin/main.exe -- --web-dir js/dist {{args}}

test:
    dune test

fmt:
    dune fmt

clean:
    dune clean

run *args:
    dune exec bin/main.exe -- {{args}}

debug pdf:
    dune exec bin/main.exe -- --debug {{pdf}}

repl:
    dune utop lib

release:
    dune build --release
