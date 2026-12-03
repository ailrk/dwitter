default:
    @just --list

build:
    dune build

dev:
    dune build --watch &
    dune exec bin/main.exe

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
