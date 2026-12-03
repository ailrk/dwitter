# dwitter

A twitter for docs. Drop PDFs in, get a feed of interesting posts out.

Dwitter watches a directory (or S3 bucket) for PDF files, extracts their text,
uses a local LLM to distill points of interest, and generates short posts from
them. Everything runs locally via [Ollama](https://ollama.com).

## How it works

1. **Extract** — pull text from the PDF (native text layer or vision OCR for scanned pages)
2. **Compile** — the LLM reads chunks and extracts points of interest (facts, why they matter, hooks)
3. **Generate** — each point becomes a short post
4. **Synthesize** — periodically consolidate point of interests of the same document.

Posts accumulate in a SQLite database and are served through a small web UI.

## Requirements

- [Nix](https://nixos.org) (flake) **or** OCaml 5+ with opam
- [Ollama](https://ollama.com) running locally
- `pdftotext` (poppler) for text-based PDFs, `mutool` (mupdf) for scanned PDFs — both included via Nix

## Quick start

```sh
# pull the models
ollama pull qwen3.5:4b-q4_K_M
ollama pull nomic-embed-text

# enter dev shell and run
nix develop
dune exec bin/main.exe -- --llm-backend http://localhost:11434,qwen3.5:4b-q4_K_M
```

Open `http://localhost:8080` for the feed, `http://localhost:8080/admin` for the
admin panel.

Drop PDFs into `_cache/docs/` in the same directory and they'll be picked up
automatically.

To serve an already-processed database without Ollama (e.g. on a lightweight
server where you can't run a llm):

```sh
dune exec bin/main.exe -- --serve --db /path/to/dwitter.db
```

In serve mode the pipeline tab in the admin panel shows an "In Serve Mode" notice instead of the job queue.

## Configuration

Options can be set via a CLI flag or an environment variable — the env var is
checked first, the flag overrides it.

| Flag | Env var | Default | Notes |
|------|---------|---------|-------|
| `--port` | `DWITTER_PORT` | `8080` | |
| `--db` | `DWITTER_DB` | `dwitter.db` | SQLite file path |
| `--llm-backend` | `DWITTER_LLM_BACKENDS` | **required** | `url,model[,concurrency]` — repeatable, see below |
| `--embed-model` | `DWITTER_EMBED_MODEL` | `nomic-embed-text` | |
| `--watch-dir` | `DWITTER_WATCH_DIR` | `_cache/docs` | Local PDF directory |
| `--s3-bucket` | `DWITTER_S3_BUCKET` | — | Setting this enables S3 mode |
| `--s3-prefix` | `DWITTER_S3_PREFIX` | — | Key prefix within the bucket |
| `--s3-url` | `DWITTER_S3_URL` / `AWS_ENDPOINT_URL` | — | Custom S3 endpoint (e.g. Cloudflare R2) |
| `--s3-region` | `DWITTER_S3_REGION` / `AWS_DEFAULT_REGION` | `us-east-1` | |
| `--admin-password` | `DWITTER_ADMIN_PASSWORD` | — | See [Authorization](#authorization) |
| `--web-dir` | `DWITTER_WEB_DIR` | `js/dist` | Static file directory |
| `--paused` | — | — | Start with pipeline paused |
| `--serve` | `DWITTER_SERVE` | — | Serve-only mode: no pipeline, no Ollama required |
| `--debug <pdf>` | — | — | Run end-to-end on one file and exit |

S3 credentials are read from `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY`.

### LLM backends

`--llm-backend` takes `url[,model[,concurrency]]` and can be repeated to distribute work across multiple Ollama instances:

```sh
dune exec bin/main.exe -- \
  --llm-backend http://host-a:11434,qwen3.5:4b-q4_K_M,2 \
  --llm-backend http://host-b:11434,qwen3.5:4b-q4_K_M,2
```

The env var `DWITTER_LLM_BACKENDS` accepts the same format with `;` between entries:
```
DWITTER_LLM_BACKENDS="http://host-a:11434,qwen3.5:4b-q4_K_M,2;http://host-b:11434,qwen3.5:4b-q4_K_M,2"
```

Work is dispatched to whichever slot is free first.

## Authorization

By default the feed (`/`) and admin (`/admin`) are both public.

Set `--admin-password` (or `DWITTER_ADMIN_PASSWORD`) to protect the admin panel.
The password is hashed with a random salt on startup; the plaintext is never
kept in memory. A session token is issued on login and stored in
`sessionStorage`, so it lasts until the tab is closed.

The public feed remains accessible without a password regardless of this
setting.

## Pipeline strategies

The admin panel lets you choose how the pipeline schedules work across documents:

- **Spread** — round-robin across all docs
- **Focused** — concentrate on the doc with the most pending work
- **Synthesis** — drain synthesis tasks first, then spread
- **Random** — random doc selection

Bump a doc to bring it to the front; drop one to push it to the back. The bump
status is preserved across restart.


## Admin panel

The admin panel (`/admin`) is updated in real time via a Server-Sent Events
stream. The browser reacts the moment new data is available. All heavy database
queries run in a background fiber on a dedicated connection so HTTP handlers
never block.
