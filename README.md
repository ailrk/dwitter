# dwitter

A twitter for documents. Drop PDFs in, get a feed of interesting posts out.

Dwitter watches any number of sources (directories, S3 buckets, RSS/Atom feeds) for documents, extracts their text,
uses an LLM to distill points of interest, and generates short posts from
them. It talks to any OpenAI-compatible API, so it can run fully locally
([Ollama](https://ollama.com), llama.cpp, vLLM, LM Studio) or against a hosted
provider.

## How it works

1. **Extract** — pull text from the PDF (native text layer or vision OCR for scanned pages)
2. **Compile** — the LLM reads chunks and extracts points of interest (facts, why they matter, hooks)
3. **Generate** — each point becomes a short post
4. **Synthesize** — periodically consolidate point of interests of the same document.

Posts accumulate in a SQLite database and are served through a small web UI.

## Requirements

- [Nix](https://nixos.org) (flake) **or** OCaml 5+ with opam
- An OpenAI-compatible LLM server (e.g. [Ollama](https://ollama.com)) with a chat
  model, an embedding model and, for scanned PDFs, a vision model
  (`glm-ocr:latest` by default, see `--ocr-model`)
- `pdftotext` (poppler) for text-based PDFs, `mutool` (mupdf) for scanned PDFs — both included via Nix

## Quick start

```sh
# start Ollama with a context window that fits a chunk, and pull the models
OLLAMA_CONTEXT_LENGTH=8192 ollama serve &
ollama pull qwen3.5:4b-q4_K_M # any model you want.
ollama pull nomic-embed-text
ollama pull glm-ocr        # only needed for scanned PDFs

# enter dev shell and run (Ollama serves the OpenAI API under /v1)
nix develop
dune exec bin/main.exe -- --llm-backend http://localhost:11434/v1,qwen3.5:4b-q4_K_M
```

Open `http://localhost:8080` for the feed, `http://localhost:8080/admin` for the
admin panel.

Drop PDFs into `_cache/docs/` in the same directory and they'll be picked up
automatically.

Make sure the server's context window fits a chunk — see [Server-side settings]
(#server-side-settings).

To serve an already-processed database without an LLM (e.g. on a lightweight
server):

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
| `--llm-backend` | `DWITTER_LLM_BACKENDS` | **required** | `base_url,model[,option...]` — repeatable, see below |
| — | `DWITTER_LLM_API_KEY` | — | Sent as `Authorization: Bearer …` to every backend (env only, so it stays out of `ps`) |
| `--embed-model` | `DWITTER_EMBED_MODEL` | `nomic-embed-text` | |
| `--ocr-model` | `DWITTER_OCR_MODEL` | `glm-ocr:latest` | Vision model for scanned PDFs |
| `--local-concurrency` | `DWITTER_LOCAL_CONCURRENCY` | `2` | Parallel non-LLM tasks (text extraction, page rendering) |
| `--source` | `DWITTER_SOURCES` | `dir:_cache/docs` | Where documents come from — repeatable, see [Sources](#sources) |
| `--admin-password` | `DWITTER_ADMIN_PASSWORD` | — | See [Authorization](#authorization) |
| `--api-tokens-file` | `DWITTER_API_TOKENS_FILE` | — | Bearer tokens for bots, see [API tokens](#api-tokens-bots) |
| `--web-dir` | `DWITTER_WEB_DIR` | `js/dist` | Static file directory |
| `--paused` | — | — | Start with pipeline paused |
| `--serve` | `DWITTER_SERVE` | — | Serve-only mode: no pipeline, no LLM required |
| `--debug <pdf>` | — | — | Run end-to-end on one file and exit |

### Sources

Each `--source` is `<kind>:<target>`; repeat the flag to watch several at
once (`DWITTER_SOURCES` takes the same specs separated by `;`):

```sh
dune exec bin/main.exe -- --llm-backend ... \
  --source dir:/srv/papers \
  --source "s3://papers/inbox?endpoint=https://example.r2.cloudflarestorage.com&region=auto"
```

| Kind | Spec | Default interval |
|---|---|---|
| Directory | `dir:PATH[?interval=SECONDS]` | 5s |
| S3 / R2 / MinIO | `s3://BUCKET[/PREFIX][?endpoint=URL&region=REGION&interval=SECONDS]` | 60s (LIST requests are billed) |
| RSS / Atom feed | `rss:URL[#interval=SECONDS]` | 15 min |

- `endpoint` defaults to `AWS_ENDPOINT_URL` (AWS when unset), `region` to
  `AWS_DEFAULT_REGION` or `us-east-1`. Credentials come from
  `AWS_ACCESS_KEY_ID` / `AWS_SECRET_ACCESS_KEY`, shared by all S3 sources.
- A doc is its content: the same file in two sources is one doc, and a file
  moving between sources is a rename (its work and posts carry over). Each doc
  records the source it currently lives in.
- Sources are watched independently: one that fails to list (S3 down) is
  retried without affecting the others, and nothing it held is removed until
  it lists again. A source dropped from the configuration has its docs marked
  removed at the next start.
- An unknown kind or parameter, a bad value, or the same source twice stops
  dwitter at startup.

**Feeds.** Each feed item becomes a doc named after its title. Its text is the
feed's own full content when the feed carries it; otherwise dwitter downloads
the linked article and keeps its main text (navigation, ads and scripts
dropped). A link to a PDF (arXiv, for instance) is processed as that PDF; an
article that can't be fetched (403, paywall) falls back to the feed's summary,
which is skipped when too short. Feed parameters go after `#`, so the feed
URL keeps its own query string:
`rss:https://example.org/feed?format=rss#interval=1800`.

- Items that scroll off the feed are kept — nothing was deleted.
- An item is processed once; it is fetched again only if the feed's date for
  it changes (an update), not when its summary's counters move.
- The first poll takes in the whole feed as it stands.

Files in `dir:` sources are yours and are never touched.

### Local files and garbage collection

Downloaded S3 objects and feed items (`_cache/s3`, `_cache/rss`), rendered
page images (`_cache/tmp`) and OCR page texts (in the database) are only read
until a doc's text is stored; every later stage reads the text from the
database. So they are collected:

- **At once:** when a doc's text is stored, or the doc is removed, its copies,
  page images and page texts are deleted.
- **By a sweep every minute:** whatever that missed (crashes, interrupted
  downloads, stale versions, caches of sources no longer configured) is
  deleted, by checking each file against the database: a file is kept while
  its doc still needs it. Copies younger than 2 minutes are left alone, as
  they may be downloads not yet registered.

A doc waiting for a retry keeps its files. What dwitter learned about each
source entry is stored in the database, so a restart doesn't download
anything again; a needed copy that went missing is downloaded again. Each
run logs one `(gc) run` line with the space it freed and the total since
start.

### LLM backends

`--llm-backend` takes `base_url,model[,option...]`, where `base_url` is the
root of an OpenAI-compatible API (dwitter appends `/chat/completions` and
`/embeddings`). `http://` and `https://` both work. Options:

| Option | Default | |
|---|---|---|
| `concurrency=N` | `1` | Parallel requests to this backend. A bare `N` also works. |
| `reasoning_effort=VALUE` | not sent | Sent as the standard `reasoning_effort` field on compile/dweet/synthesis calls. For reasoning models, `none` turns thinking off — on Ollama with qwen3.5 that made a short call ~20× faster. Leave it unset for models that don't reason: some servers reject the field. |

An unknown option or a bad value stops dwitter at startup. Repeat the flag to
spread work across servers:

```sh
dune exec bin/main.exe -- \
  --llm-backend http://host-a:11434/v1,qwen3.5:4b-q4_K_M,concurrency=2,reasoning_effort=none \
  --llm-backend http://host-b:8000/v1,Qwen/Qwen3-8B,concurrency=4
```

| Server | `base_url` |
|--------|------------|
| Ollama | `http://host:11434/v1` |
| llama.cpp (`llama-server`) | `http://host:8080/v1` |
| vLLM | `http://host:8000/v1` |
| Hosted providers | their documented base URL, e.g. `https://api.openai.com/v1` (set `DWITTER_LLM_API_KEY`) |

The env var `DWITTER_LLM_BACKENDS` accepts the same format with `;` between entries:
```
DWITTER_LLM_BACKENDS="http://host-a:11434/v1,qwen3.5:4b-q4_K_M,concurrency=2,reasoning_effort=none;http://host-b:8000/v1,Qwen/Qwen3-8B,concurrency=4"
```

Each unit of concurrency is a slot with its own runner, so the number of LLM
requests in flight is exactly the sum of the backends' concurrency. Work that
needs no LLM (text extraction, page rendering) runs separately on
`--local-concurrency` runners and never waits behind LLM work. A task counts
as running only while it actually runs. Each request sends only
standard fields — `model`, `messages`, `temperature`, `stream`,
`response_format: {"type": "json_object"}` where JSON is expected, and
`reasoning_effort` when the backend sets it. Startup logs each backend with
its options.

If a backend goes down (connection errors, timeouts, HTTP 5xx/429, or it
rejects the key or model), a circuit breaker stops sending it work after 3
consecutive failures, then probes it after 10s, doubling up to 5 minutes until
it answers. Other backends keep working meanwhile, and the affected tasks
simply wait — an outage doesn't use up their retries. The admin panel shows
each backend's state.

### Server-side settings

Model tuning is the server's job; dwitter sends none of it. In particular:

- **Context length.** Documents are split into ~12,000-character chunks, so
  the model needs a context of at least **8192 tokens**. Servers with a smaller
  default truncate the input silently. Ollama: set `OLLAMA_CONTEXT_LENGTH=8192`
  for `ollama serve`, or `PARAMETER num_ctx 8192` in a Modelfile. llama.cpp:
  `-c 8192`. vLLM: `--max-model-len 8192` or more.
- **Reasoning ("thinking") mode** can be turned off server-side for speed;
  dwitter strips `<think>…</think>` blocks either way.

## Authorization

By default the feed (`/`) and admin (`/admin`) are both public.

Set `--admin-password` (or `DWITTER_ADMIN_PASSWORD`) to protect the admin panel.
The password is hashed with a random salt on startup; the plaintext is never
kept in memory.

Each login gets its own random session token in an `HttpOnly`,
`SameSite=Strict` cookie that lasts until the browser is closed. Sessions
expire server-side after 24 hours, and logging out revokes the session. Behind
a TLS-terminating proxy that sets `X-Forwarded-Proto: https`, the cookie is
also marked `Secure`. Failed logins cost a second each, so passwords can't be
guessed faster than about one per second.

The public feed remains accessible without a password regardless of this
setting.

### API tokens (bots)

Bots authenticate with `Authorization: Bearer <token>` instead of a login.
Put tokens in a file, one per line (blank lines and `#` comments are ignored,
so comment which bot owns which token), and pass it with `--api-tokens-file`
or `DWITTER_API_TOKENS_FILE`. Tokens shorter than 32 characters are ignored;
generate one with `openssl rand -hex 32`. A token grants the same rights as an
admin login. The admin API is open to everyone only when neither a password
nor any token is configured.

Tokens travel in a header, so expose dwitter to other machines only through a
TLS-terminating proxy (Caddy, nginx). For the stream, turn the proxy's
response buffering off (Caddy `flush_interval -1`, nginx `proxy_buffering off`).

## API

The web UI and bots use the same endpoints. Errors are always JSON,
`{"error": "..."}`, with 400 for bad parameters, 401 without valid
credentials, 404 for unknown paths, and 500 for server errors.

### Reading (public)

Every item (dweet or synthesis) has the same shape everywhere, including a
`cursor`: its place in publishing order.

```json
{"type": "dweet", "id": 2873, "cursor": "1796757698.19188_d2873",
 "content": "...", "tags": ["..."], "created_at": 1796757698.19,
 "source_doc": "book.pdf", "doc_id": 329, "diagram": "...", "doc_position": 0.25}
```

Syntheses have `source_docs` / `doc_ids` (lists) instead of `source_doc` / `doc_id`.

| Endpoint | |
|---|---|
| `GET /api/feed` | Newest first, `limit` ≤ 100 (default 20). Page with `before=<cursor>` (older items) or `after=<cursor>` (items published since, **oldest first**). Filters: `type=dweet\|synthesis`, `tags=a,b`, `docs=name,...` |
| `GET /api/item?type=&id=` | One item |
| `GET /api/random` | A random item |
| `GET /api/filter-search?q=` | Doc names and tags matching `q` |
| `GET /api/stream` | Server-sent events: each newly published item, with its cursor as the event `id`, plus `{"type":"status"}` pings |

**Following the feed without missing anything:** remember the cursor of the
last item you handled. Reconnect to `/api/stream` with that cursor in the
`Last-Event-ID` header (browsers' `EventSource` does this automatically):
everything published since is replayed first, oldest first, then live items
follow. Polling `GET /api/feed?after=<cursor>` until it returns `[]` works too.

### Example: Telegram bot

`examples/bots/telegram_bot.py` (Python, standard library only) posts every new
dweet and synthesis to a Telegram chat. It follows `/api/stream`, keeps the
last cursor in a state file and resumes with `Last-Event-ID`, so nothing is
lost or repeated across restarts; a first run starts from the newest item.

```sh
TELEGRAM_BOT_TOKEN=123:ABC TELEGRAM_CHAT_ID=-1001234567890 \
DWITTER_URL=http://localhost:8080 DWITTER_PUBLIC_URL=https://dwitter.example.org \
python3 examples/bots/telegram_bot.py
```

Create the bot with @BotFather and add it to the chat (as an admin, for a
channel). The feed is public, so the bot needs no dwitter token.

### Example: Discord bot

`examples/bots/discord_bot.py` does the same for a Discord channel, posting
each item as an embed through a channel webhook (no bot account or gateway
connection needed).

```sh
DISCORD_WEBHOOK_URL=https://discord.com/api/webhooks/... \
DWITTER_URL=http://localhost:8080 DWITTER_PUBLIC_URL=https://dwitter.example.org \
python3 examples/bots/discord_bot.py
```

Create the webhook under the channel's Settings > Integrations > Webhooks.

### Admin (session or token)

| Endpoint | |
|---|---|
| `GET /api/stats`, `/api/jobs`, `/api/logs`, `/api/leaderboard` | Pipeline status; `/api/jobs` lists docs with their ids |
| `GET /api/paused`, `POST /api/pause`, `POST /api/resume` | Pause the pipeline |
| `GET /api/strategy`, `POST /api/strategy?name=` | Scheduling strategy: `spread`, `focused`, `random`, `synthesis` |
| `POST /api/bump?id=`, `/api/drop?id=`, `/api/reset-boost?id=` | Doc priority (`id` = doc id) |
| `POST /api/retry[?id=]` | Requeue dead-lettered tasks (of one doc, or all) |
| `POST /api/flag?id=` | Flag a dweet; the request body is an optional correction |
| `POST /api/post` | Publish the next queued dweet now |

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
