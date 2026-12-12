# dwitter

A twitter for documents. Feed it PDFs and articles, and it turns them into a
feed of short posts about what's interesting in them.

[Website](https://ailrk.github.io/dwitter/)

dwitter watches folders, S3 buckets and RSS/Atom feeds. For each document it
extracts the text, has an LLM pick out points of interest, and writes a post
for each one. Posts land in a SQLite database and are served through a small
web UI. Any OpenAI-compatible server works, local or hosted.

## How it works

```
            text PDF / plain text
  Extract ─────────────────────────────────────┐
     │ scan                                    v         (find POIs)
     └─> count pages ─> OCR each page ─> text so far ─> Compile chunks ─┬─> Generate posts
                                                                        └─> Synthesize
```

1. **Extract** — get the text: `pdftotext` for PDFs with a text layer, a vision
   model page by page for scans, plain text as is.
2. **Compile** — the LLM reads the text in ~12,000-character chunks and pulls
   out points of interest: a fact, why it matters, a question it raises. A
   scan doesn't wait for its last page: each chunk is compiled as soon as
   the pages it covers are read.
3. **Generate** — each point becomes a post, sometimes with a diagram.
4. **Synthesize** — now and then, several points from one document are woven
   into a longer piece.

A document is passed over again until a pass finds nothing new. Posts are
published to the feed one at a time, alternating between documents.

Every step is a task stored in the database, so a restart picks up where it
left off. A failed task is retried after 30 s, 5 min and 30 min, then set
aside until you retry it from the admin panel. Waiting for an LLM server that
is down doesn't count as a failure.

### Cleanup

Downloads, rendered pages and OCR page texts are garbage collected, with the
task list as the roots: anything a task that can still run will read is
kept. Page texts are also kept for a removed document's cancelled tasks, so
a scan put back mid-OCR resumes where it stopped.

Deleted rows leave free space in the database file. When more than a quarter
of the file is free, each sweep gives up to 8 MB of it back to the disk.

## Quick start

You need [Nix](https://nixos.org) (or OCaml 5 with opam, plus poppler-utils
and mupdf for the PDF tools) and an OpenAI-compatible LLM server, e.g.
[Ollama](https://ollama.com):

```sh
OLLAMA_CONTEXT_LENGTH=8192 ollama serve &
ollama pull qwen3.5:4b-q4_K_M      # or any chat model
ollama pull glm-ocr                # for scanned PDFs

nix develop
dune exec bin/main.exe -- --llm-backend http://localhost:11434/v1,qwen3.5:4b-q4_K_M
```

Drop PDFs into `~/.local/share/dwitter/docs/`. The feed is at `http://localhost:8080`, the
admin panel at `/admin`; on the first visit it asks you to choose an admin
password (see [Access](#access)).

The web UI is built into the binary. Besides it, dwitter only needs
poppler-utils and mupdf on `PATH`, and checks for them at startup; the Nix
package brings its own.

To serve an existing database without an LLM, e.g. on a small server:

```sh
dune exec bin/main.exe -- --serve --db /path/to/dwitter.db
```

### Docker

```sh
docker run -d -p 8080:8080 -v dwitter:/data \
  --add-host host.docker.internal:host-gateway \
  -e DWITTER_LLM_BACKENDS=http://host.docker.internal:11434/v1,qwen3.5:4b-q4_K_M \
  ghcr.io/ailrk/dwitter
```

Everything lives in `/data`; drop documents into `/data/docs`, or point
`DWITTER_SOURCES` elsewhere. The image runs as uid 1000, so a bind-mounted
directory must be writable by it. To build the image yourself:
`docker load < $(nix build .#docker --print-out-paths)`.

## Configuration

Every option can be a flag or an environment variable; the flag wins.

| Flag | Env var | Default | |
|---|---|---|---|
| `--llm-backend` | `DWITTER_LLM_BACKENDS` | **required** | LLM server, repeatable — see [LLM backends](#llm-backends) |
| `--data-dir` | `DWITTER_DATA_DIR` | `~/.local/share/dwitter` | Where dwitter keeps its database, documents and caches (`$XDG_DATA_HOME/dwitter` when that is set) |
| `--source` | `DWITTER_SOURCES` | — | More places documents come from, repeatable — see [Sources](#sources) |
| `--db` | `DWITTER_DB` | `DATA_DIR/dwitter.db` | SQLite file |
| `--port` | `DWITTER_PORT` | `8080` | |
| `--ocr-model` | `DWITTER_OCR_MODEL` | `glm-ocr:latest` | Vision model for scanned PDFs |
| `--local-concurrency` | `DWITTER_LOCAL_CONCURRENCY` | `2` | Parallel non-LLM work (text extraction, page counting) |
| `--private` | `DWITTER_PRIVATE` | — | The feed only for those signed in — see [Access](#access) |
| `--owner-password` | `DWITTER_OWNER_PASSWORD` | — | See [Access](#access) |
| `--api-tokens-file` | `DWITTER_API_TOKENS_FILE` | — | See [Access](#access) |
| `--web-dir` | `DWITTER_WEB_DIR` | built in | Serve the web UI from a directory instead, to work on it without rebuilding (`just dev` uses `js/dist`) |
| `--serve` | `DWITTER_SERVE` | — | Serve only: no pipeline, no LLM |
| `--paused` | — | — | Start with the pipeline paused |
| `--debug <file>` | — | — | Run one file through every step and exit |
| `--version` | — | — | Print the version and exit |
| — | `DWITTER_LLM_API_KEY` | — | Sent as a bearer token to every LLM backend |

A bad value, an unknown option or a source configured twice stops dwitter at
startup.

### Sources

dwitter always watches its inbox, `DATA_DIR/docs`. You can drop files there or
upload them from the admin panel's Sources tab. `--source` adds more places to
watch:

Each source is `<kind>:<target>`. Repeat `--source`, or separate specs with `;`
in `DWITTER_SOURCES`:

| Kind | Spec | Polled every |
|---|---|---|
| Folder | `dir:PATH[?interval=SECONDS]` | 5 s |
| S3, R2, MinIO | `s3://BUCKET[/PREFIX][?endpoint=URL&region=REGION&interval=SECONDS]` | 60 s |
| RSS / Atom | `rss:URL[#interval=SECONDS]` | 15 min |

```sh
dune exec bin/main.exe -- --llm-backend ... \
  --source dir:/srv/papers \
  --source "s3://papers/inbox?endpoint=https://example.r2.cloudflarestorage.com&region=auto" \
  --source "rss:https://example.org/feed?format=rss#interval=1800"
```

S3 credentials come from `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY`; the
endpoint and region default to `AWS_ENDPOINT_URL` and `AWS_DEFAULT_REGION`.

A document is identified by its content, not its location: the same file in
two places is one document, and a renamed or moved file keeps its posts.
Deleting a file from a folder or bucket removes its document (its posts stay);
putting it back resumes where it left off. If a source can't be listed, nothing
from it is removed until it can.

For a feed, each item is a document named after its title. Its text is the
item's full content when the feed includes it, otherwise the linked article
(or PDF). Items that fall off the feed are kept, and an item is fetched again
only when the feed marks it as updated.

The admin panel's **Sources** tab lists what each source holds and how far
each document has got. Drop files onto a folder or bucket there to add them
(up to 1 GB each; buckets take PDFs), or paste a feed's link to follow it. An
upload never replaces a file of the same name. Feeds added this way are kept
in the database and watched again after a restart; removing one is like
removing it from the configuration: its documents are removed unless another
source holds them, and their posts stay.

dwitter never touches the files in your folders, except to add the ones you
upload. What it downloads goes to
the data directory and is deleted once nothing needs it (see
[Cleanup](#cleanup)).

### LLM backends

A backend is `base_url,model[,option...]`, where `base_url` is the root of an
OpenAI-compatible API:

| Server | `base_url` |
|---|---|
| Ollama | `http://host:11434/v1` |
| llama.cpp | `http://host:8080/v1` |
| vLLM | `http://host:8000/v1` |
| Hosted | the provider's base URL, with `DWITTER_LLM_API_KEY` set |

| Option | Default | |
|---|---|---|
| `concurrency=N` | `1` | Requests in flight on this backend |
| `reasoning_effort=VALUE` | not sent | Standard OpenAI field; `none` turns thinking off on reasoning models, which is much faster. Leave it out for other models. |

Repeat the flag to spread work over several servers (in `DWITTER_LLM_BACKENDS`,
separate them with `;`):

```sh
dune exec bin/main.exe -- \
  --llm-backend http://host-a:11434/v1,qwen3.5:4b-q4_K_M,concurrency=2,reasoning_effort=none \
  --llm-backend http://host-b:8000/v1,Qwen/Qwen3-8B,concurrency=4
```

A backend that stops answering is paused after three failed requests and
probed again after 10 s, backing off to 5 minutes; the others carry on.

dwitter sends only standard request fields, so model settings belong on the
server. The one that matters: **the context window must be at least 8192
tokens** to fit a chunk, and servers with a smaller default cut the input
silently. On Ollama set `OLLAMA_CONTEXT_LENGTH=8192` (or `PARAMETER num_ctx
8192` in a Modelfile); on llama.cpp `-c 8192`; on vLLM `--max-model-len 8192`.

## Workspaces

A workspace holds one body of work, such as a client, a case or a project.
It has its own sources, documents and feed; nothing produced in one
workspace appears in another. Everything starts in **Default**.

Create workspaces in the admin panel's **Workspaces** tab, and switch between
them with the menu next to the title. Each workspace has an inbox folder
that dwitter watches, `DATA_DIR/workspaces/<id>/inbox` (Default's is
`DATA_DIR/docs`). Add more sources, or upload files, in its Sources tab. The
same file in two workspaces is processed separately, but its text is
extracted only once.

Deleting a workspace stops its sources and takes its posts out of the feed
straight away. For 7 days it can be restored; after that, everything in it
is deleted for good, including its inbox. Default can't be deleted. A
workspace on **legal hold** can't be deleted, and if it was already deleted,
it isn't purged while the hold lasts.

## Access

Each account has a role across the instance:
- **Owner:** can do everything, in every workspace.
- **Account manager:** manages accounts on the Users tab, but only users. It
  can't change an owner or another account manager, so account managers
  can't remove each other. It sees no workspace and can't grant membership,
  so it can't let itself in.
- **User:** can do what its memberships allow.

A membership gives a user a role in one workspace:
- **Manager:** runs the workspace: its sources, its pipeline and its members.
- **Editor:** uploads and flags.
- **Reader:** reads.

A workspace's members are changed by the owner or by that workspace's
managers, from **members** on the Workspaces tab. Anyone who manages a
workspace can create another and becomes its manager. Deleting and restoring
a workspace are for the owner and its managers. A legal hold is for the
owner only. The admin panel is open to owners, account managers and
workspace managers.

Everyone has a profile page, `/profile`, where they change their own password.

The feed is public unless you start dwitter with `--private`. Then only
signed-in users can see it; everyone else is sent to the sign-in page.

The owner is created on your first visit to `/admin`. To prove you run the
server, that page asks for a setup code printed in dwitter's log at startup:

```
No owner yet: open http://localhost:8080/admin and enter setup code 4fc09c1893c9
```

After that, accounts are managed on the **Users** tab. You can add someone with
a temporary password, or create an invite link: a one-time link, valid for a
week, where the person chooses their own name and password. An invite makes
a user or an account manager; an owner is made by promoting an account. An
invite can also make the person a member of a workspace, if you could grant
that membership yourself. You can also
change roles, set a forgotten password, or delete an account. There is always
at least one owner left. Changing or resetting a password signs that account
out of its other sessions.

`--owner-password` adds a built-in owner named `owner` whose password is the
flag's value. It is stored nowhere, so it always works, even if the
database's accounts are lost.

Passwords are stored hashed (PBKDF2-SHA256). Signing in gives the browser a
session cookie (`HttpOnly`, `SameSite=Strict`, and `Secure` behind an HTTPS
proxy) that expires after 24 hours. Failed sign-ins are slowed to about one a
second.

Bots use a bearer token instead (`Authorization: Bearer <token>`). A bot
manages every workspace but no accounts. Put tokens in a file, one per line — `#` comments are
allowed, handy for noting which bot has which — and pass it with
`--api-tokens-file`. Tokens need at least 32 characters; `openssl rand -hex 32`
makes one. Outside localhost, put dwitter behind a TLS proxy, with response
buffering off for the event stream (Caddy `flush_interval -1`, nginx
`proxy_buffering off`).

In the admin panel you can pause the pipeline, retry failed documents, flag a
bad post with a correction (its document is compiled again with it), and choose
how work is scheduled:

- **Spread** — take turns across documents
- **Synthesis** — syntheses first, then spread
- **Random** — any document

Bump a document to work on it first, or drop it to work on it last, until its
current work is done.

## API

The web UI and bots use the same JSON API. Errors are JSON too:
`{"error": "..."}` with the matching HTTP status.

Every item looks the same wherever it appears:

```json
{"type": "dweet", "id": 2873, "cursor": "1796757698.19188_d2873",
 "content": "...", "tags": ["..."], "created_at": 1796757698.19,
 "source_doc": "book.pdf", "doc_id": 329, "source": "dir papers",
 "diagram": "...", "doc_position": 0.25}
```

The feed, items, stream and search are those of one workspace:
`workspace=<id>` chooses it, and without it they're Default's. So are the
pipeline status (`/api/jobs`) and the sources endpoints.

A synthesis has `source_docs`, `doc_ids` and `sources` (lists) instead of
`source_doc`, `doc_id` and `source`. A source is named the way readers see it:
its kind, then never a server path but a folder's last segment (`dir papers`),
a bucket's `bucket/prefix` (`s3 papers/inbox`), or a feed's URL without the
scheme (`rss example.org/feed`). The `cursor` marks the item's place in publishing order.

| Feed (public, or signed in with `--private`) | |
|---|---|
| `GET /api/feed` | Newest first; `limit` up to 100. `before=<cursor>` pages back, `after=<cursor>` returns what was published since, oldest first. Filters: `type=dweet\|synthesis`, `tags=a,b`, `docs=name,...`, `source=NAME` (repeatable) |
| `GET /api/item?type=&id=` | One item |
| `GET /api/random` | A random item |
| `GET /api/filter-search?q=` | Document names, tags and sources matching `q` |
| `GET /api/stream` | Server-sent events: each new item, with its cursor as the event id |

| Admin | |
|---|---|
| `GET /api/stats`, `/api/jobs`, `/api/logs`, `/api/leaderboard` | Pipeline status |
| `GET /api/paused`, `POST /api/pause`, `/api/resume` | Pause or resume |
| `GET /api/strategy`, `POST /api/strategy?name=` | Scheduling strategy |
| `POST /api/bump?id=`, `/api/drop?id=`, `/api/reset-boost?id=` | Document priority |
| `POST /api/retry[?id=]` | Retry failed tasks, of one document or all |
| `POST /api/flag?id=` | Flag a post; the body is an optional correction |
| `POST /api/post` | Publish the next post now |
| `GET /api/sources`, `/api/sources/files?source=` | Sources, and what one holds |
| `PUT /api/sources/upload?source=&file=` | Add a file to a folder or bucket; the body is the file |
| `POST /api/sources/feed` | Follow a feed; the body is its URL |
| `POST /api/sources/remove?source=` | Stop following a feed added here |
| `GET /api/users`; `POST /api/users/add`, `/role`, `/password`, `/delete` | Accounts; JSON bodies (`name`, `role`, `password`, `id`) |
| `POST /api/invites`, `/api/invites/delete` | Create (`role`, optionally `workspace` and `access`) or revoke (`id`) an invite link |
| `GET /api/workspaces`; `POST /api/workspaces/add`, `/delete`, `/restore`, `/hold` | Workspaces; JSON bodies (`name`, `id`, `on`) |
| `GET /api/workspaces/members?id=`; `POST /api/workspaces/members/set`, `/remove` | A workspace's members; JSON bodies (`id`, `user`, `access`) |

| Signed in | |
|---|---|
| `GET /api/me` | Your name and role |
| `POST /api/me/password` | Change your password: `{"current", "password", "confirm"}` |

To follow the feed without missing anything, keep the cursor of the last item
you handled and reconnect to `/api/stream` with it in the `Last-Event-ID`
header (browsers do this on their own). Everything published in between is
sent first, then new items as they come.

### Bots

Two examples in `examples/bots/`, standard-library Python, post every new item
to a chat. Both follow the stream and keep their place in a small state file,
so a restart neither skips nor repeats anything; the first run starts from the
newest item.

```sh
# Telegram: create the bot with @BotFather and add it to the chat
TELEGRAM_BOT_TOKEN=123:ABC TELEGRAM_CHAT_ID=-1001234567890 \
DWITTER_PUBLIC_URL=https://dwitter.example.org \
python3 examples/bots/telegram_bot.py

# Discord: create a webhook under the channel's Settings > Integrations
DISCORD_WEBHOOK_URL=https://discord.com/api/webhooks/... \
DWITTER_PUBLIC_URL=https://dwitter.example.org \
python3 examples/bots/discord_bot.py
```

`DWITTER_URL` (default `http://localhost:8080`) is where the bot reads from;
`DWITTER_PUBLIC_URL` is used for the links it posts. With `--private`, give the bot one of
your API tokens in `DWITTER_API_TOKEN`.
