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

Drop PDFs into `~/.local/share/dwitter/workspaces/1/inbox/` (or upload them in the admin panel). The feed is at `http://localhost:8080`, the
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

Everything lives in `/data`; drop documents into `/data/workspaces/1/inbox`, or point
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
| `--embed-model` | `DWITTER_EMBED_MODEL` | `bge-m3` | Embedding model, for points by meaning (on the first LLM backend) |
| `--local-concurrency` | `DWITTER_LOCAL_CONCURRENCY` | `2` | Parallel non-LLM work (text extraction, page counting) |
| `--owner-password` | `DWITTER_OWNER_PASSWORD` | — | See [Access](#access) |
| `--api-tokens-file` | `DWITTER_API_TOKENS_FILE` | — | See [Access](#access) |
| `--web-dir` | `DWITTER_WEB_DIR` | built in | Serve the web UI from a directory instead, to work on it without rebuilding (`just dev` uses `js/dist`) |
| `--serve` | `DWITTER_SERVE` | — | Serve only: no pipeline, no LLM |
| `--run` | `DWITTER_RUN` | — | Start with the pipeline running (for a host nobody resumes by hand). By default it starts paused and the owner resumes it from the admin panel; `--serve` runs no pipeline at all |
| `--debug <file>` | — | — | Run one file through every step and exit |
| `--version` | — | — | Print the version and exit |
| — | `DWITTER_LLM_API_KEY` | — | Sent as a bearer token to every LLM backend |

A bad value, an unknown option or a source configured twice stops dwitter at
startup.

### Sources

dwitter always watches each workspace's inbox, `DATA_DIR/workspaces/<id>/inbox` (Default's id is 1). You can drop files there or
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
`DATA_DIR/workspaces/1/inbox`). Add more sources, or upload files, in its Sources tab. The
same file in two workspaces is processed separately, but its text is
extracted only once.

Deleting a workspace stops its sources and takes its posts out of the feed
straight away. For 7 days it can be restored; after that, everything in it
is deleted for good, including its inbox. Default can't be deleted. A
workspace on **legal hold** can't be deleted, and if it was already deleted,
it isn't purged while the hold lasts.

### Modes

A workspace's **mode** decides how it reads its documents and how it
writes: which points to take, how to write a post, how to write a
synthesis. A new workspace starts in **setup**: it watches its sources and
extracts their text, but makes no points and no posts until a manager
starts it with a mode, on the admin panel's **Mode** tab. A workspace's
mode can't be changed once it starts, so every point and post in it is
made the same way.

The built-in modes:

- **Research:** papers, books and articles, turned into posts that teach
  the ideas.
- **Litigation:** case files and correspondence, read for what matters to a
  case: events, dates, admissions, conflicting accounts.
- **Due diligence:** a data room, read for what a buyer needs to know:
  obligations, liabilities, change-of-control terms, figures.
- **Contract review:** contracts clause by clause: obligations, rights,
  termination, liability, anything one-sided.
- **Accounting:** statements, ledgers and invoices: figures and changes,
  unusual items, policies, discrepancies.

A point is a claim with its tags, plus the **fields** its mode declares:
Research asks why each point matters and what question it raises;
Litigation adds when it happened and who was involved; Accounting the
figure, its period and whether it is unusual. A field is one of a few
kinds dwitter knows: text, number, date, amount, entities (people,
organisations, places), choice, yes/no, list. So any mode's dates,
people and sums can be checked, shown under its posts, and indexed for
grouping and sorting. A mode can also name phrases it won't have in a
claim (Research rejects "this document", "the author", ...).

Before starting, try modes in the **lab**, on the Mode tab: start a draft
from any mode, change its instructions, fields and rejected phrases, and
run a **trial** on a few of the workspace's documents (their first part,
or all of them). A trial shows the points it found, with their fields,
and the post written for each; nothing reaches the feed. Change the
draft, try again, and start the workspace with it when it suits you. The
lab is cleared when the workspace starts.

The Mode tab's **library** holds the built-in modes and those saved in
this instance: save a lab draft to it, **export** any mode as a
`.dwitter-mode.json` file, or **import** one (you read all of it before
it is added: its instructions decide what gets written). A saved mode is
replaced or deleted by whoever saved it, or the owner; a workspace
started with it keeps its own copy. Who may create workspaces may save
modes.

A started workspace's mode can't change, but **a new workspace from this
one** (Mode tab, or the workspace's "⋯" menu) gets the same sources, and
its inbox files as hard links, in setup: try modes in its lab and start
it with another. Text already extracted is shared by content, so nothing
is read twice; members aren't carried over.

A mode is plain JSON; `dwitter --export-mode research` prints a built-in one. It holds
instructions only. dwitter adds what it depends on after them, so a mode
can't break the pipeline: points come only from the document's text, the
model's reply has a fixed format, and diagrams and math follow fixed rules.

### Citations

Every point cites its document: the model is asked for the words it rests
on, and dwitter finds them in the document's text itself, so a citation is
never invented. A quote that isn't there is dropped (the point stays,
uncited); one that is gets the page it is on, from the page breaks kept
when the text was extracted or OCR'd. Under each post you see the quote
and its page; the workspace's members also get a link that opens the
document at that page (members only: a public feed's readers see the
quote, not the document). Opening a document is recorded in the audit
log. Texts extracted before pages were kept have quotes, but no pages.

## Access

Each account has a role across the instance:
- **Owner:** can do everything, in every workspace.
- **Account manager:** manages accounts on the Users tab, but only users. It
  can't change an owner or another account manager, so account managers
  can't remove each other. It sees no workspace and can't grant membership,
  so it can't let itself in.
- **User:** can do what its memberships allow.

A membership gives a user a role in one workspace:
- **Manager:** runs the workspace: its sources, its mode, its pipeline and its
  members.
- **Editor:** uploads and flags.
- **Reader:** reads.

A workspace's members are changed by the owner or by that workspace's
managers, from **members** on the Workspaces tab. Anyone who manages a
workspace can create another and becomes its manager. Deleting and restoring
a workspace are for the owner and its managers. A legal hold is for the
owner only.

Each workspace also has a **visibility**, which says who reads it besides its
members:
- **private:** members only. This is the default.
- **internal:** every signed-in user.
- **public:** anyone, signed in or not.

The owner and the workspace's managers set it on the Workspaces tab. Others
only ever read: visibility never lets anyone upload or change anything.

The feed page shows one workspace, given by `?workspace=<id>`. Without it,
you see Default if you may read it, or else the first workspace you may read.
If you may read several, a menu at the top switches between them.

The admin panel is open to owners, account managers, and workspace managers
and editors. It shows only what you may do in the workspace chosen at the top:
- **Feed:** anyone who reads the workspace.
- **Sources:** editors and managers. Editors list and upload files; managers
  also add and remove feeds.
- **Pipeline:** managers. They see its documents; bump, drop and retry them;
  pause the workspace; and choose its strategy and delivery. On the Feed tab
  they can also post the next item now ("more"), or start the feed over
  ("rewind").
- **Stats, logs, pausing everything and weights:** the owner. These
  act on the whole instance.
- **Users:** the owner and account managers.

Everyone has a profile page, `/profile`, where they change their own password.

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

Bots use a bearer token instead (`Authorization: Bearer <token>`). Each token
is for one workspace, with manager, editor or reader access there, and no
accounts. Requests that don't name a workspace are about the token's.

Put tokens in a file and pass it with `--api-tokens-file`. Write one per
line: `<token> [<workspace id> [<access>]]`. The workspace defaults to
Default (1) and the access to manager. `#` comments are allowed, handy for
noting which bot has which token:

```
# the Telegram bot: reads Smith (workspace 2)
3f9c...e1 2 reader
```

Tokens need at least 32 characters; `openssl rand -hex 32` makes one. A line
dwitter can't read stops it at startup. Outside localhost, put dwitter behind a TLS proxy, with response
buffering off for the event stream (Caddy `flush_interval -1`, nginx
`proxy_buffering off`).

In the admin panel you can retry failed documents and flag a bad post with a
correction (its document is compiled again with it). A workspace's managers can
pause its pipeline: its tasks wait while other workspaces carry on, and its
sources are still watched. The owner can pause everything.

All workspaces share one pipeline, and they take turns at it: a workspace with
a big upload waiting can't hold up the others. The turns are shared out by
**weight**, 1 by default. A workspace of weight 3 gets three tasks for every one
of a workspace of weight 1, when both have work waiting. A workspace that had
nothing to do doesn't save up turns: when work arrives, it starts level with
the others. Turns count tasks, whatever each one costs. The owner sets the
weights on the Workspaces tab.

Each workspace also chooses how its posts reach its feed:

- **Drip** — one post a minute, each from the document posted from least
  recently, so the feed mixes documents. This is the default.
- **All at once** — a document's posts all appear as soon as it is done.

Drip workspaces each keep their own pace: adding a workspace doesn't slow the
others' feeds.

Within a workspace's turn, its strategy chooses which document goes next. Each
workspace has its own, set by its managers on the Pipeline tab:

- **Spread** — take turns across documents
- **Synthesis** — syntheses first, then spread
- **Random** — any document

Bump a document to work on it first, or drop it to work on it last, until its
current work is done. A bump puts it first within its own workspace; it never
takes another workspace's turn.

### Audit log

Every change is recorded: who made it, when, in which workspace, what it was
about, and how it went. Each one is marked ok, refused or failed, with the
reason. Sign-ins are recorded too, failed ones under the name that was tried,
and so are setting up the instance, accepting an invite and exporting the log.
Passwords never appear in it. A bot shows as `bot` followed by the start of
its token's SHA-256, so bots can be told apart without the log holding their
tokens.

The log is append-only: the database itself refuses to change an entry, or to
delete one younger than a year. Older entries are dropped by the cleanup
sweep. An entry outlives its workspace and keeps the workspace's name.

The **Audit** tab shows the log of the workspace chosen at the top. A
workspace's managers read and export its log; the owner can read and export
everyone's, including entries about the instance itself.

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
`workspace=<id>` chooses it. Without it, they're Default's, or for a bot, its
token's workspace. The same goes for the pipeline status (`/api/jobs`) and the
sources endpoints. Each endpoint needs the access listed below in that
workspace. Without it, you get 401 if you're not signed in and 403 if you
are. An item you may not read answers 404, as if it didn't exist.

A synthesis has `source_docs`, `doc_ids` and `sources` (lists) instead of
`source_doc`, `doc_id` and `source`. A source is named the way readers see it:
its kind, then never a server path but a folder's last segment (`dir papers`),
a bucket's `bucket/prefix` (`s3 papers/inbox`), or a feed's URL without the
scheme (`rss example.org/feed`). The `cursor` marks the item's place in publishing order.

| Feed (who may read the workspace) | |
|---|---|
| `GET /api/feed` | Newest first; `limit` up to 100. `before=<cursor>` pages back, `after=<cursor>` returns what was published since, oldest first. Filters: `type=dweet\|synthesis`, `tags=a,b`, `docs=name,...`, `source=NAME` (repeatable) |
| `GET /api/item?type=&id=` | One item |
| `GET /api/random` | A random item |
| `GET /api/filter-search?q=` | Document names, tags and sources matching `q` |
| `GET /api/stream` | Server-sent events: each new item, with its cursor as the event id |

| Editors and managers of the workspace | |
|---|---|
| `POST /api/flag?id=` | Flag a post; the body is an optional correction |
| `GET /api/sources`, `/api/sources/files?source=` | Sources, and what one holds |
| `PUT /api/sources/upload?source=&file=` | Add a file to a folder or bucket; the body is the file |

| Managers of the workspace | |
|---|---|
| `GET /api/jobs` | Its documents and their work |
| `POST /api/bump?id=`, `/api/drop?id=`, `/api/reset-boost?id=` | Document priority |
| `POST /api/retry?id=` | Retry a document's failed tasks |
| `POST /api/sources/feed` | Follow a feed; the body is its URL |
| `POST /api/sources/remove?source=` | Stop following a feed added here |
| `POST /api/post` | Publish its next post now |
| `POST /api/reset-feed` | Queue its posts again: its feed starts over |

| The owner (the whole instance) | |
|---|---|
| `GET /api/stats`, `/api/logs`, `/api/leaderboard` | Pipeline status |
| `POST /api/pause`, `/api/resume` (`GET /api/paused`: anyone in the admin panel) | Pause or resume every workspace |
| `POST /api/retry` | Retry every failed task |

| Accounts and workspaces (the admin panel; Policy checks each change) | |
|---|---|
| `GET /api/users`; `POST /api/users/add`, `/role`, `/password`, `/delete` | Accounts; JSON bodies (`name`, `role`, `password`, `id`) |
| `POST /api/invites`, `/api/invites/delete` | Create (`role`, optionally `workspace` and `access`) or revoke (`id`) an invite link |
| `GET /api/workspaces`; `POST /api/workspaces/add`, `/delete`, `/restore`, `/hold`, `/visibility`, `/weight`, `/pause`, `/strategy`, `/delivery` | The workspaces you may see; JSON bodies (`name`, `id`, `on`, `visibility`, `weight`, `strategy`, `delivery`). Pausing a workspace, its strategy and its delivery are for its managers; its weight is the owner's |
| `GET /api/workspaces/members?id=`; `POST /api/workspaces/members/set`, `/remove` | A workspace's members; JSON bodies (`id`, `user`, `access`) |
| `GET /api/audit?workspace=<id>\|all` | The audit log, newest first: 50 at a time (up to 200 with `limit`), `before=<entry id>` for older ones; `format=csv` exports all of it |

| Signed in | |
|---|---|
| `GET /api/me` | Your name, role, and the workspaces you may read with your access to each |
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
`DWITTER_PUBLIC_URL` is used for the links it posts. Unless the workspace is
public, give the bot an API token for it in `DWITTER_API_TOKEN`: the bot then
follows that workspace.
