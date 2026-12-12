#!/usr/bin/env python3
"""Post new dwitter items to a Discord channel.

Follows dwitter's /api/stream (server-sent events) and posts every new dweet
and synthesis to a channel through a webhook, as an embed.  A webhook is all
a one-way feed needs: no bot account, no gateway connection, no intents.
Standard library only.

The cursor of the last item posted is saved to a state file; reconnecting
sends it as Last-Event-ID, so dwitter replays whatever was published while
the bot (or dwitter) was down.  On the very first run the bot starts from the
newest item instead of posting the whole backlog.

Environment:
  DISCORD_WEBHOOK_URL  channel webhook (Channel settings > Integrations > Webhooks)
                                                                    (required)
  DWITTER_URL          dwitter server            (default http://localhost:8080)
  DWITTER_PUBLIC_URL   base URL for item links   (default DWITTER_URL)
  DWITTER_API_TOKEN    a token from --api-tokens-file: the bot follows its workspace
  BOT_STATE_FILE       where the cursor is kept  (default ./discord_bot.cursor)

Run:
  DISCORD_WEBHOOK_URL=https://discord.com/api/webhooks/... python3 examples/bots/discord_bot.py
"""

import json
import os
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request

DWITTER_URL = os.environ.get("DWITTER_URL", "http://localhost:8080").rstrip("/")
PUBLIC_URL = os.environ.get("DWITTER_PUBLIC_URL", DWITTER_URL).rstrip("/")
# a workspace that isn't public answers only those allowed: bots send an API token
AUTH = ({"Authorization": "Bearer " + os.environ["DWITTER_API_TOKEN"]}
        if os.environ.get("DWITTER_API_TOKEN") else {})
STATE_FILE = os.environ.get("BOT_STATE_FILE", "discord_bot.cursor")

# Discord's limits for one embed
DESCRIPTION_LIMIT = 4096
TITLE_LIMIT = 256
FOOTER_LIMIT = 2048
COLORS = {"dweet": 0x1D9BF0, "synthesis": 0x9B59B6}
# Discord (Cloudflare) rejects urllib's default User-Agent
USER_AGENT = "dwitter-bot/1.0"


def log(msg):
    print(time.strftime("%Y-%m-%d %H:%M:%S"), msg, flush=True)


# --- cursor state -----------------------------------------------------------

def load_cursor():
    try:
        with open(STATE_FILE) as f:
            return f.read().strip() or None
    except FileNotFoundError:
        return None


def save_cursor(cursor):
    tmp = STATE_FILE + ".tmp"
    with open(tmp, "w") as f:
        f.write(cursor)
    os.replace(tmp, STATE_FILE)  # atomic: never a half-written cursor


def newest_cursor():
    """Cursor of the newest item, so a first run starts from now."""
    req = urllib.request.Request(DWITTER_URL + "/api/feed?limit=1", headers=AUTH)
    with urllib.request.urlopen(req, timeout=30) as r:
        items = json.load(r)
    return items[0]["cursor"] if items else None


# --- formatting -------------------------------------------------------------

def item_link(item):
    query = {"id": item["id"]}
    if item["type"] == "synthesis":
        query["type"] = "synthesis"
    return f"{PUBLIC_URL}/?{urllib.parse.urlencode(query)}"


def clip(text, limit):
    return text if len(text) <= limit else text[: limit - 1].rstrip() + "…"


def format_item(item):
    """One embed.  dwitter's light markdown (**bold**) is Discord markdown
    already, so the content goes in as is."""
    if item["type"] == "synthesis":
        title = "Synthesis · " + ", ".join(item.get("source_docs") or [])
    else:
        title = item.get("source_doc", "")
    title = re.sub(r"\.pdf\b", "", title) or item["type"]
    footer = " ".join("#" + re.sub(r"\W+", "_", t).strip("_")
                      for t in item.get("tags", []) if t)
    if item.get("diagram"):
        footer = (footer + "  ·  has a diagram").strip(" ·")
    embed = {
        "title": clip(title, TITLE_LIMIT),
        "url": item_link(item),
        "description": clip(item["content"], DESCRIPTION_LIMIT),
        "color": COLORS.get(item["type"], 0),
        "timestamp": time.strftime("%Y-%m-%dT%H:%M:%SZ",
                                   time.gmtime(item["created_at"])),
    }
    if footer:
        embed["footer"] = {"text": clip(footer, FOOTER_LIMIT)}
    # no pings, whatever the content says
    return {"embeds": [embed], "allowed_mentions": {"parse": []}}


# --- discord ----------------------------------------------------------------

class DiscordError(Exception):
    def __init__(self, code, body):
        super().__init__(f"Discord {code}: {body}")
        self.code = code


def post(webhook, payload):
    """Execute the webhook once, waiting out Discord's rate limits; returns
    the message Discord created."""
    data = json.dumps(payload).encode()
    req = urllib.request.Request(
        webhook + ("&" if "?" in webhook else "?") + "wait=true", data=data,
        headers={"Content-Type": "application/json", "User-Agent": USER_AGENT})
    while True:
        try:
            with urllib.request.urlopen(req, timeout=30) as r:
                return json.load(r)          # wait=true: the message created
        except urllib.error.HTTPError as e:
            raw = e.read()
            try:
                body = json.loads(raw or b"{}")
            except ValueError:
                body = {"message": raw[:200].decode("utf-8", "replace")}
            wait = body.get("retry_after")
            if e.code == 429 and wait is not None:
                log(f"rate limited, waiting {wait}s")
                time.sleep(float(wait) + 0.1)
                continue
            raise DiscordError(e.code, body) from None


# --- dwitter stream ---------------------------------------------------------

def events(cursor):
    """Yield (event id, data) from /api/stream, resuming after [cursor]."""
    headers = {"Accept": "text/event-stream", **AUTH}
    if cursor:
        headers["Last-Event-ID"] = cursor
    req = urllib.request.Request(DWITTER_URL + "/api/stream", headers=headers)
    with urllib.request.urlopen(req) as r:
        event_id, data = None, []
        for raw in r:
            line = raw.decode("utf-8").rstrip("\r\n")
            if line == "":                       # blank line ends an event
                if data:
                    yield event_id, "\n".join(data)
                event_id, data = None, []
            elif line.startswith("id:"):
                event_id = line[3:].strip()
            elif line.startswith("data:"):
                data.append(line[5:].lstrip())
        raise ConnectionError("stream closed by server")


def main():
    webhook = os.environ.get("DISCORD_WEBHOOK_URL")
    if not webhook:
        sys.exit("set DISCORD_WEBHOOK_URL")

    # which channel the webhook posts to, so a wrong webhook is obvious
    req = urllib.request.Request(webhook, headers={"User-Agent": USER_AGENT})
    try:
        with urllib.request.urlopen(req, timeout=30) as r:
            hook = json.load(r)
        log(f"webhook {hook.get('name')!r}: guild {hook.get('guild_id')}, "
            f"channel {hook.get('channel_id')}")
    except Exception as e:
        log(f"could not look up the webhook: {e}")

    cursor = load_cursor()
    log(f"cursor file {os.path.abspath(STATE_FILE)}")
    backoff = 1
    while True:
        try:
            if cursor is None:
                cursor = newest_cursor()
                if cursor:
                    save_cursor(cursor)
                log(f"first run: starting after {cursor}")
            log(f"connecting to {DWITTER_URL}/api/stream (after {cursor})")
            for event_id, data in events(cursor):
                item = json.loads(data)
                if item.get("type") not in ("dweet", "synthesis") or not event_id:
                    continue                     # status pings etc.
                try:
                    msg = post(webhook, format_item(item))
                    log(f"posted {item['type']} {item['id']} as message "
                        f"{msg.get('id')} in channel {msg.get('channel_id')}")
                except DiscordError as e:
                    if e.code != 400:
                        raise
                    # rejected as sent: skip it rather than block the stream
                    log(f"{e}; skipping {item['type']} {item['id']}")
                cursor = event_id
                save_cursor(cursor)
                backoff = 1
                time.sleep(1)                    # webhooks allow ~30 messages/min
        except KeyboardInterrupt:
            return
        except Exception as e:                   # network, dwitter restart, Discord error
            log(f"error: {e}; reconnecting in {backoff}s")
            time.sleep(backoff)
            backoff = min(backoff * 2, 60)


if __name__ == "__main__":
    main()
