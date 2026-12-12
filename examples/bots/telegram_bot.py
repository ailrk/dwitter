#!/usr/bin/env python3
"""Post new dwitter items to a Telegram chat.

Follows dwitter's /api/stream (server-sent events) and sends every new dweet
and synthesis to one chat.  Standard library only.

The cursor of the last item sent is saved to a state file; reconnecting sends
it as Last-Event-ID, so dwitter replays whatever was published while the bot
(or dwitter) was down.  On the very first run the bot starts from the newest
item instead of posting the whole backlog.

Environment:
  TELEGRAM_BOT_TOKEN   bot token from @BotFather                    (required)
  TELEGRAM_CHAT_ID     chat to post to, e.g. -1001234567890         (required)
  DWITTER_URL          dwitter server            (default http://localhost:8080)
  DWITTER_PUBLIC_URL   base URL for item links   (default DWITTER_URL)
  DWITTER_API_TOKEN    a token from --api-tokens-file: the bot follows its workspace
  BOT_STATE_FILE       where the cursor is kept  (default ./telegram_bot.cursor)

Run:
  TELEGRAM_BOT_TOKEN=... TELEGRAM_CHAT_ID=... python3 bots/telegram_bot.py
"""

import html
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
STATE_FILE = os.environ.get("BOT_STATE_FILE", "telegram_bot.cursor")
# overridable for testing against a fake Telegram API
TELEGRAM_API = os.environ.get("TELEGRAM_API", "https://api.telegram.org").rstrip("/")

TELEGRAM_LIMIT = 4096  # max characters in one message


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

def to_html(text):
    """dwitter content is light markdown: keep **bold**, escape the rest."""
    parts = re.split(r"\*\*(.+?)\*\*", text)
    return "".join(f"<b>{html.escape(p)}</b>" if i % 2 else html.escape(p)
                   for i, p in enumerate(parts))


def item_link(item):
    query = {"id": item["id"]}
    if item["type"] == "synthesis":
        query["type"] = "synthesis"
    return f"{PUBLIC_URL}/?{urllib.parse.urlencode(query)}"


def format_item(item):
    if item["type"] == "synthesis":
        source = "Synthesis · " + ", ".join(item.get("source_docs") or [])
    else:
        source = item.get("source_doc", "")
    source = re.sub(r"\.pdf$", "", source)
    tags = " ".join("#" + re.sub(r"\W+", "_", t).strip("_") for t in item.get("tags", []) if t)
    footer = "\n\n" + "\n".join(filter(None, [
        f"<i>{html.escape(source)}</i>",
        html.escape(tags),
        f'<a href="{html.escape(item_link(item))}">open</a>'
        + (" (has a diagram)" if item.get("diagram") else ""),
    ]))
    body = item["content"]
    # trim the content (not the footer) to fit; HTML escaping can only grow it
    room = TELEGRAM_LIMIT - len(footer) - 50
    while len(to_html(body)) > room:
        body = body[: max(0, len(body) - max(200, len(body) // 10))].rstrip() + "…"
    return to_html(body) + footer


def format_plain(item):
    """Fallback when Telegram rejects the HTML version."""
    return (item["content"][: TELEGRAM_LIMIT - 300] + "\n\n" + item_link(item))


# --- telegram ---------------------------------------------------------------

class TelegramError(Exception):
    def __init__(self, code, description):
        super().__init__(f"Telegram {code}: {description}")
        self.code = code


def send(token, chat_id, text, parse_mode="HTML"):
    """Send one message, waiting out Telegram's rate limits."""
    fields = {"chat_id": chat_id, "text": text, "disable_web_page_preview": "true"}
    if parse_mode:
        fields["parse_mode"] = parse_mode
    data = urllib.parse.urlencode(fields).encode()
    url = f"{TELEGRAM_API}/bot{token}/sendMessage"
    while True:
        try:
            with urllib.request.urlopen(url, data=data, timeout=30) as r:
                json.load(r)
                return
        except urllib.error.HTTPError as e:
            body = json.loads(e.read() or b"{}")
            wait = body.get("parameters", {}).get("retry_after")
            if e.code == 429 and wait:
                log(f"rate limited, waiting {wait}s")
                time.sleep(wait)
                continue
            raise TelegramError(e.code, body.get("description", body)) from None


# --- dwitter stream ---------------------------------------------------------

def events(cursor):
    """Yield (event id, data) from /api/stream, resuming after [cursor]."""
    headers = {"Accept": "text/event-stream", **AUTH}
    if cursor:
        headers["Last-Event-ID"] = cursor
    req = urllib.request.Request(DWITTER_URL + "/api/stream", headers=headers)
    # no read timeout: the stream is quiet between items (dwitter pings every
    # few seconds, so a dead connection still surfaces as an error)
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
    token = os.environ.get("TELEGRAM_BOT_TOKEN")
    chat_id = os.environ.get("TELEGRAM_CHAT_ID")
    if not token or not chat_id:
        sys.exit("set TELEGRAM_BOT_TOKEN and TELEGRAM_CHAT_ID")

    cursor = load_cursor()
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
                    send(token, chat_id, format_item(item))
                except TelegramError as e:
                    if e.code != 400:
                        raise
                    # rejected as sent (e.g. its HTML): plain text, so one bad
                    # item can't block the stream forever
                    log(f"{e}; sending {item['type']} {item['id']} as plain text")
                    send(token, chat_id, format_plain(item), parse_mode=None)
                cursor = event_id
                save_cursor(cursor)
                log(f"sent {item['type']} {item['id']}")
                backoff = 1
                time.sleep(1)                    # stay under ~1 message/s per chat
        except KeyboardInterrupt:
            return
        except Exception as e:                   # network, dwitter restart, Telegram error
            log(f"error: {e}; reconnecting in {backoff}s")
            time.sleep(backoff)
            backoff = min(backoff * 2, 60)


if __name__ == "__main__":
    main()
