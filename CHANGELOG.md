# Changelog

## 0.1.0 — unreleased

First release.

- Watches folders, S3-compatible buckets and RSS/Atom feeds; a document is
  identified by its content, so renames and duplicates are free.
- Extracts text with `pdftotext`, or page by page with a vision model for
  scans; a scan's chunks are compiled as soon as its pages are read.
- Compiles points of interest with any OpenAI-compatible server, writes a
  post for each and, now and then, a longer synthesis.
- Work is a set of tasks in SQLite: restarts resume, failures retry with
  backoff, a backend that goes down is paused without failing tasks.
- Feed, item, stream (SSE) and admin JSON APIs; example Telegram and Discord
  bots.
- One binary with the web UI built in; everything it writes lives in one data
  directory.
- A Docker image, `ghcr.io/ailrk/dwitter`, for amd64 and arm64.
- The admin panel needs a password, set on first visit with a setup code from
  the log, or given with `--admin-password`; bots use API tokens.
