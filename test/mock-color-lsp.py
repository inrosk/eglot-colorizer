#!/usr/bin/env python3
"""Minimal stdio LSP server implementing textDocument/documentColor for tests."""

import json
import re
import sys

HEX_RE = re.compile(r"#([0-9a-fA-F]{6})\b")


def read_message():
    headers = {}
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        if line in (b"\r\n", b"\n"):
            break
        key, _, value = line.decode("ascii").partition(":")
        headers[key.strip().lower()] = value.strip()
    length = int(headers.get("content-length", "0"))
    if length <= 0:
        return None
    body = sys.stdin.buffer.read(length)
    return json.loads(body.decode("utf-8"))


def send_message(payload):
    raw = json.dumps(payload).encode("utf-8")
    header = f"Content-Length: {len(raw)}\r\n\r\n".encode("ascii")
    sys.stdout.buffer.write(header + raw)
    sys.stdout.buffer.flush()


def find_colors(text):
    colors = []
    for line_idx, line in enumerate(text.splitlines()):
        for match in HEX_RE.finditer(line):
            h = match.group(1)
            colors.append(
                {
                    "range": {
                        "start": {"line": line_idx, "character": match.start()},
                        "end": {"line": line_idx, "character": match.end()},
                    },
                    "color": {
                        "red": int(h[0:2], 16) / 255.0,
                        "green": int(h[2:4], 16) / 255.0,
                        "blue": int(h[4:6], 16) / 255.0,
                        "alpha": 1.0,
                    },
                }
            )
    return colors


def main():
    docs = {}
    while True:
        msg = read_message()
        if msg is None:
            break
        method = msg.get("method")
        msg_id = msg.get("id")
        params = msg.get("params") or {}

        if method == "initialize":
            send_message(
                {
                    "jsonrpc": "2.0",
                    "id": msg_id,
                    "result": {
                        "capabilities": {
                            "textDocumentSync": 1,
                            "colorProvider": True,
                        },
                        "serverInfo": {"name": "mock-color-lsp"},
                    },
                }
            )
        elif method == "textDocument/didOpen":
            td = params.get("textDocument") or {}
            docs[td.get("uri", "")] = td.get("text", "")
        elif method == "textDocument/didChange":
            uri = (params.get("textDocument") or {}).get("uri", "")
            changes = params.get("contentChanges") or []
            if changes:
                docs[uri] = changes[-1].get("text", "")
        elif method == "textDocument/documentColor":
            uri = (params.get("textDocument") or {}).get("uri", "")
            send_message(
                {
                    "jsonrpc": "2.0",
                    "id": msg_id,
                    "result": find_colors(docs.get(uri, "")),
                }
            )
        elif method == "shutdown":
            send_message({"jsonrpc": "2.0", "id": msg_id, "result": None})
        elif method == "exit":
            break


if __name__ == "__main__":
    main()
