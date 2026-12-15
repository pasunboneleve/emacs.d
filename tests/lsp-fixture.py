#!/usr/bin/env python3
"""Minimal deterministic LSP peer for bundled Eglot contract tests."""
import json
import sys


def send(message):
    payload = json.dumps(message).encode()
    sys.stdout.buffer.write(f"Content-Length: {len(payload)}\r\n\r\n".encode() + payload)
    sys.stdout.buffer.flush()


while True:
    headers = {}
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            sys.exit(0)
        if line == b"\r\n":
            break
        key, value = line.decode().split(":", 1)
        headers[key.lower()] = value.strip()
    message = json.loads(sys.stdin.buffer.read(int(headers["content-length"])))
    method = message.get("method")
    if method == "exit":
        break
    if method == "textDocument/didOpen":
        uri = message["params"]["textDocument"]["uri"]
        send({"jsonrpc": "2.0", "method": "textDocument/publishDiagnostics", "params": {
            "uri": uri, "diagnostics": [{"range": {
                "start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 1}},
                "severity": 2, "message": "fixture diagnostic"}]}})
    if "id" not in message:
        continue
    result = None
    if method == "initialize":
        result = {"capabilities": {"textDocumentSync": 1, "completionProvider": {},
                                    "definitionProvider": True, "hoverProvider": True}}
    elif method == "textDocument/completion":
        result = [{"label": "fixtureSymbol", "kind": 6}]
    elif method == "textDocument/definition":
        result = [{"uri": message["params"]["textDocument"]["uri"], "range": {
            "start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 1}}}]
    elif method == "textDocument/hover":
        result = {"contents": {"kind": "plaintext", "value": "fixture hover"}}
    send({"jsonrpc": "2.0", "id": message["id"], "result": result})
