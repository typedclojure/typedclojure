#!/usr/bin/env python3
"""Evaluate Clojure code in the project's running nREPL (the server started by
.typedclojure-lsp/start). Prints stdout, stderr, and the value or exception.

Usage: python3 typed/clojure.lsp/script/nrepl_eval.py '<clojure code>'

The port is read from the .nrepl-port file in the nearest ancestor directory
that contains one (the repo root). Speaks bencode directly, so it needs no
Clojure or Babashka install."""
import os
import socket
import sys


def find_port_file():
    d = os.path.abspath(os.getcwd())
    while True:
        p = os.path.join(d, ".nrepl-port")
        if os.path.exists(p):
            return p
        parent = os.path.dirname(d)
        if parent == d:
            sys.exit("no .nrepl-port found in any ancestor of the current directory")
        d = parent


def bencode(x):
    if isinstance(x, str):
        x = x.encode()
    if isinstance(x, bytes):
        return str(len(x)).encode() + b":" + x
    if isinstance(x, int):
        return b"i" + str(x).encode() + b"e"
    if isinstance(x, dict):
        return b"d" + b"".join(bencode(k) + bencode(v) for k, v in sorted(x.items())) + b"e"
    raise TypeError(type(x))


def decode(buf, i):
    c = buf[i:i + 1]
    if c == b"i":
        j = buf.index(b"e", i)
        return int(buf[i + 1:j]), j + 1
    if c in (b"l", b"d"):
        i += 1
        out = [] if c == b"l" else {}
        while buf[i:i + 1] != b"e":
            if c == b"l":
                v, i = decode(buf, i)
                out.append(v)
            else:
                k, i = decode(buf, i)
                v, i = decode(buf, i)
                out[k] = v
        return out, i + 1
    j = buf.index(b":", i)
    n = int(buf[i:j])
    return buf[j + 1:j + 1 + n].decode(errors="replace"), j + 1 + n


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    port = int(open(find_port_file()).read().strip())
    sock = socket.create_connection(("127.0.0.1", port), timeout=600)
    sock.sendall(bencode({"op": "eval", "id": "1", "code": sys.argv[1]}))
    buf = b""
    while True:
        chunk = sock.recv(65536)
        if not chunk:
            break
        buf += chunk
        i = 0
        while True:
            try:
                msg, nxt = decode(buf, i)
            except (ValueError, IndexError):
                break
            i = nxt
            for key in ("out", "err"):
                if key in msg:
                    sys.stdout.write(msg[key]) if key == "out" else sys.stderr.write(msg[key])
            for key in ("value", "ex", "root-ex"):
                if key in msg:
                    print(key.upper(), msg[key])
            if "status" in msg and "done" in msg["status"]:
                return
        buf = buf[i:]


if __name__ == "__main__":
    main()
