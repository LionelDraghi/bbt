#!/usr/bin/env python3
# bbt, the black box tester (https://github.com/LionelDraghi/bbt)
# SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
# SPDX-FileCopyrightText: 2026, Lionel Draghi

"""Scripted engine peer for the bbt_dbg integration tests."""

import os
import socket
import struct
import sys


def u64(value):
    return struct.pack(">Q", value)


def field(value):
    if isinstance(value, str):
        value = value.encode("utf-8")
    return u64(len(value)) + value


def recv_exact(sock, count):
    chunks = []
    while count > 0:
        chunk = sock.recv(count)
        if not chunk:
            raise EOFError("engine peer closed the control channel")
        chunks.append(chunk)
        count -= len(chunk)
    return b"".join(chunks)


def recv_frame(sock):
    magic, version, kind, length = struct.unpack(">4sHHQ", recv_exact(sock, 16))
    if magic != b"BBTC" or version != 1 or length > 64 * 1024 * 1024:
        raise ValueError("invalid control frame")
    return kind, recv_exact(sock, length)


def send_frame(sock, kind, payload=b""):
    sock.sendall(struct.pack(">4sHHQ", b"BBTC", 1, kind, len(payload)) + payload)


def send_event(sock, kind, line=1, label=""):
    payload = (
        struct.pack(">H", kind)
        + field("scenario.md" if kind != 7 else "")
        + u64(line)
        + u64(1)
        + bytes([0])
        + field(label)
        + field("")
        + bytes([0])
    )
    send_frame(sock, 4, payload)


def log(message):
    path = os.environ.get("FAKE_ENGINE_LOG")
    if path:
        with open(path, "a", encoding="utf-8") as stream:
            stream.write(message + "\n")


def main():
    port = int(sys.argv[1].split("=", 1)[1])
    token = os.environ["BBT_CONTROL_TOKEN"]
    with socket.create_connection(("127.0.0.1", port), timeout=5) as sock:
        send_frame(sock, 1, field(token))
        kind, _ = recv_frame(sock)
        if kind != 2:
            raise ValueError("handshake acknowledgement expected")
        sock.settimeout(None)

        lines = ["# Café 😀", "", "- When I run `./sut --version`"]
        source = field("scenario.md") + u64(len(lines))
        source += b"".join(field(line) for line in lines)
        send_frame(sock, 3, source)

        scenario = field("scénario") + u64(3)
        document = field("scenario.md") + u64(1) + u64(1) + scenario + u64(0)
        send_frame(sock, 11, u64(1) + u64(1) + document)
        send_event(sock, 5, line=3, label="scénario")
        send_frame(sock, 5, field("ready"))
        log("ready")

        while True:
            kind, _ = recv_frame(sock)
            log(f"command {kind}")
            if kind == 7:
                send_event(sock, 7)
                send_frame(sock, 5, field("summary"))
                break
            if kind == 9:
                break

    return int(os.environ.get("FAKE_ENGINE_EXIT", "0"))


if __name__ == "__main__":
    sys.exit(main())
