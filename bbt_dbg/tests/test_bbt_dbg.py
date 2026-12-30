#  ----------------------------------------------------------------------------
#  bbt, the black box tester (https://github.com/LionelDraghi/bbt)
#  SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
#  SPDX-FileCopyrightText: 2026, Lionel Draghi
#  ----------------------------------------------------------------------------
#
#  Integration tests for the bbt_dbg GNAT.Sockets SSE+POST frontend.
#
#  Each test launches the real bbt_dbg binary with a fake engine script
#  (written in a temporary directory) that speaks control protocol
#  version 1 over the --control socket.  The suite uses only the Python
#  standard library and runs tests sequentially because bbt_dbg scans
#  the fixed port range 8080..8099.
#
#  Run with:  make -C bbt_dbg check
#  or:        python3 -m unittest discover -s bbt_dbg/tests -v

import json
import os
import queue
import re
import shutil
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
import unittest

BBT_DBG_DIR = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BINARY = os.path.join(BBT_DBG_DIR, "bbt_dbg")
ASSET_ROOT = BBT_DBG_DIR

URL_PATTERN = re.compile(
    rb"Debug session on http://127\.0\.0\.1:(\d+)/([0-9a-fA-F]{64})/")

#  ----------------------------------------------------------------------------
#  Fake engine
#  ----------------------------------------------------------------------------
#
#  The fake engine is written to a temporary directory by the test suite
#  and launched by bbt_dbg as:  bbt_dbg --engine=<path> --gui <extra args>
#  bbt_dbg removes --gui, appends --control=<port> and passes
#  BBT_CONTROL_TOKEN in the child environment.  Extra args (such as
#  --plan=<path> and --log=<path>) are forwarded to the engine unchanged.
#
#  Protocol version 1 wire format:
#    16-byte big-endian header: magic "BBTC", u16 version, u16 kind,
#    u64 payload length, then the payload.
#    Fields: u64 big-endian length + raw bytes.  Booleans: one byte.
#    Integers: big-endian.
#
#  Message kinds: 1 Handshake, 2 Handshake_Ack, 3 Source, 4 Event,
#  5 Output, 6 Continue, 7 Finish, 8 Pause_On_Error, 9 Close, 10 Error,
#  11 Model.

FAKE_ENGINE_SOURCE = '''\
#!/usr/bin/env python3
"""Fake bbt engine speaking control protocol version 1 (test double)."""
import json
import os
import socket
import struct
import sys

EVENT_KINDS = {
    "execution_started": 1,
    "before_file": 2,
    "before_feature": 3,
    "before_scenario": 4,
    "before_step": 5,
    "after_step": 6,
    "execution_finished": 7,
}


def u16(value):
    return struct.pack(">H", value)


def u64(value):
    return struct.pack(">Q", value)


def boolean(value):
    return b"\\x01" if value else b"\\x00"


def field(data):
    return u64(len(data)) + data


def encode_scenarios(scenarios):
    payload = u64(len(scenarios))
    for scenario in scenarios:
        payload += field(scenario["name"].encode("utf-8"))
        payload += u64(scenario.get("line", 0))
    return payload


def encode_message(spec):
    kind = spec["kind"]
    if kind == "source":
        lines = spec.get("lines", [])
        payload = field(spec["file"].encode("utf-8")) + u64(len(lines))
        for line in lines:
            payload += field(line.encode("utf-8"))
        return 3, payload
    if kind == "model":
        documents = spec.get("documents", [])
        payload = u64(spec.get("total_steps", 0)) + u64(len(documents))
        for document in documents:
            payload += field(document["name"].encode("utf-8"))
            payload += u64(document.get("line", 0))
            payload += encode_scenarios(document.get("scenarios", []))
            features = document.get("features", [])
            payload += u64(len(features))
            for feature in features:
                payload += field(feature["name"].encode("utf-8"))
                payload += u64(feature.get("line", 0))
                payload += encode_scenarios(feature.get("scenarios", []))
        return 11, payload
    if kind == "event":
        payload = u16(EVENT_KINDS[spec["event"]])
        payload += field(spec.get("file", "").encode("utf-8"))
        payload += u64(spec.get("line", 0))
        payload += u64(spec.get("column", 0))
        payload += boolean(spec.get("failed", False))
        payload += field(spec.get("label", "").encode("utf-8"))
        payload += field(spec.get("feature", "").encode("utf-8"))
        payload += boolean(spec.get("background", False))
        return 4, payload
    if kind == "output":
        return 5, field(spec.get("text", "").encode("utf-8"))
    raise ValueError("unknown message kind: " + kind)


def send_frame(sock, kind, payload):
    sock.sendall(b"BBTC" + u16(1) + u16(kind) + u64(len(payload)) + payload)


def recv_exact(sock, count):
    data = b""
    while len(data) < count:
        chunk = sock.recv(count - len(data))
        if not chunk:
            raise EOFError
        data += chunk
    return data


def recv_frame(sock):
    header = recv_exact(sock, 16)
    if header[:4] != b"BBTC":
        raise ValueError("bad frame magic")
    version, kind = struct.unpack(">HH", header[4:8])
    (length,) = struct.unpack(">Q", header[8:16])
    if version != 1:
        raise ValueError("unsupported protocol version")
    payload = recv_exact(sock, length) if length else b""
    return kind, payload


def main():
    args = {}
    for arg in sys.argv[1:]:
        if arg.startswith("--") and "=" in arg:
            key, _, value = arg[2:].partition("=")
            args[key] = value
    plan = {}
    if "plan" in args:
        with open(args["plan"], "r", encoding="utf-8") as handle:
            plan = json.load(handle)
    log_path = args.get("log")

    def log(kind):
        if log_path:
            with open(log_path, "a", encoding="utf-8") as handle:
                handle.write("%d\\n" % kind)

    token = os.environ.get("BBT_CONTROL_TOKEN", "")
    sock = socket.create_connection(
        ("127.0.0.1", int(args["control"])), timeout=10.0)
    sock.settimeout(None)
    try:
        send_frame(sock, 1, field(token.encode("utf-8")))
        kind, _ = recv_frame(sock)
        if kind != 2:
            sys.exit(1)
        for spec in plan.get("send", []):
            msg_kind, payload = encode_message(spec)
            send_frame(sock, msg_kind, payload)
        default_exit = plan.get("exit_code", 0)
        handlers = {
            7: plan.get("on_finish") or {
                "send": [
                    {"kind": "event", "event": "execution_finished"},
                    {"kind": "output",
                     "text": "fake engine: execution finished"},
                ],
                "exit_code": default_exit,
            },
            9: plan.get("on_close") or {"send": [], "exit_code": default_exit},
        }
        while True:
            try:
                kind, _ = recv_frame(sock)
            except (EOFError, OSError):
                break
            log(kind)
            handler = handlers.get(kind)
            if handler is None:
                continue
            for spec in handler.get("send", []):
                msg_kind, payload = encode_message(spec)
                send_frame(sock, msg_kind, payload)
            if kind in (7, 9) or "exit_code" in handler:
                code = handler.get("exit_code", 0)
                sock.close()
                sys.exit(code)
    finally:
        try:
            sock.close()
        except OSError:
            pass


if __name__ == "__main__":
    main()
'''


#  ----------------------------------------------------------------------------
#  HTTP / SSE client helpers (raw sockets, bounded timeouts)
#  ----------------------------------------------------------------------------

def http_request(port, method, path, headers=None, timeout=10.0):
    """Send one HTTP request and read the full response (server closes).

    Returns (status_code, headers_dict, body_bytes).  Header values are
    stripped of surrounding whitespace.
    """
    sock = socket.create_connection(("127.0.0.1", port), timeout=timeout)
    try:
        all_headers = {"Host": "127.0.0.1:%d" % port}
        if headers:
            all_headers.update(headers)
        request = "%s %s HTTP/1.1\r\n" % (method, path)
        for name, value in all_headers.items():
            request += "%s: %s\r\n" % (name, value)
        request += "\r\n"
        sock.sendall(request.encode("latin-1"))
        chunks = []
        while True:
            data = sock.recv(65536)
            if not data:
                break
            chunks.append(data)
    finally:
        sock.close()
    raw = b"".join(chunks)
    head, _, body = raw.partition(b"\r\n\r\n")
    lines = head.split(b"\r\n")
    status = int(lines[0].split(b" ")[1])
    response_headers = {}
    for line in lines[1:]:
        name, _, value = line.partition(b":")
        response_headers[name.strip().lower().decode("latin-1")] = \
            value.strip().decode("latin-1")
    return status, response_headers, body


class SSEClient:
    """Minimal Server-Sent Events reader with bounded read timeouts."""

    def __init__(self, port, token, timeout=10.0):
        self.sock = socket.create_connection(
            ("127.0.0.1", port), timeout=timeout)
        request = (
            "GET /" + token + "/events HTTP/1.1\r\n"
            "Host: 127.0.0.1:" + str(port) + "\r\n"
            "Accept: text/event-stream\r\n"
            "\r\n")
        self.sock.sendall(request.encode("ascii"))
        self.buffer = b""
        deadline = time.monotonic() + timeout
        while b"\r\n\r\n" not in self.buffer:
            self._fill(deadline)
        head, _, rest = self.buffer.partition(b"\r\n\r\n")
        self.buffer = rest
        lines = head.split(b"\r\n")
        self.status = int(lines[0].split(b" ")[1])
        self.headers = {}
        for line in lines[1:]:
            name, _, value = line.partition(b":")
            self.headers[name.strip().lower().decode("ascii")] = \
                value.strip().decode("ascii")

    def _fill(self, deadline):
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise TimeoutError("timed out reading from SSE stream")
        self.sock.settimeout(remaining)
        chunk = self.sock.recv(65536)
        if not chunk:
            raise EOFError("SSE stream closed by server")
        self.buffer += chunk

    def _read_line(self, deadline):
        while b"\n" not in self.buffer:
            self._fill(deadline)
        line, _, self.buffer = self.buffer.partition(b"\n")
        return line.rstrip(b"\r")

    def read_event(self, timeout=10.0):
        """Read one SSE data event.

        Returns (id, event_name, data_bytes).  Comment/keepalive lines
        (starting with ':') and empty dispatches are skipped.
        Raises TimeoutError or EOFError on bounded waits.
        """
        deadline = time.monotonic() + timeout
        event_id = None
        event_name = None
        data_parts = []
        while True:
            line = self._read_line(deadline)
            if line == b"":
                if data_parts:
                    return (event_id, event_name, b"".join(data_parts))
                event_id = None
                event_name = None
                data_parts = []
                continue
            if line.startswith(b":"):
                continue
            name, _, value = line.partition(b":")
            if value.startswith(b" "):
                value = value[1:]
            if name == b"id":
                event_id = value.decode("ascii")
            elif name == b"event":
                event_name = value.decode("ascii")
            elif name == b"data":
                data_parts.append(value)

    def read_json(self, timeout=10.0):
        """Read one SSE event and decode its data as JSON.

        Returns (id, event_name, parsed_json, raw_data_bytes).
        """
        event_id, event_name, data = self.read_event(timeout=timeout)
        return (event_id, event_name, json.loads(data.decode("ascii")), data)

    def read_until(self, predicate, timeout=15.0):
        """Read events until predicate(event) is true; return all seen."""
        deadline = time.monotonic() + timeout
        seen = []
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise AssertionError(
                    "timed out waiting for SSE event; saw: %r" % (seen,))
            try:
                event = self.read_event(timeout=remaining)
            except (TimeoutError, EOFError) as error:
                raise AssertionError(
                    "SSE stream ended while waiting; saw: %r (%s)"
                    % (seen, error))
            seen.append(event)
            if predicate(event):
                return seen

    def expect_eof(self, timeout=10.0):
        """Wait until the server closes the stream."""
        deadline = time.monotonic() + timeout
        try:
            while True:
                self._read_line(deadline)
        except EOFError:
            return
        except TimeoutError:
            raise AssertionError("expected the SSE stream to be closed")

    def abort(self):
        """Close the connection abruptly (simulates a closed browser tab)."""
        try:
            self.sock.shutdown(socket.SHUT_RDWR)
        except OSError:
            pass
        self.close()

    def close(self):
        try:
            self.sock.close()
        except OSError:
            pass


#  ----------------------------------------------------------------------------
#  bbt_dbg server process wrapper
#  ----------------------------------------------------------------------------

class ServerProcess:
    """Launches bbt_dbg with a fake engine and parses its session URL."""

    def __init__(self, engine_path, engine_args, env):
        self.proc = subprocess.Popen(
            [BINARY, "--engine=" + engine_path, "--gui"] + engine_args,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            stdin=subprocess.DEVNULL,
            env=env,
            start_new_session=True)
        self.lines = queue.Queue()
        self.collected = b""
        self.port = None
        self.token = None
        self.reader = threading.Thread(target=self._read_stderr, daemon=True)
        self.reader.start()

    def _read_stderr(self):
        while True:
            line = self.proc.stderr.readline()
            if not line:
                self.lines.put(None)
                return
            self.lines.put(line)

    def wait_for_url(self, timeout=20.0):
        deadline = time.monotonic() + timeout
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise TimeoutError(
                    "bbt_dbg did not print its session URL; stderr: %r"
                    % self.collected)
            try:
                line = self.lines.get(timeout=remaining)
            except queue.Empty:
                raise TimeoutError(
                    "bbt_dbg did not print its session URL; stderr: %r"
                    % self.collected)
            if line is None:
                raise RuntimeError(
                    "bbt_dbg exited early (code %r); stderr: %r"
                    % (self.proc.poll(), self.collected))
            self.collected += line
            match = URL_PATTERN.search(line)
            if match:
                self.port = int(match.group(1))
                self.token = match.group(2).decode("ascii")
                return

    def wait_exit(self, timeout=20.0):
        return self.proc.wait(timeout=timeout)

    def stop(self):
        """Terminate the whole process group (bbt_dbg + fake engine)."""
        if self.proc.poll() is None:
            try:
                os.killpg(self.proc.pid, signal.SIGTERM)
            except (ProcessLookupError, PermissionError):
                pass
            try:
                self.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                try:
                    os.killpg(self.proc.pid, signal.SIGKILL)
                except (ProcessLookupError, PermissionError):
                    pass
                try:
                    self.proc.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    pass
        else:
            # Leader exited; make sure no engine child survives.
            try:
                os.killpg(self.proc.pid, signal.SIGTERM)
            except (ProcessLookupError, PermissionError):
                pass
        try:
            self.proc.stderr.close()
        except OSError:
            pass


#  ----------------------------------------------------------------------------
#  Base test case
#  ----------------------------------------------------------------------------

@unittest.skipUnless(os.path.isfile(BINARY) and os.access(BINARY, os.X_OK),
                     "bbt_dbg binary not built (run make -C bbt_dbg build)")
class BbtDbgTestCase(unittest.TestCase):

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="bbt_dbg_test_")
        self.addCleanup(self.tmp.cleanup)

        # Fake xdg-open first in PATH so no real browser is opened.
        self.bin_dir = os.path.join(self.tmp.name, "bin")
        os.mkdir(self.bin_dir)
        fake_opener = os.path.join(self.bin_dir, "xdg-open")
        with open(fake_opener, "w", encoding="utf-8") as handle:
            handle.write("#!/bin/sh\nexit 0\n")
        os.chmod(fake_opener, 0o755)

        # Fake engine script in the temporary directory.
        self.engine_path = os.path.join(self.tmp.name, "fake_engine.py")
        with open(self.engine_path, "w", encoding="utf-8") as handle:
            handle.write(FAKE_ENGINE_SOURCE)
        os.chmod(self.engine_path, 0o755)

        self.plan_path = os.path.join(self.tmp.name, "plan.json")
        self.log_path = os.path.join(self.tmp.name, "commands.log")
        self.server = None
        self.sse_clients = []

    def tearDown(self):
        for client in self.sse_clients:
            client.close()
        if self.server is not None:
            self.server.stop()

    # -- helpers ----------------------------------------------------------

    def start_server(self, plan):
        with open(self.plan_path, "w", encoding="utf-8") as handle:
            json.dump(plan, handle)
        env = dict(os.environ)
        env["PATH"] = self.bin_dir + os.pathsep + env.get("PATH", "")
        self.server = ServerProcess(
            self.engine_path,
            ["--plan=" + self.plan_path, "--log=" + self.log_path],
            env)
        self.server.wait_for_url()
        return self.server

    def open_sse(self, timeout=10.0):
        client = SSEClient(self.server.port, self.server.token,
                           timeout=timeout)
        self.sse_clients.append(client)
        return client

    def url_path(self, route=""):
        return "/" + self.server.token + "/" + route

    def origin(self):
        return "http://127.0.0.1:%d" % self.server.port

    def get(self, route="", headers=None):
        return http_request(self.server.port, "GET",
                            self.url_path(route), headers=headers)

    def post(self, route, headers=None):
        return http_request(self.server.port, "POST",
                            self.url_path(route), headers=headers)

    def read_command_log(self):
        if not os.path.exists(self.log_path):
            return []
        with open(self.log_path, "r", encoding="utf-8") as handle:
            return [int(line) for line in handle.read().split()]

    def wait_for_command_log(self, expected, timeout=15.0):
        """Poll the engine command log until it matches (bounded wait)."""
        deadline = time.monotonic() + timeout
        while True:
            kinds = self.read_command_log()
            if kinds == expected:
                return kinds
            if time.monotonic() >= deadline:
                self.fail("engine command log is %r, expected %r; "
                          "bbt_dbg stderr: %r"
                          % (kinds, expected, self.server.collected))
            time.sleep(0.05)


#  ----------------------------------------------------------------------------
#  1. Static assets
#  ----------------------------------------------------------------------------

class TestAssets(BbtDbgTestCase):

    def start(self):
        self.start_server({"send": []})

    def test_index_and_app_js(self):
        self.start()
        status, headers, body = self.get("")
        self.assertEqual(status, 200)
        self.assertEqual(headers.get("content-type"),
                         "text/html; charset=utf-8")
        with open(os.path.join(ASSET_ROOT, "html", "boot.html"), "rb") as h:
            self.assertEqual(body, h.read())

        status, headers, body = self.get("index.html")
        self.assertEqual(status, 200)

        status, headers, body = self.get("js/app.js")
        self.assertEqual(status, 200)
        self.assertEqual(headers.get("content-type"),
                         "application/javascript; charset=utf-8")
        with open(os.path.join(ASSET_ROOT, "js", "app.js"), "rb") as h:
            self.assertEqual(body, h.read())
        self.assertEqual(int(headers["content-length"]), len(body))

    def test_mermaid_bundle_content_length(self):
        """Regression test: the large mermaid bundle must be served whole.

        The bundle is ~2.6 MB; a previous implementation overflowed the
        stack while reading it.  Content-Length must match the real file
        size and the body must arrive complete.
        """
        self.start()
        path = os.path.join(ASSET_ROOT, "js", "mermaid.min.js")
        expected_size = os.path.getsize(path)
        self.assertGreater(expected_size, 1024 * 1024,
                           "mermaid bundle should be large for this test")
        status, headers, body = self.get("js/mermaid.min.js")
        self.assertEqual(status, 200)
        self.assertEqual(int(headers["content-length"]), expected_size)
        self.assertEqual(len(body), expected_size)
        with open(path, "rb") as handle:
            self.assertEqual(body, handle.read())


#  ----------------------------------------------------------------------------
#  2. Rejections: bad Host, bad token, bad Origin, path traversal
#  ----------------------------------------------------------------------------

class TestRejections(BbtDbgTestCase):

    def start(self):
        self.start_server({"send": []})

    def test_bad_host(self):
        self.start()
        status, _, _ = self.get("", headers={"Host": "evil.example.com"})
        self.assertEqual(status, 403)
        status, _, _ = self.get(
            "", headers={"Host": "127.0.0.1:1"})
        self.assertEqual(status, 403)
        status, _, _ = self.get(
            "", headers={"Host": "localhost:%d" % self.server.port})
        self.assertEqual(status, 403)

    def test_bad_token(self):
        self.start()
        port = self.server.port
        # Well-formed but wrong 64-hex token.
        status, _, _ = http_request(port, "GET", "/" + "0" * 64 + "/")
        self.assertEqual(status, 403)
        # Non-hex token of the right length.
        status, _, _ = http_request(port, "GET", "/" + "g" * 64 + "/")
        self.assertEqual(status, 403)
        # Correct token but no trailing slash.
        status, _, _ = http_request(
            port, "GET", "/" + self.server.token)
        self.assertEqual(status, 403)
        # Correct token, wrong separator character.
        status, _, _ = http_request(
            port, "GET", "/" + self.server.token + "x/")
        self.assertEqual(status, 403)

    def test_bad_origin_on_post(self):
        self.start()
        # POST with a foreign Origin must be rejected and must not
        # reach the engine.
        status, _, _ = self.post(
            "command/finish", headers={"Origin": "http://evil.example.com"})
        self.assertEqual(status, 403)
        status, _, _ = self.post(
            "command/finish",
            headers={"Origin": "http://127.0.0.1:1"})
        self.assertEqual(status, 403)
        status, _, _ = self.post(
            "command/finish", headers={"Origin": "null"})
        self.assertEqual(status, 403)
        self.assertEqual(self.read_command_log(), [])

        # The same command with the correct Origin is accepted, and the
        # engine receives exactly one Finish.
        status, _, _ = self.post(
            "command/finish", headers={"Origin": self.origin()})
        self.assertEqual(status, 204)
        self.wait_for_command_log([7])
        self.assertEqual(self.server.wait_exit(), 0)

    def test_path_traversal(self):
        self.start()
        # Traversal inside an asset prefix is rejected with 403.
        for route in ("js/../Makefile",
                      "js/../../Makefile",
                      "css/../Makefile",
                      "html/../Makefile"):
            status, _, body = self.get(route)
            self.assertEqual(status, 403, route)
            self.assertNotIn(b"SPDX", body, route)
        # Percent-encoded and backslash variants are rejected too.
        for route in ("js/%2e%2e/Makefile",
                      "js/%2e%2e%2fMakefile",
                      "js/..%5cMakefile",
                      "js/..\\Makefile"):
            status, _, body = self.get(route)
            self.assertEqual(status, 403, route)
            self.assertNotIn(b"SPDX", body, route)
        # A traversal outside the asset prefixes is not served either.
        status, _, body = self.get("../Makefile")
        self.assertNotEqual(status, 200)
        self.assertNotIn(b"SPDX", body)
        # A missing asset inside a valid prefix is a plain 404.
        status, _, _ = self.get("js/does-not-exist.js")
        self.assertEqual(status, 404)


#  ----------------------------------------------------------------------------
#  3. SSE history replay
#  ----------------------------------------------------------------------------

class TestSSEReplay(BbtDbgTestCase):

    SOURCE_LINES = [
        "Feature: demo",
        "héllo wörld",
        "tab\there",
        'quote"and\\backslash',
    ]

    def plan(self):
        return {
            "send": [
                {"kind": "source",
                 "file": "demo.feature",
                 "lines": self.SOURCE_LINES},
                {"kind": "model",
                 "total_steps": 5,
                 "documents": [
                     {"name": "demo.feature",
                      "line": 1,
                      "scenarios": [{"name": "direct", "line": 3}],
                      "features": [
                          {"name": "Feature A",
                           "line": 10,
                           "scenarios": [{"name": "sc1", "line": 12},
                                         {"name": "sc2", "line": 20}]},
                      ]},
                 ]},
                {"kind": "event",
                 "event": "before_step",
                 "file": "demo.feature",
                 "line": 12,
                 "column": 3,
                 "failed": False,
                 "label": "Given héllo",
                 "feature": "Feature A",
                 "background": False},
                {"kind": "output", "text": "café output"},
            ],
        }

    def test_history_replay(self):
        self.start_server(self.plan())
        client = self.open_sse()
        self.assertEqual(client.status, 200)
        self.assertEqual(client.headers.get("content-type"),
                         "text/event-stream")

        events = []
        for _ in range(4):
            events.append(client.read_json(timeout=15.0))

        # All events are named 'bbt' with sequential ids starting at 1.
        self.assertEqual([e[0] for e in events], ["1", "2", "3", "4"])
        for _, event_name, _, _ in events:
            self.assertEqual(event_name, "bbt")

        # Source event, including the non-ASCII line.
        _, _, source, raw_source = events[0]
        self.assertEqual(source["kind"], "source")
        self.assertEqual(source["file"], "demo.feature")
        self.assertEqual(len(source["lines"]), 4)

        # Byte-preserving JSON contract: bytes >= 0x7f and control bytes
        # are escaped as lowercase \u00xx, so encoding the parsed string
        # as latin-1 restores the original UTF-8 bytes exactly.
        self.assertIn(b"\\u00c3\\u00a9", raw_source)   # é in UTF-8
        self.assertIn(b"\\u00c3\\u00b6", raw_source)   # ö in UTF-8
        self.assertIn(b"\\u0009", raw_source)          # tab
        self.assertIn(b'quote\\"and\\\\backslash', raw_source)
        for expected, actual in zip(self.SOURCE_LINES, source["lines"]):
            self.assertEqual(actual.encode("latin-1"),
                             expected.encode("utf-8"))

        # Model event with nested documents/features/scenarios.
        _, _, model, _ = events[1]
        self.assertEqual(model["kind"], "model")
        self.assertEqual(model["total_steps"], 5)
        document = model["documents"][0]
        self.assertEqual(document["name"], "demo.feature")
        self.assertEqual(document["line"], 1)
        self.assertEqual(document["scenarios"],
                         [{"name": "direct", "line": 3}])
        feature = document["features"][0]
        self.assertEqual(feature["name"], "Feature A")
        self.assertEqual(feature["line"], 10)
        self.assertEqual(feature["scenarios"][1],
                         {"name": "sc2", "line": 20})

        # Event event.
        _, _, event, _ = events[2]
        self.assertEqual(event["kind"], "event")
        self.assertEqual(event["event"], "before_step")
        self.assertEqual(event["file"], "demo.feature")
        self.assertEqual(event["line"], 12)
        self.assertEqual(event["column"], 3)
        self.assertIs(event["failed"], False)
        self.assertEqual(event["label"].encode("latin-1"),
                         "Given héllo".encode("utf-8"))
        self.assertEqual(event["feature"], "Feature A")
        self.assertIs(event["background"], False)

        # Output event.
        _, _, output, _ = events[3]
        self.assertEqual(output["kind"], "output")
        self.assertEqual(output["text"].encode("latin-1"),
                         "café output".encode("utf-8"))

    def test_late_connection_replays_full_history(self):
        """A client connecting after all messages still sees everything."""
        self.start_server(self.plan())
        # Give the engine a moment to push its messages; the replay
        # must not depend on when the client connects.  The bounded
        # read below is the real synchronization: history is append-only.
        client = self.open_sse()
        kinds = []
        for _ in range(4):
            _, _, data, _ = client.read_json(timeout=15.0)
            kinds.append(data["kind"])
        self.assertEqual(kinds, ["source", "model", "event", "output"])


#  ----------------------------------------------------------------------------
#  4. POST command/finish
#  ----------------------------------------------------------------------------

class TestFinishCommand(BbtDbgTestCase):

    def test_finish_releases_engine_and_propagates_exit_status(self):
        self.start_server({
            "send": [
                {"kind": "event", "event": "before_step",
                 "file": "demo.feature", "line": 12, "column": 3,
                 "label": "Given something", "feature": "Feature A"},
            ],
            "on_finish": {
                "send": [
                    {"kind": "event", "event": "execution_finished"},
                    {"kind": "output",
                     "text": "summary: 1 scenario, 5 steps, 0 failed"},
                ],
                "exit_code": 42,
            },
        })
        client = self.open_sse()
        _, _, first, _ = client.read_json(timeout=15.0)
        self.assertEqual(first["kind"], "event")
        self.assertEqual(first["event"], "before_step")

        # POST finish with the correct Origin.
        status, _, _ = self.post(
            "command/finish", headers={"Origin": self.origin()})
        self.assertEqual(status, 204)

        # The fake engine receives Finish (kind 7).
        self.wait_for_command_log([7])

        # Final SSE events arrive: state, execution_finished, output.
        seen = client.read_until(
            lambda e: e[2] and b'"output"' in e[2], timeout=15.0)
        payloads = [json.loads(e[2].decode("ascii")) for e in seen]
        kinds = [p["kind"] for p in payloads]
        self.assertIn("state", kinds)
        self.assertIn("event", kinds)
        self.assertEqual(kinds[-1], "output")
        state = next(p for p in payloads if p["kind"] == "state")
        self.assertIs(state["finished"], True)
        self.assertEqual(state["status"],
                         "running to the end, no more stops")
        finished = next(p for p in payloads
                        if p["kind"] == "event"
                        and p.get("event") == "execution_finished")
        self.assertIsNotNone(finished)
        self.assertEqual(payloads[-1]["text"],
                         "summary: 1 scenario, 5 steps, 0 failed")

        # bbt_dbg exits with the engine's exit status.
        self.assertEqual(self.server.wait_exit(timeout=20.0), 42)

    def test_unknown_command_is_404(self):
        self.start_server({"send": []})
        status, _, _ = self.post("command/bogus",
                                 headers={"Origin": self.origin()})
        self.assertEqual(status, 404)
        # GET on a command route is rejected.
        status, _, _ = self.get("command/finish")
        self.assertEqual(status, 405)
        self.assertEqual(self.read_command_log(), [])


#  ----------------------------------------------------------------------------
#  5. SSE lifecycle: disconnect grace period and client takeover
#  ----------------------------------------------------------------------------

class TestSSELifecycle(BbtDbgTestCase):

    def test_disconnect_triggers_finish_after_grace_period(self):
        """Closing the SSE tab without Finish makes the server send
        Finish after its short reconnect grace period, releasing the
        fake engine."""
        self.start_server({
            "send": [
                {"kind": "event", "event": "before_step",
                 "file": "demo.feature", "line": 12, "column": 3,
                 "label": "Given something", "feature": "Feature A"},
            ],
        })
        client = self.open_sse()
        _, _, first, _ = client.read_json(timeout=15.0)
        self.assertEqual(first.get("event"), "before_step")

        # Simulate the browser tab being closed, without any Finish.
        client.abort()

        # The server detects the closed socket, waits out its ~1 s
        # reconnect grace period, then sends Finish to the engine.
        self.wait_for_command_log([7], timeout=20.0)

        # The engine was released: it sent its final messages and
        # exited, and bbt_dbg follows with the engine's status.
        self.assertEqual(self.server.wait_exit(timeout=20.0), 0)

    def test_second_connection_replays_and_takes_over(self):
        """A late second SSE connection replays the earlier history and
        takes over from the first connection."""
        self.start_server({
            "send": [
                {"kind": "event", "event": "before_step",
                 "file": "demo.feature", "line": 12, "column": 3,
                 "label": "step one", "feature": "Feature A"},
                {"kind": "output", "text": "early output"},
            ],
            "on_finish": {
                "send": [
                    {"kind": "event", "event": "execution_finished"},
                ],
                "exit_code": 0,
            },
        })
        first = self.open_sse()
        first_events = [first.read_json(timeout=15.0) for _ in range(2)]
        self.assertEqual([e[0] for e in first_events], ["1", "2"])

        # A second connection takes over: the server closes the first
        # stream and replays the whole history on the new one.
        second = self.open_sse()
        replayed = [second.read_json(timeout=15.0) for _ in range(2)]
        self.assertEqual([e[0] for e in replayed], ["1", "2"])
        for old, new in zip(first_events, replayed):
            self.assertEqual(old[2], new[2])   # same JSON payloads
            self.assertEqual(old[1], new[1])   # same event name

        # The first stream is closed by the server.
        first.expect_eof(timeout=10.0)

        # New events after the takeover reach the second connection.
        status, _, _ = self.post(
            "command/finish", headers={"Origin": self.origin()})
        self.assertEqual(status, 204)
        seen = second.read_until(
            lambda e: e[2] and b"execution_finished" in e[2], timeout=15.0)
        payloads = [json.loads(e[2].decode("ascii")) for e in seen]
        self.assertIn("state", [p["kind"] for p in payloads])
        self.assertEqual(payloads[-1].get("event"), "execution_finished")

        self.wait_for_command_log([7])
        self.assertEqual(self.server.wait_exit(timeout=20.0), 0)


if __name__ == "__main__":
    unittest.main()
