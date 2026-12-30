# bbt, the black box tester (https://github.com/LionelDraghi/bbt)
# SPDX-License-Identifier: MIT OR Apache-2.0 WITH LLVM-exception
# SPDX-FileCopyrightText: 2026, Lionel Draghi

import http.client
import json
import os
from pathlib import Path
import re
import selectors
import shutil
import signal
import socket
import subprocess
import tempfile
import time
import unittest


ROOT = Path(__file__).resolve().parents[1]
BINARY = ROOT / "bbt_dbg"
FAKE_ENGINE = Path(__file__).with_name("fake_engine.py")


def protocol_text(value):
    return bytes(ord(char) & 255 for char in value).decode("utf-8")


class Frontend_Test(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="bbt-dbg-test-")
        self.addCleanup(self.temp.cleanup)
        self.proc = None

    def tearDown(self):
        if self.proc is not None:
            if self.proc.poll() is None:
                os.killpg(self.proc.pid, signal.SIGTERM)
            try:
                self.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                os.killpg(self.proc.pid, signal.SIGKILL)
                self.proc.wait(timeout=5)
            self.proc.stdout.close()
            self.proc.stderr.close()

    def start_session(self, engine_exit=0, installed=False):
        temp = Path(self.temp.name)
        binary = BINARY
        if installed:
            prefix = temp / "prefix"
            binary = prefix / "bin" / BINARY.name
            binary.parent.mkdir(parents=True)
            shutil.copy2(BINARY, binary)
            share = prefix / "share" / "bbt_dbg"
            share.mkdir(parents=True)
            for directory in ("html", "js", "css"):
                shutil.copytree(ROOT / directory, share / directory)

        engine = temp / "engine.py"
        shutil.copyfile(FAKE_ENGINE, engine)
        engine.chmod(0o755)
        bin_dir = temp / "bin"
        bin_dir.mkdir()
        browser = bin_dir / "xdg-open"
        browser.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        browser.chmod(0o755)
        self.log = temp / "engine.log"
        env = os.environ.copy()
        if installed:
            env.pop("BBT_DBG_ALIRE_PREFIX", None)
        env["PATH"] = str(bin_dir) + os.pathsep + env["PATH"]
        env["FAKE_ENGINE_LOG"] = str(self.log)
        env["FAKE_ENGINE_EXIT"] = str(engine_exit)
        self.proc = subprocess.Popen(
            [str(binary), "--engine=" + str(engine), "--gui"],
            cwd=temp,
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            bufsize=1,
            start_new_session=True,
        )
        selector = selectors.DefaultSelector()
        selector.register(self.proc.stderr, selectors.EVENT_READ)
        try:
            if not selector.select(timeout=10):
                self.fail("bbt_dbg did not print its session URL")
            line = self.proc.stderr.readline()
        finally:
            selector.close()
        match = re.search(
            r"Debug session on http://127\.0\.0\.1:(\d+)/([0-9a-f]{64})/", line
        )
        if not match:
            self.fail("invalid session URL: " + line)
        self.port = int(match.group(1))
        self.token = match.group(2)
        self.prefix = "/" + self.token + "/"
        self.origin = f"http://127.0.0.1:{self.port}"

    def request(self, method, path, host=None, origin=None):
        headers = {}
        if host is not None:
            headers["Host"] = host
        if origin is not None:
            headers["Origin"] = origin
        connection = http.client.HTTPConnection("127.0.0.1", self.port, timeout=10)
        try:
            connection.request(method, path, headers=headers)
            response = connection.getresponse()
            body = response.read()
            return response.status, response.headers, body
        finally:
            connection.close()

    def open_sse(self):
        connection = http.client.HTTPConnection("127.0.0.1", self.port, timeout=5)
        connection.request(
            "GET",
            self.prefix + "events",
            headers={"Accept": "text/event-stream", "Origin": self.origin},
        )
        response = connection.getresponse()
        self.assertEqual(response.status, 200)
        return connection, response

    def read_sse(self, response):
        event_id = None
        data = []
        while True:
            line = response.fp.readline()
            if not line:
                return None
            text = line.decode("utf-8").rstrip("\r\n")
            if text == "":
                if data:
                    message = json.loads("\n".join(data))
                    message["id"] = event_id
                    return message
                event_id = None
                continue
            if text.startswith("id: "):
                event_id = int(text[4:])
            elif text.startswith("data: "):
                data.append(text[6:])

    def close_sse(self, connection, response):
        response.close()
        connection.close()

    def test_assets_security_replay_and_finish(self):
        self.start_session()
        status, _, body = self.request("GET", self.prefix)
        self.assertEqual(status, 200)
        self.assertIn(b"bbt debugger", body)
        status, _, body = self.request("GET", self.prefix + "js/app.js")
        self.assertEqual(status, 200)
        self.assertIn(b"EventSource", body)

        mermaid = ROOT / "js" / "mermaid.min.js"
        status, headers, body = self.request("GET", self.prefix + "js/mermaid.min.js")
        self.assertEqual(status, 200)
        self.assertEqual(len(body), mermaid.stat().st_size)
        self.assertEqual(int(headers["Content-Length"]), mermaid.stat().st_size)

        status, _, _ = self.request("GET", self.prefix, host="evil.example")
        self.assertEqual(status, 403)
        status, _, _ = self.request("GET", "/" + "0" * 64 + "/")
        self.assertEqual(status, 403)
        status, _, _ = self.request(
            "POST", self.prefix + "command/finish", origin="http://evil.example"
        )
        self.assertEqual(status, 403)
        status, _, _ = self.request("GET", self.prefix + "js/../alire.toml")
        self.assertEqual(status, 403)

        first, first_response = self.open_sse()
        second = second_response = None
        try:
            initial = [self.read_sse(first_response) for _ in range(4)]
            self.assertEqual(
                [message["kind"] for message in initial],
                ["source", "model", "event", "output"],
            )
            self.assertEqual(protocol_text(initial[0]["lines"][0]), "# Café 😀")
            self.assertEqual(initial[2]["event"], "before_step")

            second, second_response = self.open_sse()
            replay = self.read_sse(second_response)
            self.assertEqual(replay["id"], 1)
            self.assertEqual(replay["kind"], "source")

            status, _, _ = self.request(
                "POST", self.prefix + "command/finish", origin=self.origin
            )
            self.assertEqual(status, 204)
            seen = []
            while True:
                message = self.read_sse(second_response)
                if message is None:
                    break
                seen.append(message)
                if message["kind"] == "output" and message["text"] == "summary":
                    break
            self.assertIn("execution_finished", [m.get("event") for m in seen])
            self.assertEqual(self.proc.wait(timeout=10), 0)
            self.assertIn("command 7", self.log.read_text(encoding="utf-8"))
        finally:
            self.close_sse(first, first_response)
            if second is not None:
                self.close_sse(second, second_response)

    def test_idle_connection_times_out_without_blocking_server(self):
        self.start_session()
        idle = socket.create_connection(("127.0.0.1", self.port), timeout=5)
        self.addCleanup(idle.close)

        started = time.monotonic()
        status, _, _ = self.request("GET", self.prefix)
        elapsed = time.monotonic() - started
        self.assertEqual(status, 200)
        self.assertLess(elapsed, 10)

        status, _, _ = self.request(
            "POST", self.prefix + "command/finish", origin=self.origin
        )
        self.assertEqual(status, 204)
        self.assertEqual(self.proc.wait(timeout=10), 0)

    def test_installed_share_asset_layout(self):
        self.start_session(installed=True)
        for route in (
            "",
            "js/app.js",
            "css/jstree_themes/default/style.css",
        ):
            status, _, _ = self.request("GET", self.prefix + route)
            self.assertEqual(status, 200, route)

        status, _, _ = self.request(
            "POST", self.prefix + "command/finish", origin=self.origin
        )
        self.assertEqual(status, 204)
        self.assertEqual(self.proc.wait(timeout=10), 0)

    def test_tab_close_finishes_and_propagates_status(self):
        self.start_session(engine_exit=7)
        connection, response = self.open_sse()
        self.assertEqual(self.read_sse(response)["kind"], "source")
        self.close_sse(connection, response)
        self.assertEqual(self.proc.wait(timeout=15), 7)
        self.assertIn("command 7", self.log.read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
