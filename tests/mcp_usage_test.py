"""Exercise the actual stdio dispatch and local transport without contacting GA4."""
from io import StringIO
import json
import os
from pathlib import Path
import socket
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
import checkerboardr_mcp_server as server
import mcp_metrics_relay as relay
import mcp_usage as usage

PRIVATE = "unpublished-example"
SALT = b"0123456789abcdef" * 2


def call(args, tool=usage.TOOLS[0]):
    return dict(jsonrpc="2.0", id=12, method="tools/call", params=dict(name=tool, arguments=args))


def dispatch(*messages):
    incoming = StringIO("".join(json.dumps(m) + "\n" for m in messages))
    outgoing = StringIO()
    with patch.object(sys, "stdin", incoming), patch.object(sys, "stdout", outgoing), \
            patch.object(sys, "stderr", StringIO()):
        server.main()
    return [json.loads(s) for s in outgoing.getvalue().splitlines()]


class UsageTests(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.folder = Path(folder.name)
        self.channel = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
        self.addCleanup(self.channel.close)
        self.channel.settimeout(0.1)
        path = str(self.folder / "events")
        self.channel.bind(path)
        for cm in (patch.object(usage, "SOCKET", path),
                   patch.dict(os.environ, CHECKERBOARDR_MCP_ANALYTICS="on",
                              CHECKERBOARDR_MCP_CLIENT_ID="", CHECKERBOARDR_MCP_VERIFY="0")):
            cm.start()
            self.addCleanup(cm.stop)
        data = json.loads((ROOT / "paclitaxel_carboplatin.json").read_text())
        data["drug_a"] = PRIVATE
        data["settings"]["synergy_model"] = "ZIP"
        self.args = dict(output_path=str(self.folder / (PRIVATE + ".html")),
                         data_format="json", data_content=json.dumps(data),
                         figure=dict(title=PRIVATE, models=["ZIP", "HSA"]))

    def receive(self):
        raw = self.channel.recv(1024)
        self.assertNotIn(PRIVATE.encode(), raw)
        self.assertNotIn(str(self.folder).encode(), raw)
        self.assertNotIn(b"matrix", raw)
        return relay.payload(json.loads(raw), SALT)

    def empty(self):
        with self.assertRaises(socket.timeout):
            self.channel.recv(1)

    def test_success_and_filters(self):
        csv = dict(input_path=str(ROOT / "antagonism.csv"), drug_b=PRIVATE,
                   output_path=str(self.folder / (PRIVATE + ".png")))
        with patch.object(server, "execute_synergy_R", side_effect=[
                {"comparison": dict(summary_pp=[], note=PRIVATE, wells_pp=[PRIVATE])},
                {"comparison": dict(summary_pp=[], note=PRIVATE)}]):
            replies = dispatch(dict(method="tools/list", id=1), call({}, "unknown"),
                               call(self.args), call(csv, usage.TOOLS[1]))
        self.assertTrue(all(not r["result"]["isError"] for r in replies[-2:]))
        for tool, fmt, model in zip(usage.TOOLS, ("html", "png"), ("ZIP", "Bliss")):
            start, end = self.receive(), self.receive()
            self.assertEqual(start["client_id"], end["client_id"])
            events = start["events"] + end["events"]
            self.assertEqual([e["name"] for e in events],
                             ["mcp_usage_start", "mcp_usage_complete", "mcp_usage_file"])
            for event in events:
                p = event["params"]
                self.assertEqual((p["app_name"], p["interface"], p["tool"], p["output_format"]),
                                 ("checkerboardr", "mcp", tool, fmt))
                self.assertEqual(p["usage_source"], "production")
                self.assertPositive(p["session_id"])
                self.assertPositive(p["engagement_time_msec"])
            self.assertPositive(events[1]["params"]["duration_ms"])
            self.assertNotIn("duration_ms", events[2]["params"])
            self.assertEqual(events[1]["params"]["model"], model)
            if fmt == "html":
                self.assertEqual(events[2]["params"]["panel_models"], "HSA,ZIP")
                self.assertEqual(events[2]["params"]["plot_engine"], "comparison")
            else:
                self.assertNotIn("panel_models", events[2]["params"])
        self.empty()

    def assertPositive(self, value):
        self.assertIsInstance(value, int)
        self.assertGreater(value, 0)

    def test_failures_never_count_success(self):
        with patch.object(server, "execute_synergy_R", side_effect=[
                RuntimeError(PRIVATE), subprocess.TimeoutExpired(PRIVATE, 120), OSError(PRIVATE)]):
            results = dispatch(call({**self.args, "data_format":PRIVATE}), call(None),
                               call(self.args), call(self.args), call(self.args))
        for reply, reason in zip(results, ["validation", "validation", "calculation", "timeout", "io"]):
            self.assertTrue(reply["result"]["isError"])
            self.assertEqual(self.receive()["events"][0]["name"], "mcp_usage_start")
            events = self.receive()["events"]
            self.assertEqual([e["name"] for e in events], ["mcp_usage_failed"])
            self.assertEqual(events[0]["params"]["failure_category"], reason)
            self.assertPositive(events[0]["params"]["duration_ms"])
        self.empty()

    def test_no_socket_opt_out_or_busy(self):
        with patch.dict(os.environ, CHECKERBOARDR_MCP_ANALYTICS="off"):
            dispatch(call({}))
        with patch.object(usage, "SOCKET", "/nonexistent/path"):
            dispatch(call({}))
        with patch.object(socket, "socket", side_effect=BlockingIOError), \
                patch.object(server, "execute_synergy_R", return_value={
                    "comparison":dict(summary_pp=[], note="ok")}):
            self.assertFalse(dispatch(call(self.args))[0]["result"]["isError"])
        self.empty()

    def test_allowlist_client_and_post(self):
        msg = dict(tool=usage.TOOLS[0], outcome="complete", duration_ms=1300,
                   model=PRIVATE, input_format="xml", output_format="pdf", usage_source="verification",
                   client="a"*32, arbitrary_field=PRIVATE, panels=["HSA", PRIVATE])
        one = relay.payload(msg, SALT)
        self.assertNotIn(PRIVATE, json.dumps(one))
        self.assertNotIn("a"*32, json.dumps(one))
        self.assertEqual(one["events"][0]["params"]["usage_source"], "verification")
        self.assertEqual(one["client_id"], relay.payload(msg, SALT)["client_id"])
        self.assertNotEqual(one["client_id"], relay.payload({**msg, "client":"b"*32}, SALT)["client_id"])
        with self.assertRaises(ValueError):
            relay.payload({**msg, "tool":PRIVATE}, SALT)
        with patch.object(relay.http.client, "HTTPSConnection") as connection:
            conn = connection.return_value
            conn.getresponse.return_value.status = 204
            relay.send(one, "G-TEST", "dummy")
            connection.assert_called_once_with("www.google-analytics.com", timeout=3)
            method, url, body, _ = conn.request.call_args.args
            self.assertEqual(method, "POST")
            self.assertTrue(url.startswith("/mp/collect?"))
            self.assertEqual(json.loads(body), one)
            conn.getresponse.return_value.status = 503
            with self.assertRaises(OSError):
                relay.send(one, "G-TEST", "dummy")
            self.assertEqual(conn.request.call_count, 2)


if __name__ == "__main__":
    unittest.main(verbosity=2)
