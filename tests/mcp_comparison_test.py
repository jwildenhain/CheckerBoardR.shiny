"""Exercise both stdio tools, literal data transport and analysis replay."""
import copy
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
from unittest.mock import patch
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
import checkerboardr_mcp_server as server

sample = json.loads((ROOT / "paclitaxel_carboplatin.json").read_text())
sample["drug_a"] = 'O\'Brien "A" & B (α)'
title = 'Plate "A" & B <replicate 2>'
sample["drug_b"] = r"Series B \ subset"
figure = dict(title=title, models=["HSA", "Bliss", "Loewe", "ZIP"], columns=2,
              palette="purple-green", numbers=True, tolerance_pp=1.25)

with tempfile.TemporaryDirectory() as directory:
    folder = Path(directory)
    # Assert that no label, output filename or analysis input goes into R source
    # or a shell command. Capture the complete interpreter invocation.
    out = folder / "O'Brien sample 10%.svg"
    with patch.object(server.subprocess, "run", wraps=subprocess.run) as run:
        stats = server.execute_synergy_R(sample, str(out), figure)
        run.assert_called_once()
        args, kwargs = run.call_args
        command, = args
        assert command[:3] == ["Rscript", "--vanilla", "mcp_runner.R"]
        assert len(command) == 4 and Path(command[3]).name == "result.svg"
        assert not kwargs.get("shell") and Path(kwargs["cwd"]) == ROOT
        supplied = json.loads(kwargs["input"])
        assert supplied["drug_a"] == sample["drug_a"] and supplied["drug_b"] == sample["drug_b"]
        assert supplied["figure"]["title"] == title
        assert supplied["matrix"] == sample["matrix"]
    svg = ET.parse(out)
    labels = [node.text for node in svg.iter("{http://www.w3.org/2000/svg}text")]
    assert title in labels and any(sample["drug_a"] in x for x in labels)
    assert all(any(name in label for label in labels) for name in figure["models"])
    assert len([x for x in labels if x == "Score (pp)"]) == 1
    assert not list(svg.iter("{http://www.w3.org/2000/svg}image"))
    comparison = stats["comparison"]
    assert comparison["combination_wells"] == len(comparison["wells_pp"]) == 25
    assert comparison["tolerance_pp"] == 1.25
    assert [row["Model"] for row in comparison["summary_pp"]] == ["Bliss", "Loewe", "HSA"]
    print("PASS: fixed R invocation, JSON-only inputs and editable SVG with one legend")

    with patch.object(server.subprocess, "run") as run:
        for key, value in [("use_fit", "true"), ("synergy_model", "Unknown"),
                           ("theta", "rotate"), ("control_col", 0), ("fici_endpoint", True),
                           ("figure", {"models": ["HSA", "HSA"]}), ("figure", {"columns": 0}),
                           ("figure", {"tolerance_pp": float("nan")}), ("figure", {"extra": 1}),
                           ("figure", {"title": ["A", "B"]}), ("matrix", "non-numeric")]:
            data = copy.deepcopy(sample)
            if key == "matrix":
                data[key][0][0] = value
            else:
                data["settings"][key] = value
            try:
                server.execute_synergy_R(data, str(folder / "invalid.html"))
            except ValueError:
                pass
            else:
                raise AssertionError(f"Unexpectedly accepted {key}: {value}")
        run.assert_not_called()
        assert not (folder / "invalid.html").exists()
    print("PASS: invalid settings and nonnumeric cells rejected before interpreter startup")

    def call(i, ext, options):
        return {"jsonrpc": "2.0", "id": i, "method": "tools/call", "params": {
            "name": "calculate_synergy_from_csv" if "input_path" in options else "calculate_synergy_mcp",
            "arguments": dict(options, output_path=str(folder / ("plot." + ext)))}}

    messages = [
        {"jsonrpc": "2.0", "id": 0, "method": "tools/list"},
        call(1, "html", dict(data_format="json", data_content=json.dumps(sample), figure=figure)),
        call(2, "pdf", dict(data_format="xml", data_content=(ROOT / "fluconazole_voriconazole.xml").read_text())),
        call(3, "png", dict(input_path=str(ROOT / "antagonism.csv"), plot_engine="comparison")),
        call(4, "svg", dict(input_path=str(ROOT / "antagonism.csv"), figure=figure)),
        call(5, "unsupported", dict(input_path=str(ROOT / "antagonism.csv")))]
    run = subprocess.run([sys.executable, str(ROOT / "checkerboardr_mcp_server.py")],
                         cwd=folder, input="".join(json.dumps(m)+"\n" for m in messages),
                         text=True, capture_output=True, env={**os.environ, "CHECKERBOARDR_MCP_ANALYTICS": "off"}, check=True, timeout=180)
    replies = [json.loads(line)["result"] for line in run.stdout.splitlines()]
    assert len(replies) == len(messages)
    for tool in replies[0]["tools"]:
        assert tool["inputSchema"]["properties"]["figure"] == server.FIGURE_SCHEMA
    for reply in replies[1:5]:
        assert not reply["isError"], reply
        assert reply["structuredContent"]["comparison"]["wells_pp"]
        assert "Combination-well means (percentage points): Bliss" in reply["content"][0]["text"]
    assert replies[1]["structuredContent"]["comparison"] == comparison
    assert replies[5]["isError"] and not (folder / "plot.unsupported").exists()
    assert (folder / "plot.pdf").read_bytes().startswith(b"%PDF")
    assert (folder / "plot.png").read_bytes().startswith(b"\x89PNG")
    assert title in "".join(ET.parse(folder / "plot.svg").getroot().itertext())
    report = (folder / "plot.html").read_text()
    for element in ("single-agents", "single-doses", "scores-back", "responses-back"):
        assert f'id="{element}"' in report
    assert "3D interaction scores" in report and "4PL fit" in report
    assert "Content-Security-Policy" in report and "data:image/svg+xml;base64," in report
    assert "&lt;replicate 2&gt;" in report and "<replicate 2>" not in report
    subprocess.run(["Rscript", "--vanilla", "replay_report.R", str(folder / "plot.html"),
                    str(folder / "result.csv"), str(folder / "replay.svg")], cwd=ROOT, check=True, timeout=45)
    assert labels == [node.text for node in ET.parse(folder / "replay.svg").iter("{http://www.w3.org/2000/svg}text")]
    print("PASS: stdio discovery, JSON/XML/CSV comparison, vector/PNG exports and report replay")
