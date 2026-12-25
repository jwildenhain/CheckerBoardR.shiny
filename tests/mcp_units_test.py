"""Regression coverage for catalogue CSVs and units passed through the R bridge."""
import json
from pathlib import Path
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
import checkerboardr_mcp_server as server

catalogue = ROOT / "www/catalogue"
entries = json.loads((catalogue / "records.json").read_text())
for entry in entries:
    path = catalogue / "matrices" / (entry["id"] + ".csv")
    if entry["kind"] == "growth":
        try:
            server.parse_delimited_file(str(path))
        except ValueError as e:
            assert "Invalid concentration label" in str(e)
        else:
            raise AssertionError(f"Plate coordinates were treated as doses for {entry['id']}")
        continue
    parsed = server.parse_delimited_file(str(path))
    assert parsed["unit_a"] == parsed["unit_b"] == entry["unit"], entry["id"]
print(f"PASS: {len(entries)} catalogue matrices checked for valid units or rejection of unmapped wells")

with tempfile.TemporaryDirectory() as temp:
    path = Path(temp) / "A_B.csv"
    path.write_text("dose,0nM,1e-5nM,1e3nM\n0µg/mL,1,.8,.5\n.1µg/mL,.9,.6,.2\n")
    parsed = server.parse_delimited_file(str(path))
    assert parsed["concentrations_a"] == [0, .00001, 1000]
    assert (parsed["unit_a"], parsed["unit_b"]) == ("nM", "µg/mL")
    stats = server.execute_synergy_R(parsed, str(Path(temp) / "test.png"))
    assert stats["dose_labels_a"] == ["0nM", "1e-05nM", "1000nM"], stats
    assert stats["dose_labels_b"] == ["0µg/mL", "0.1µg/mL"], stats
    assert server._parse_axis(["0", "1E+3"]) == ([0, 1000], "")
    try:
        server._parse_axis(["1nM", "2uM"])
    except ValueError:
        pass
    else:
        raise AssertionError("Mixed units within one axis were accepted")
print("PASS: units, scientific notation and R plot labels")
