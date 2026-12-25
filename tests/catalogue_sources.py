"""Audit released coordinates against source data. Run after catalogue/extract.py.

Requires Poppler (pdftotext and pdftocairo) to read the labelled Cokol traces.
"""
from collections import defaultdict, Counter
import csv
import hashlib
import io
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import urllib.request
import zipfile

import numpy as np
import openpyxl

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
from catalogue.extract import SOURCES, YEAST
from catalogue.render import RECORDS, _load_matrix_data, surface_smoothness


def check_grid(record, xs, ys, unit, values):
    x, y, z, _, _ = _load_matrix_data(record)
    assert record["unit"] == unit
    np.testing.assert_allclose(np.asarray(x, float), xs, rtol=1e-10, atol=1e-12)
    np.testing.assert_allclose(np.asarray(y, float), ys, rtol=1e-10, atol=1e-12)
    np.testing.assert_allclose(z, values, rtol=1e-11, atol=1e-10)


def cokol(files, cache):
    pdf = cache / "cokol.pdf"
    if not pdf.exists():
        urllib.request.urlretrieve(SOURCES["cokol-original.zip"][0].replace("s1.zip", "s2.pdf"), pdf)
    assert hashlib.sha256(pdf.read_bytes()).hexdigest() == "906588ab8722c7b4581d1038ddb32e49cc07e8081efd97a556eb36fcb432654c"
    records = {r["location"]: r for r in RECORDS if r["study"] == "cokol"}
    with zipfile.ZipFile(files["cokol-original.zip"]) as archive, tempfile.TemporaryDirectory() as tmp:
        svg = Path(tmp) / "panel.svg"
        for page in range(17, 67):
            args = ["-f", str(page), "-l", str(page)]
            text = subprocess.check_output(["pdftotext", *args, "-bbox", pdf, "-"], text=True)
            labels = re.findall(r'<word xMin="([0-9.]+)" yMin="([0-9.]+)" [^>]*>\[(\w+)\]', text)
            ordered = sorted(labels, key=lambda item: float(item[1]))
            horizontal = [v for x, y, v in ordered if 170 < float(x) < 260]
            vertical = [v for x, y, v in ordered if 70 < float(x) < 95]
            subprocess.run(["pdftocairo", *args, "-svg", pdf, svg], check=True)
            traces = re.findall(r'stroke="rgb\(0%, 0%, 100%\)" [^>]*? d="([^"]+)"', svg.read_text())
            assert len(horizontal) == len(vertical) == 4 and len(traces) == 256
            for panel, (a, b) in enumerate(zip(horizontal, vertical)):
                if a == b:
                    continue
                member = f"Dataset/{a}-{b}.txt"
                record = records.pop(member)
                assert (record["a"], record["b"]) == (YEAST[a][0], YEAST[b][0])
                raw = np.loadtxt(archive.open(member)).reshape(96, 8, 8)
                series = []
                for n, path in enumerate(traces[64*panel:64*(panel+1)]):
                    points = np.array(re.findall(r'([\d.]+) ([\d.]+)', path), float)
                    # Figure S1 has four 288 pt panels. Each 28.875 pt cell has
                    # a 1.07 pt inset and a 26.73 pt vertical range for OD 0–1.
                    bottom = 1094.62 - 288*panel - 28.875*(n % 8) + 1.07
                    times = np.linspace(points[0, 0], points[-1, 0], 96)
                    series.append(np.interp(times, points[:, 0], (points[:, 1]-bottom)/26.73))
                # The PDF draws down each column starting at the highest Y dose.
                figure = np.array(series).reshape(8, 8, 96)[:, ::-1].transpose(2, 1, 0)
                oriented = raw.transpose(0, 2, 1)
                error = np.abs(figure-oriented).mean()
                assert error < .0005 and error < np.abs(figure-raw).mean(), member
                check_grid(record, np.linspace(0, YEAST[a][1], 8), np.linspace(0, YEAST[b][1], 8),
                           "µg/mL", oriented[10:].sum(axis=0))
    assert not records
    print("PASS: 175 named Cokol axes and 1,075,200 OD observations matched to Figure S1")


def coordinate_records(files):
    # Look up each exported well by its compound names and numeric coordinates.
    groups = defaultdict(lambda: defaultdict(list))
    for key in ("breast", "validation"):
        with files[key].open("rb") as stream:
            sheet = openpyxl.load_workbook(stream, read_only=True, data_only=True).active
            sheet.reset_dimensions()
            rows = sheet.iter_rows(max_col=8, values_only=True)
            headers = next(rows)
            for row in rows:
                d = dict(zip(headers, row))
                group = (f'{key} PairIndex {d["PairIndex"]}', d["Drug1"], d["Drug2"], d["Cell"], d["ConcUnit"])
                groups[group][d["Conc1"], d["Conc2"]].append(d["Response"])
    for key in ("ONEIL", "mathews"):
        script = "options(digits=17);write.csv(get(load(commandArgs(TRUE)[1])),row.names=FALSE)"
        data = subprocess.check_output(["Rscript", "-e", script, files[key+"_screening_data.rda"]], text=True)
        for d in csv.DictReader(io.StringIO(data)):
            block = "block " + d["block_id"]
            if key == "ONEIL":
                group = (block, d["drug1"], d["drug2"], d["cell_line_name"], d["conc_unit"])
                point = float(d["conc1"]), float(d["conc2"])
            else:
                group = (block, d["drug_col"].capitalize(), d["drug_row"].capitalize(), "TMD8", d["conc_c_unit"])
                assert d["conc_c_unit"] == d["conc_r_unit"]
                point = float(d["conc_c"]), float(d["conc_r"])
            groups[group][point].append(float(d["response"]))
    with files["es1data.csv"].open() as stream:
        es1 = list(csv.DictReader(stream))
    for r in RECORDS:
        if r["study"] in ("cokol", "wildenhain"):
            continue
        if r["study"] == "stewart":
            wells = defaultdict(list)
            for d in es1:
                if d["Sample1"] in ("DMSO", r["a"]) and d["Sample2"] in ("DMSO", r["b"]):
                    coords = float(d["Conc1"])*1e9, float(d["Conc2"])*1e9
                    wells[coords].append(100*10**float(d["Act"]))
            assert r["unit"] == "nM"
        else:
            wells = groups.pop(tuple(r[k] for k in ("location", "a", "b", "model", "unit")))
        xs, ys = [sorted(set(pt[i] for pt in wells)) for i in (0, 1)]
        assert len(wells) == len(xs)*len(ys)
        check_grid(r, xs, ys, r["unit"], [[np.mean(wells[x,y]) for x in xs] for y in ys])
    assert not groups
    print("PASS: 221 coordinate-labelled grids and units")


def chemgrid():
    selection = json.loads((ROOT / "catalogue/chemgrid.json").read_text())
    records = {r["archive_id"]: r for r in RECORDS if r["study"] == "wildenhain"}
    scores = []
    for d in selection:
        r = records.pop(d["archive_id"])
        x, y, z, inh, bliss = _load_matrix_data(r)
        assert z == d["growth"] and r["score"] is inh is bliss is None
        if d["archive_id"] in ("DRM_0328", "DRM_0333"):
            assert x == y == ["DMSO", "0.05µM", "0.158µM", "0.5µM", "1.58µM", "5µM", "15.8µM", "50µM"]
        else:
            assert x == [f"C{i}" for i in range(1,9)] and y == [f"R{i}" for i in range(1,9)]
        scores.append(surface_smoothness(z)[0])
        if len(scores) > 20:
            assert scores[-1] >= 75 and abs(surface_smoothness(z)[2]) <= .15 * np.ptp(z)
    assert not records and scores == sorted(scores, reverse=True)
    print("PASS: 26 ChemGRID plates, original order, dose evidence and ranking")


if __name__ == "__main__":
    cache = Path(sys.argv[1])
    files = {name: cache / ("cbr-" + name) for name in SOURCES}
    for key, path in files.items():
        assert hashlib.sha256(path.read_bytes()).hexdigest() == SOURCES[key][1]
    assert Counter(r["study"] for r in RECORDS) == dict(cokol=175, ianevski=210, oneil=2, mathews=2, stewart=7, wildenhain=26)
    chemgrid()
    coordinate_records(files)
    cokol(files, cache)
