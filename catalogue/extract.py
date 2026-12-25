"""Rebuild the curated catalogue: python3 catalogue/extract.py CACHE_DIR.

Requires openpyxl, numpy and Rscript. Downloads are pinned by SHA256.
Outputs are static assets consumed by Shiny and by the HTML renderer.
"""
import csv
import hashlib
import io
import json
import re
import subprocess
import sys
import urllib.request
import zipfile
from collections import defaultdict
from pathlib import Path
from statistics import mean

import numpy as np
import openpyxl

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / "www/catalogue"
REV = "ddee05bf9956922c0181fb9494979fa875b1b87f"
SYF = f"https://raw.githubusercontent.com/TangSoftwareLab/SynergyFinderR/{REV}/data/"
BRAID = "https://braid.stjude.org/data/examples/"
DRIVE = "https://drive.google.com/uc?authuser=0&id={}&export=download"
SOURCES = {
    "wildenhain.xlsx": ("https://chemgrid.org/download/supplementary-tables/SuppTable_S9_abbreviations_and_numbers.xlsx", "77ce14b0f767fd2af794ad639041acfaa534a8b6e5d04aef884322ac0afc6e97"),
    "cokol-original.zip": ("https://pmc-oa-opendata.s3.amazonaws.com/PMC3261710.1/msb201171-s1.zip", "73ed3e28b24fafdc8890e2b83bacde2d9159edc0ec4495456827c06953a110bb"),
    "cokoldata.csv": (BRAID + "cokoldata.csv", "b3a9760629755783f4729647cdf7c35554d7d6b8e045d4ee95b43a3c46a78918"),
    "breast": (DRIVE.format("1Dt3-DmsyJxWq2OBu6WkoOa9kLpFLAEEL"), "fd2049147919a4120d8e92aa5691ed6c3ca9fdc43be232b88f4634a2a919fcc0"),
    "validation": (DRIVE.format("1KyuZZVo53KhUFwxua4sWIIRoUyDq0o6m"), "363850481d9ef8999ab48af279c4538bf4fea0135d4274a5241a41cfe7bfd698"),
    "ONEIL_screening_data.rda": (SYF + "ONEIL_screening_data.rda", "53a52bd0eba1a128f9590320a66efdad7d739bdbf2d8d251bd351ca94f61900e"),
    "mathews_screening_data.rda": (SYF + "mathews_screening_data.rda", "256d26ff727935593699199fe36b0842cf3913d8317db3e79b9d87afe4e8c937"),
    "es1data.csv": (BRAID + "es1data.csv", "3e57b73b5353abf69e775bc8edf3003eefc1622c532945ce5505935223456012"),
}
PAPERS = {
    "wildenhain": ["Wildenhain et al. (2015) · ChemGRID", "Prediction of Synergism from Chemical-Genetic Interactions by Machine Learning", "10.1016/j.cels.2015.12.003"],
    "cokol": ["Cokol et al. (2011)", "Systematic exploration of synergistic drug pairs", "10.1038/msb.2011.71"],
    "ianevski": ["Ianevski et al. (2019)", "Prediction of drug combination effects with a minimal set of experiments", "10.1038/s42256-019-0122-4"],
    "mathews": ["Mathews Griner et al. (2014)", "High-throughput combinatorial screening identifies drugs that cooperate with ibrutinib to kill activated B-cell-like diffuse large B-cell lymphoma cells", "10.1073/pnas.1311846111"],
    "oneil": ["O’Neil et al. (2016)", "An unbiased oncology compound screen to identify novel combination strategies", "10.1158/1535-7163.MCT-15-0843"],
    "stewart": ["Stewart et al. (2014)", "Targeting the DNA repair pathway in Ewing sarcoma", "10.1016/j.celrep.2014.09.028"],
}
# Maximum doses in µg/mL from Cokol Table I. Each axis has seven equal steps.
YEAST = {
    "5FU": ("5-Fluorouracil", 28), "AbA": ("Aureobasidin A", 280), "AmB": ("Amphotericin B", .49),
    "Ani": ("Anisomycin", 3.5), "Ben": ("Benomyl", 28), "Bro": ("Bromopyruvate", 490),
    "C3P": ("CCCP", 21), "Cal": ("Calyculin A", 2.1), "Can": ("Cantharidin", 140),
    "Chl": ("Chlorzoxazone", 350), "Cis": ("Cisplatin", 80), "Clo": ("Clozapine", 105),
    "Cyc": ("Cycloheximide", .91), "Dyc": ("Dyclonine", 49), "Fen": ("Fenpropimorph", 1.54),
    "Hal": ("Haloperidol", 56), "Hyg": ("Hygromycin", 7), "Lat": ("Latrunculin B", 14),
    "Lit": ("Lithium", 4500), "Met": ("Methotrexate", 1000), "MMS": ("Methyl methanesulfonate", 175),
    "Myr": ("Myriocin", .350), "Pen": ("Pentamidine", 70), "Qnn": ("Quinine", 1000),
    "Qmy": ("Quinomycin", 30), "Rad": ("Radicicol", 56), "Rap": ("Rapamycin", .0049),
    "Sta": ("Staurosporine", 1.26), "Tac": ("Tacrolimus", 110), "Tam": ("Tamoxifen", 2.8),
    "Ter": ("Terbinafine", 10.5), "Tun": ("Tunicamycin", .35), "Wor": ("Wortmannin", 280),
}
# Target functions reported in the original Table I.
YEAST_FUNCTION = {
    "5FU":"nucleotide metabolism","AbA":"sphingolipid metabolism","AmB":"ergosterol metabolism",
    "Ben":"microtubule function","Bro":"glycolysis","Cal":"serine/threonine phosphatase activity",
    "Can":"serine/threonine phosphatase activity","Cis":"DNA","Clo":"metallochaperone activity",
    "Cyc":"translation","Dyc":"ergosterol metabolism","Fen":"ergosterol metabolism",
    "Hal":"ergosterol metabolism","Hyg":"cell-wall metabolism","Lat":"actin",
    "Lit":"inositol and nucleotide metabolism","Met":"nucleotide metabolism","MMS":"DNA",
    "Myr":"sphingolipid metabolism","Pen":"mitochondrial protein function",
    "Qnn":"amino-acid transport","Qmy":"DNA","Rad":"chaperone activity",
    "Rap":"protein kinase activity","Sta":"protein kinase activity","Tac":"phosphatase activity",
    "Ter":"ergosterol metabolism","Tun":"glycosylation","Wor":"lipid kinase activity",
}
# Upper triangle transcribed from Figure 3A, ordered as the printed figure.
FIG3 = "Ter Pen Tac Fen Hal Dyc Lat Sta Ben Cal Rap Tun Bro".split()
FIG3_ROWS = ["SSSSSSS.SS.A", "SSSSSSSS..A", "SS.SS..A.A", ".ASS.SSAA",
             "ASS.S.AA", "SSAS.AA", "AAA..A", "AA..A", "A..A", "A.A", "AA", "A"]
CALL = {}
for i, marks in enumerate(FIG3_ROWS):
    assert len(marks) == len(FIG3) - i - 1
    for partner, mark in zip(FIG3[i+1:], marks):
        CALL[frozenset([FIG3[i], partner])] = {"S":"Synergy", "A":"Antagonism", ".":"Independent"}[mark]
# The two Ben–Tac cells disagree in the published figure (S and unmarked).
CALL.pop(frozenset(["Ben", "Tac"]))
assert list(CALL.values()).count("Synergy") == 31 and list(CALL.values()).count("Antagonism") == 27


def pivot(points):
    wells = defaultdict(list)
    for a, b, response in points:
        wells[float(a), float(b)].append(float(response))
    x, y = (sorted({key[i] for key in wells}) for i in (0, 1))
    assert x[0] == y[0] == 0 and len(wells) == len(x) * len(y)
    return x, y, np.array([[mean(wells[a, b]) for a in x] for b in y])


def record(study, a, b, model, unit, grid, source, location, endpoint, kind, abstract, method, call=None):
    x, y, values = grid
    assert values.shape == (len(y), len(x)) and np.isfinite(values).all()
    assert kind in ("viability", "inhibition") and (kind != "viability" or values[0,0] > 0)
    assert kind != "inhibition" or values.max() > 1.5
    effect = 1 - values / values[0,0] if kind == "viability" else values / 100
    effect = np.clip(effect, -.2, 1)
    row, col = effect[0:1,1:], effect[1:,0:1]
    scores = 100 * (effect[1:,1:] - (row + col - row * col))
    score = float(scores.mean())
    label = "Synergy" if score >= 10 else "Antagonism" if score <= -10 else "Within ±10 points"
    slug = re.sub(r"[^a-z0-9]+", "-", f"{study}-{a}-{b}-{model}-{location}".lower()).strip("-")
    assert slug not in records
    def dose(v):
        return np.format_float_positional(float(v), precision=12, trim="-")
    with (OUT / "matrices" / f"{slug}.csv").open("w") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow([""] + [dose(v) + unit for v in x])
        for v, r in zip(y, values):
            writer.writerow([dose(v) + unit, *r])
    lo = np.unravel_index(scores.argmin(), scores.shape)
    hi = np.unravel_index(scores.argmax(), scores.shape)
    records[slug] = dict(id=slug, study=study, paper=PAPERS[study], a=a,b=b, model=model, unit=unit,
        source=SOURCES[source][0], sha256=SOURCES[source][1], location=location, endpoint=endpoint,
        kind=kind, abstract=abstract, method=method, paper_call=call, score=score, label=label,
        rows=len(y), cols=len(x), low=[float(scores[lo]), x[lo[1]+1], y[lo[0]+1]],
        high=[float(scores[hi]), x[hi[1]+1], y[hi[0]+1]])


def yeast(files):
    checks = defaultdict(list)
    for r in csv.DictReader(files["cokoldata.csv"].open()):
        checks[r["Experiment"]].append((r["Conc1"], r["Conc2"], r["Act"]))
    verified = 0
    with zipfile.ZipFile(files["cokol-original.zip"]) as archive:
        for member in sorted(archive.namelist()):
            if not re.fullmatch(r"Dataset/\w+-\w+\.txt", member):
                continue
            a,b = Path(member).stem.split("-")
            if a == b:
                continue
            raw = np.loadtxt(archive.open(member))
            assert raw.shape == (96,64)
            growth = raw[10:].sum(axis=0).reshape(8,8).round(8)
            if a+b in checks:
                np.testing.assert_allclose(growth, pivot(checks[a+b])[2], atol=.0001)
                verified += 1
            # The second drug varies fastest in the flattened file. The ten BRAID
            # examples above preserve file order. Figure S1 establishes named axes.
            growth = growth.T
            drug_a,max_a = YEAST[a]
            drug_b,max_b = YEAST[b]
            call = CALL.get(frozenset([a,b]))
            context = f"Cokol and colleagues tested how {drug_b.lower()} changes the growth response to {drug_a.lower()} in budding yeast."
            if a in YEAST_FUNCTION and b in YEAST_FUNCTION:
                if YEAST_FUNCTION[a] == YEAST_FUNCTION[b]:
                    context += f" Table I links both agents to {YEAST_FUNCTION[a]}, providing a test of how drugs acting on the same process interact."
                else:
                    context += f" The paper links {drug_a} to {YEAST_FUNCTION[a]} and {drug_b} to {YEAST_FUNCTION[b]}."
            if call:
                context += f" Their Loewe-based analysis classified this pair as {dict(Synergy='synergistic',Antagonism='antagonistic',Independent='independent')[call]} in Figure 3A."
            elif a not in YEAST_FUNCTION or b not in YEAST_FUNCTION:
                context += " This pair belongs to the screen that compared genetic target relationships with observed drug interactions."
            record("cokol",drug_a,drug_b,"S. cerevisiae BY4741","µg/mL",
                   (np.linspace(0,max_a,8),np.linspace(0,max_b,8),growth),"cokol-original.zip",member,
                   "Integrated yeast growth (sum of OD595 readings)","viability",context,
                   "Summed measurements 11–96 at each dose. Transposed the raw 8 × 8 blocks to match the named axes in Supplementary Figure 1. Table I gives the maximum dose on each linear axis. The zero-dose growth sets the viability reference.",call)
    assert verified == 10


def decrease(files):
    for file in ("breast","validation"):
        with files[file].open("rb") as f:
            sheet = openpyxl.load_workbook(f,read_only=True,data_only=True).active
            sheet.reset_dimensions()
            rows = sheet.iter_rows(max_col=8,values_only=True)
            keys = next(rows)
            groups = defaultdict(list)
            for row in rows:
                r = dict(zip(keys,row))
                groups[r["PairIndex"],r["Drug1"],r["Drug2"],r["Cell"],r["ConcUnit"]].append((r["Conc1"],r["Conc2"],r["Response"]))
            assert len(groups) == (192 if file=="breast" else 18)
            for (block,a,b,cell,unit),points in groups.items():
                assert len(points)==64 and unit=="nM"
                context = ("The breast-cell screen measured responses to the same partner drugs across different cellular backgrounds."
                           if file=="breast" else "This independent validation panel tested how well a few measured doses captured the full interaction surface.")
                if file=="breast":
                    target = {"Dactolisib":"PI3K/mTOR", "Trametinib":"MEK1/2"}[b]
                    context = f"This breast-cell experiment asks how {a} changes the response to {target} inhibition by {b}."
                kind = "viability" if file=="breast" else "inhibition"
                record("ianevski",a,b,cell,unit,pivot(points),file,f"{file} PairIndex {block}",f"72-hour CellTiter-Glo {kind} (%)",kind,
                       f"{context} The {cell} grid shows where {a} and {b} change the response relative to each drug alone.",
                       "Original workbook Response values reshaped by concentration. " + ("The app divides by the untreated well before scoring." if kind=="viability" else "Percent inhibition is divided by 100 for scoring."))


def synergyfinder(files):
    for key in ("mathews","ONEIL"):
        name = key+"_screening_data.rda"
        code = 'options(digits=17); d <- get(load(commandArgs(TRUE)[1])); write.csv(d, row.names=FALSE)'
        rows = csv.DictReader(io.StringIO(subprocess.check_output(["Rscript","-e",code,str(files[name])],text=True)))
        groups = defaultdict(list)
        for r in rows:
            if key == "mathews":
                a,b,cell,unit = r["drug_col"].capitalize(),r["drug_row"].capitalize(),"TMD8",r["conc_c_unit"]
                x,y = r["conc_c"],r["conc_r"]
                assert unit == r["conc_r_unit"]
            else:
                a,b,cell,unit = r["drug1"],r["drug2"],r["cell_line_name"],r["conc_unit"]
                x,y = r["conc1"],r["conc2"]
            groups[r["block_id"],a,b,cell,unit].append((x,y,r["response"]))
        for (block,a,b,cell,unit),points in groups.items():
            mathews = key=="mathews"
            context = (f"This lymphoma screen tested partners for ibrutinib, a BTK inhibitor. The {b.lower()} matrix shows whether the second drug adds to BTK inhibition across the TMD8 dose range."
                       if mathews else f"The Merck screen tested whether interactions depend on both dose and cellular background. The four measurements per dose pair for {a} and {b} in {cell} give a replicated example.")
            record(key.lower(),a,b,cell,unit,pivot(points),name,"block "+block,
                   "Cell viability (%)" if mathews else "Mean inhibition (%)","viability" if mathews else "inhibition",context,
                   "Measured TMD8 viability values from the SynergyFinder example release." if mathews else "Arithmetic mean of four SynergyFinder release values at each coordinate. The linked file preserves individual measurements.")


def ewing(files):
    rows = list(csv.DictReader(files["es1data.csv"].open()))
    for a,b in sorted({(r["Sample1"],r["Sample2"]) for r in rows if "DMSO" not in (r["Sample1"],r["Sample2"])}):
        points = [(float(r["Conc1"])*1e9,float(r["Conc2"])*1e9,100*10**float(r["Act"])) for r in rows
                  if r["Sample1"] in (a,"DMSO") and r["Sample2"] in (b,"DMSO")]
        context = (f"The ES1 assay tests whether {b} increases sensitivity to the PARP inhibitor {a} in Ewing sarcoma cells."
                   if a!="Temozolomide" else "This two-chemotherapy grid gives a comparator for the PARP inhibitor combinations tested in the same Ewing sarcoma model.")
        record("stewart",a,b,"ES1","nM",pivot(points),"es1data.csv",f"{a} × {b}","Mean relative cell survival (%)","viability",context,
               "Converted each log10 relative survival to 100 × 10^Act before averaging at each dose. Matched single-drug and vehicle measurements come from the same release. Converted molar concentrations to nM.")


def chemgrid(files):
    """Release only the 26 selected growth matrices. S9 is a pair register, not a plate map."""
    source = ROOT / "catalogue/chemgrid.json"
    assert hashlib.sha256(source.read_bytes()).hexdigest() == "d7383b95a3f8bf89b7def267808aecf275d2082d130a44e575c8c54f2f12ca2d"
    selection = json.loads(source.read_text())
    sheet = openpyxl.load_workbook(files["wildenhain.xlsx"], read_only=True, data_only=True)
    table = list(sheet["All checkerboards performed"].values)
    assert len(selection) == len({frozenset((d["a"], d["b"])) for d in selection}) == 26
    for rank, d in enumerate(selection, 1):
        a, b, hours = d["a"], d["b"], d["time"]
        row = table[d["s9_row"] - 1]
        assert list(row[:2]) == d["s9_pair"] and row[7] == d["s9_strain"]
        assert row[5] == hours or (a == "BTB07186" and row[5] == 18 and hours == 24)
        ident = d["archive_id"]
        slug = re.sub(r"[^a-z0-9]+", "-", f"wildenhain-{a}-{b}-{ident}".lower())
        z = np.array(d["growth"])
        assert slug not in records and z.shape == (8, 8) and np.isfinite(z).all()
        # Keep physical well order. A/B order in S9 alone cannot establish the axes.
        columns = [f"C{i}" for i in range(1, 9)]
        rows = [f"R{i}" for i in range(1, 9)]
        axes = "Which compound runs along each axis, the dose direction and concentrations remain unverified. R and C identify original rows and columns."
        if ident in {"DRM_0328", "DRM_0333"}:
            doses = ["DMSO", "0.05", "0.158", "0.5", "1.58", "5", "15.8", "50"]
            columns = rows = [doses[0]] + [v + "µM" for v in doses[1:]]
            axes = ("All 64 wells match the original workbook. Both axes increase from DMSO to 50 µM. "
                    "The worksheet uses conflicting compound labels from another plate, so the compound assigned to each axis is unconfirmed.")
        elif ident in {"DRM_0384", "DRM_0386", "DRM_0391"}:
            axes = (f"The archive filename identifies {b} on columns (X) and {a} on rows (Y). "
                    "Dose direction and concentrations are unverified. R and C identify original rows and columns.")
        elif ident in {"DRM_0192", "DRM_0012"}:
            axes = (f"The archive filename identifies {a} on columns (X) and {b} on rows (Y). "
                    "Dose direction and concentrations are unverified. R and C identify original rows and columns.")
        elif ident == "DRM_0290":
            axes = "The filename marks both compounds as X. Compound assignment, direction and concentrations are unresolved."
        elif ident == "DRM_0117":
            axes = ("Growth rises toward the last corner. The control location, compound axes and concentrations are unresolved. "
                    "The original order is retained.")
        with (OUT / "matrices" / f"{slug}.csv").open("w") as f:
            w = csv.writer(f, lineterminator="\n")
            w.writerow([""] + columns)
            for label, values in zip(rows, z):
                w.writerow([label, *values])
        strain = dict(pdr="pdr", wt="wild type")[row[7]]
        if row[5] != hours:
            strain = "strain unconfirmed"
        model = f"S. cerevisiae · {strain} · {hours} h"
        context = (f"This {hours}-hour yeast screen measured growth across 64 combinations of {a} and {b}. "
                   f"It ranks {rank} of {len(selection)} by surface smoothness among the selected distinct ChemGRID pairs.")
        date = d["date"]
        detail = (f"ChemGRID archive {ident}, {date}. The growth readings come from the authors’ archive. "
                  f"Supplementary Table S9 lists the pair at {row[5]} h.")
        if row[5] != hours:
            detail += f" This {hours} h time point is an additional archive measurement."
        if ident == "DRM_0217":
            detail += " The date is from S9."
        if ident == "DRM_0052":
            detail += " The time comes from the verification register and S9."
        if ident in {"DRM_0384","DRM_0386","DRM_0391","DRM_0045","DRM_0052","DRM_0042","DRM_0012"}:
            detail += " The archive filename and S9 differ in day/month order. The archive date is shown."
        records[slug] = dict(id=slug, study="wildenhain", paper=PAPERS["wildenhain"],
            a=a, b=b, model=model, unit="", kind="growth", rows=8, cols=8, axes=axes,
            source=SOURCES["wildenhain.xlsx"][0], sha256=SOURCES["wildenhain.xlsx"][1],
            location=f'All checkerboards performed, row {d["s9_row"]}', archive_id=ident,
            filename=d["file"], endpoint="Measured growth", abstract=context, method=detail,
            paper_call=None, score=None, label="Growth only", low=None, high=None)
    sheet.close()


if __name__ == "__main__":
    cache = Path(sys.argv[1])
    cache.mkdir(parents=True,exist_ok=True)
    files = {}
    for name,(url,digest) in SOURCES.items():
        path = cache / ("cbr-"+name)
        if not path.exists():
            request = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0 CheckerBoardR"})
            with urllib.request.urlopen(request, timeout=60) as response:
                path.write_bytes(response.read())
        if hashlib.sha256(path.read_bytes()).hexdigest()!=digest:
            raise ValueError(f"Source checksum mismatch for {name}")
        files[name] = path
    records = {}
    (OUT/"matrices").mkdir(parents=True,exist_ok=True)
    yeast(files)
    decrease(files)
    synergyfinder(files)
    ewing(files)
    assert len(records)==396
    chemgrid(files)
    assert len(records)==422
    (OUT/"records.json").write_text(json.dumps(list(records.values()),ensure_ascii=False,indent=1)+"\n")
