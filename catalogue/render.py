"""Render crawlable HTML with embedded Bliss SVG heatmaps and Dataset JSON-LD."""
import csv
from html import escape
import json
from math import fsum
from pathlib import Path
from xml.etree import ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / "www/catalogue"
BASE = "https://checkerboardr.chemgrid.org/catalogue/"
OG_IMAGE = "https://checkerboardr.chemgrid.org/checkerboardr-synergy-heatmap.png"
RECORDS = json.loads((OUT / "records.json").read_text())
SMOOTHNESS = (
    "For each row and column, take the absolute difference between the first and last measurement. "
    "Sum these differences, divide by the sum of all absolute steps between adjacent wells, and multiply by 100. "
    "This uses the measured grid before clipping or fitting, including the single-agent axes. "
    "A steep but consistently rising or falling line contributes no penalty. A completely flat grid scores 100 by convention. "
    "The score uses dose order, not dose spacing. Compare similar grids within a study. Small fluctuations on a nearly flat "
    "surface, genuine biological responses and measurement noise can all lower the score. It cannot diagnose pipetting errors."
)
METHOD = (
    "Catalogue Bliss is observed inhibition minus the independent expectation A + B − A×B, "
    "averaged over wells with both drugs present, in percentage points. A and B are the measured single-agent "
    "inhibition fractions. CheckerBoardR limits inhibition to −20% through 100% for scoring. "
    "Means ≥ +10 and ≤ −10 flag synergy and antagonism for browsing. These descriptive cutoffs do not test statistical significance. "
    "A mean near zero can hide effects at individual doses. The app also reports a whole-grid mean including the single-agent axes."
)


def link(url, title, css=""):
    return f'<a class="{css}" href="{escape(url, quote=True)}">{escape(title)}</a>'


def jsonld_tag(obj):
    raw = json.dumps(obj, ensure_ascii=False, separators=(",", ":")).replace("</", "<\\/")
    return f'<script type="application/ld+json">{raw}</script>'


def page(filename, title, description, body, structured_data=None):
    canonical = BASE + filename
    ld = jsonld_tag(structured_data) if structured_data else ""
    search = '<script defer src="search.js?v=4"></script>' if filename == "index.html" else ""
    (OUT / filename).write_text(
        f'''<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>{escape(title)} · CheckerBoardR</title><meta name="description" content="{escape(description, quote=True)}">
<meta name="robots" content="index, follow, max-image-preview:large">
<link rel="canonical" href="{canonical}">
<meta property="og:type" content="website"><meta property="og:site_name" content="CheckerBoardR">
<meta property="og:title" content="{escape(title, quote=True)} · CheckerBoardR">
<meta property="og:description" content="{escape(description, quote=True)}">
<meta property="og:url" content="{canonical}"><meta property="og:image" content="{OG_IMAGE}">
<meta name="twitter:card" content="summary_large_image">
{search}<script defer src="../checkerboard-analytics.js?v=1"></script>
<link rel="stylesheet" href="style.css?v=2">{ld}</head>
<body><header><nav aria-label="Primary">{link("../", "CheckerBoardR")}<span>/</span>{link("index.html", "Published checkerboards")}<span>/</span>{link("../fici-calculator.html", "FICI calculator")}</nav></header>
<main>{body}</main><footer>{link("index.html", "Catalogue")} · {link("../", "CheckerBoardR analysis")} · {link("../fici-calculator.html", "Instant FICI calculator")} · {link("../checkerboard-synergy-guide.html", "Synergy guide")}</footer></body></html>''',
        encoding="utf-8",
    )


def fnum(x):
    return f"{x:.6g}"


def _lerp_rgb(c1, c2, t):
    t = max(0.0, min(1.0, t))
    return tuple(round(a + (b - a) * t) for a, b in zip(c1, c2))


def _bliss_color(score, vmax):
    # Nature-preset diverging scale: royal blue (#2563eb) -> white (#ffffff) -> rose (#e11d48)
    ratio = max(-1.0, min(1.0, score / vmax)) if vmax > 0 else 0.0
    if ratio >= 0:
        r, g, b = _lerp_rgb((255, 255, 255), (225, 29, 72), ratio)
    else:
        r, g, b = _lerp_rgb((255, 255, 255), (37, 99, 235), -ratio)
    text_color = "#ffffff" if abs(ratio) > 0.58 else "#0f172a"
    return f"rgb({r},{g},{b})", text_color


def _load_matrix_data(r):
    rows = list(csv.reader((OUT / "matrices" / (r["id"] + ".csv")).open(encoding="utf-8")))
    doses_a = [v.removesuffix(r["unit"]) for v in rows[0][1:]]
    doses_b = [row[0].removesuffix(r["unit"]) for row in rows[1:]]
    vals = [[float(v) for v in row[1:]] for row in rows[1:]]
    if r["kind"] == "growth":
        return doses_a, doses_b, vals, None, None
    ctrl = vals[0][0]
    inh = []
    for row in vals:
        if r["kind"] == "viability":
            inh_row = [max(-0.2, min(1.0, 1.0 - v / ctrl)) for v in row]
        else:
            inh_row = [max(-0.2, min(1.0, v / 100.0)) for v in row]
        inh.append(inh_row)
    nr, nc = len(inh), len(inh[0])
    bliss = []
    for i in range(nr):
        b_row = []
        for j in range(nc):
            if i == 0 or j == 0:
                b_row.append(0.0)
            else:
                ia, ib = inh[0][j], inh[i][0]
                expected = ia + ib - ia * ib
                b_row.append((inh[i][j] - expected) * 100.0)
        bliss.append(b_row)
    return doses_a, doses_b, vals, inh, bliss


def _short_dose(label):
    try:
        v = float(label)
        return "0" if v == 0 else f"{v:.3g}"
    except ValueError:
        return label[:8]


def bliss_svg(r, doses_a, doses_b, bliss):
    nr, nc = len(bliss), len(bliss[0])
    flat_abs = [abs(v) for row in bliss for v in row]
    vmax = max(max(flat_abs, default=10.0), 15.0)
    cell_w = 50 if nc <= 8 else max(34, int(420 / nc))
    cell_h = 34 if nr <= 8 else max(26, int(290 / nr))
    pad_l, pad_t, pad_r, pad_b = 86, 30, 22, 68
    grid_w = nc * cell_w
    grid_h = nr * cell_h
    w = pad_l + grid_w + pad_r
    h = pad_t + grid_h + pad_b

    short_a = [_short_dose(d) for d in doses_a]
    short_b = [_short_dose(d) for d in doses_b]

    parts = [
        f'<figure class="heatmap-figure"><svg class="bliss-svg" viewBox="0 0 {w} {h}" width="{w}" height="{h}" role="img" aria-label="Bliss synergy heatmap for {escape(r["a"])} and {escape(r["b"])} in {escape(r["model"])}">',
        f'<rect width="{w}" height="{h}" rx="8" fill="#ffffff"/>',
        f'<text x="{pad_l + grid_w / 2:.1f}" y="19" text-anchor="middle" font-size="13" font-weight="700" fill="#103645">Bliss synergy deviation (percentage points)</text>',
    ]
    for i in range(nr):
        # Display highest concentration at top (standard pharmacology heatmap orientation)
        disp_row = nr - 1 - i
        y = pad_t + disp_row * cell_h
        parts.append(
            f'<text x="{pad_l - 8}" y="{y + cell_h / 2 + 4:.1f}" text-anchor="end" font-size="11" fill="#334155">{escape(short_b[i])}</text>'
        )
        for j in range(nc):
            x = pad_l + j * cell_w
            val = bliss[i][j]
            fill, txt = _bliss_color(val, vmax)
            label = "0" if (i == 0 or j == 0) else f"{val:+.0f}"
            parts.append(
                f'<rect x="{x}" y="{y}" width="{cell_w}" height="{cell_h}" fill="{fill}" stroke="#e2e8f0" stroke-width="1"><title>{escape(r["a"])} {escape(short_a[j])} {escape(r["unit"])}, {escape(r["b"])} {escape(short_b[i])} {escape(r["unit"])}: {val:+.1f} pp</title></rect>'
            )
            parts.append(
                f'<text x="{x + cell_w / 2:.1f}" y="{y + cell_h / 2 + 4:.1f}" text-anchor="middle" font-size="11" font-weight="600" fill="{txt}">{label}</text>'
            )
    for j in range(nc):
        x = pad_l + j * cell_w + cell_w / 2
        parts.append(
            f'<text x="{x:.1f}" y="{pad_t + grid_h + 16}" text-anchor="middle" font-size="11" fill="#334155">{escape(short_a[j])}</text>'
        )
    parts.append(
        f'<text x="{pad_l + grid_w / 2:.1f}" y="{pad_t + grid_h + 34}" text-anchor="middle" font-size="12" font-weight="700" fill="#103645">{escape(r["a"])} ({escape(r["unit"])})</text>'
    )
    parts.append(
        f'<text x="16" y="{pad_t + grid_h / 2:.1f}" text-anchor="middle" font-size="12" font-weight="700" fill="#103645" transform="rotate(-90 16 {pad_t + grid_h / 2:.1f})">{escape(r["b"])} ({escape(r["unit"])})</text>'
    )
    # Compact legend bar at bottom
    leg_y = pad_t + grid_h + 46
    leg_w = min(220, grid_w)
    leg_x = pad_l + (grid_w - leg_w) / 2
    grad_id = "bg"
    parts.append(
        f'<defs><linearGradient id="{grad_id}" x1="0%" x2="100%"><stop offset="0%" stop-color="#2563eb"/><stop offset="50%" stop-color="#ffffff"/><stop offset="100%" stop-color="#e11d48"/></linearGradient></defs>'
    )
    parts.append(f'<rect x="{leg_x:.1f}" y="{leg_y}" width="{leg_w}" height="10" rx="3" fill="url(#{grad_id})" stroke="#cbd5e1"/>')
    parts.append(f'<text x="{leg_x - 6:.1f}" y="{leg_y + 9}" text-anchor="end" font-size="10.5" fill="#2563eb" font-weight="600">−{vmax:.0f} Antagonism</text>')
    parts.append(f'<text x="{leg_x + leg_w + 6:.1f}" y="{leg_y + 9}" text-anchor="start" font-size="10.5" fill="#e11d48" font-weight="600">+{vmax:.0f} Synergy</text>')
    parts.append(
        f'</svg><figcaption class="muted">Pre-rendered Bliss interaction surface (blue = antagonism, white = additive, rose = synergy). Open in CheckerBoardR for interactive 3D Plotly, Loewe, ZIP, HSA, Consensus, FICI, and vector exports.</figcaption></figure>'
    )
    return "".join(parts)


def matrix(r, doses_a, doses_b, vals, inh, highlight):
    header = "".join(f'<th scope="col">{escape(v)}</th>' for v in doses_a)
    lines = []
    for i, (dose_b, row_vals, row_inh) in enumerate(zip(doses_b, vals, inh)):
        cells = []
        for j, (v, h_val) in enumerate(zip(row_vals, row_inh)):
            alpha = 0.06 + 0.43 * max(0.0, min(1.0, h_val))
            mark = ' id="largest-reversal" aria-describedby="reversal-note"' if highlight == (i, j) else ""
            cells.append(f'<td{mark} style="background:rgba(0,139,133,{alpha:.3f})" title="{escape(str(v))}">{fnum(v)}</td>')
        lines.append(f'<tr><th scope="row">{escape(dose_b)}</th>{"".join(cells)}</tr>')
    cap_id = "measured-plate-caption"
    caption = "Measured growth · original plate order" if r["kind"] == "growth" else (
        f'{escape(r["endpoint"])} · {escape(r["b"])} down, {escape(r["a"])} across ({escape(r["unit"])})')
    corner = "Well" if r["kind"] == "growth" else "Dose"
    return (
        f'<div class="scroll table-wrapper" tabindex="0" role="region" aria-labelledby="{cap_id}">'
        f'<table class="plate"><caption id="{cap_id}">{caption}</caption>'
        f'<thead><tr><th scope="col">{corner}</th>{header}</tr></thead><tbody>{"".join(lines)}</tbody></table></div>'
    )


def surface_smoothness(values):
    """Return the percentage of total variation retained end to end, and the
    largest excursion beyond both neighbours in the original assay units."""
    changes, steps = [], []
    peak, well, direction = 0.0, None, None
    for axis, lines in (("row", values), ("column", zip(*values))):
        for line_number, line in enumerate(lines):
            changes.append(abs(line[-1] - line[0]))
            steps.extend(abs(b - a) for a, b in zip(line, line[1:]))
            for k in range(1, len(line) - 1):
                a, b, c = line[k-1:k+2]
                low, high = sorted((a, c))
                excursion = b - min(high, max(low, b))
                if abs(excursion) > abs(peak):
                    peak, direction = excursion, axis
                    well = (line_number, k) if axis == "row" else (k, line_number)
    total = fsum(steps)
    score = min(100.0, 100 * fsum(changes) / total) if total else 100.0
    return score, well, peak, direction


def growth_page(r):
    x, y, z, _, _ = _load_matrix_data(r)
    surface, well, _, _ = surface_smoothness(z)
    title = f'{r["a"]} × {r["b"]} in {r["model"]}'
    author, paper, doi = r["paper"]
    body = f'''<p class="eyebrow">{escape(author)} · {escape(r["model"])}</p>
<h1>{escape(r["a"])} × {escape(r["b"])}</h1>
<p class="lede">{escape(r["abstract"])}</p>
<div class="actions">{link("../?example=" + r["id"], "Open in CheckerBoardR", "button")} {link("matrices/" + r["id"] + ".csv", "Download matrix CSV")}</div>
<h2>Growth in original well order</h2>
<p id="reversal-note"><b>Surface smoothness {surface:.2f} / 100</b> · {escape(r["axes"])} Interaction scores are withheld until the dose map is confirmed.</p>
{matrix(r, x, y, z, z, well)}
<p class="muted">Darker cells show higher measured growth. The outlined well marks the largest local reversal.</p>
<details><summary>How surface smoothness is calculated</summary><p>{escape(SMOOTHNESS)}</p></details>
<h2>Archive and study</h2><p>{escape(r["method"])}</p>
<p>Growth file · <code>{escape(r["filename"])}</code></p>
<p>{link(r["source"], "ChemGRID Supplementary Table S9")} · {escape(r["location"])}</p>
<p>Wildenhain et al. (2015). {link("https://doi.org/" + doi, paper)}.</p>
<p>Related data descriptor · {link("https://doi.org/10.1038/sdata.2016.95", "Wildenhain et al., Scientific Data (2016)")}.</p>
<p>{link("index.html?search=chemgrid&sort=surface&dir=desc", "Browse the 26 ChemGRID pairs by smoothness")}</p>'''
    page(r["id"] + ".html", title, r["abstract"], body, structured_data={
        "@context": "https://schema.org", "@type": "Dataset", "name": title,
        "description": r["abstract"] + " " + r["axes"], "identifier": r["archive_id"],
        "url": BASE + r["id"] + ".html", "citation": "https://doi.org/" + doi,
        "variableMeasured": r["endpoint"], "distribution": {"@type": "DataDownload",
            "encodingFormat": "text/csv", "contentUrl": BASE + "matrices/" + r["id"] + ".csv"}})


def details(r):
    if r["kind"] == "growth":
        return growth_page(r)
    a, b, model = map(escape, (r["a"], r["b"], r["model"]))
    title = f'{r["a"]} × {r["b"]} in {r["model"]}'
    author, paper, doi = r["paper"]
    high, xh, yh = r["high"]
    low, xl, yl = r["low"]
    paper_result = (
        f'<p><b>Published interaction</b> · {escape(r["paper_call"])} (Cokol et al., Figure 3A, Loewe-based classification).</p>'
        if r["paper_call"]
        else ""
    )
    if r["study"] == "cokol" and {r["a"], r["b"]} == {"Benomyl", "Tacrolimus"}:
        paper_result = "<p>Figure 3A gives different marks in the reciprocal positions for this pair, so the catalogue leaves its published classification open.</p>"
    secondary = (
        " · " + link("https://doi.org/10.1038/srep25523", "Twarog et al. (2016), BRAID reanalysis and data release")
        if r["study"] == "stewart"
        else ""
    )
    if r["study"] == "cokol":
        secondary = " · " + link(r["source"].replace("s1.zip", "s2.pdf"), "Supplementary Figure 1 (labelled axes)")
    unit = escape(r["unit"])
    doses_a, doses_b, vals, inh, bliss = _load_matrix_data(r)
    svg_html = bliss_svg(r, doses_a, doses_b, bliss)
    surface, well, peak, direction = surface_smoothness(vals)
    table_html = matrix(r, doses_a, doses_b, vals, inh, well)
    note = "No measured well reverses direction between its two neighbours."
    if well is not None:
        i, j = well
        size = abs(peak) * 100 / vals[0][0] if r["kind"] == "viability" else abs(peak)
        note = (f'The outlined well at {a} {escape(doses_a[j])} {unit} and {b} {escape(doses_b[i])} {unit} '
                f'has the largest local {"spike" if peak > 0 else "dip"} in the measured response. '
                f'It lies {size:.3g} percentage points {"above" if peak > 0 else "below"} the range of its two '
                f'immediate {direction} neighbours' + (" after normalization to the untreated control." if r["kind"] == "viability" else "."))

    dataset_ld = {
        "@context": "https://schema.org",
        "@type": "Dataset",
        "name": f'{r["a"]} × {r["b"]} checkerboard dose-response matrix ({r["model"]})',
        "description": f'{r["abstract"]} Mean Bliss deviation: {r["score"]:+.1f} percentage points ({r["label"]}).',
        "url": BASE + r["id"] + ".html",
        "identifier": r["id"],
        "isAccessibleForFree": True,
        "creator": {"@type": "Organization", "name": author},
        "citation": f"https://doi.org/{doi}",
        "measurementTechnique": f'Checkerboard dose-response assay ({r["rows"]}×{r["cols"]}, {r["endpoint"]})',
        "variableMeasured": [
            "Bliss independence synergy deviation (percentage points)",
            f'{r["a"]} concentration ({r["unit"]})',
            f'{r["b"]} concentration ({r["unit"]})',
            r["endpoint"],
        ],
        "includedInDataCatalog": {
            "@type": "DataCatalog",
            "name": "CheckerBoardR Published Checkerboards",
            "url": BASE + "index.html",
        },
        "distribution": {
            "@type": "DataDownload",
            "encodingFormat": "text/csv",
            "contentUrl": BASE + "matrices/" + r["id"] + ".csv",
        },
    }

    body = f'''<p class="eyebrow">{escape(author)} · {model}</p><h1>{a} × {b}</h1>
<p class="lede">{escape(r["abstract"])}</p>
<div class="actions">{link("../?example=" + r["id"], "Open in CheckerBoardR", "button")} {link("matrices/" + r["id"] + ".csv", "Download matrix CSV")}</div>
<h2>Interaction across doses</h2>{paper_result}
<p><b>Surface smoothness {surface:.2f} / 100</b> · Higher scores mean fewer or smaller reversals in the measured response. <a href="#measured">Inspect the wells</a></p>
<p><b>Catalogue Bliss · {escape(r["label"])}</b> ({r["score"]:+.1f} percentage points). Across the tested combinations, the lowest deviation was {low:+.1f} points at {fnum(xl)} {unit} {a} and {fnum(yl)} {unit} {b}. The highest was {high:+.1f} points at {fnum(xh)} {unit} {a} and {fnum(yh)} {unit} {b}.</p>
{svg_html}
<details><summary>How the catalogue scores a matrix</summary><p>{escape(METHOD)}</p></details>
<h2 id="measured">Measured response</h2>
<p id="reversal-note">{note}</p>
{table_html}<p class="muted">Darker cells indicate greater inhibition. Values are shown to six significant digits. The CSV retains the extracted precision.</p>
<details><summary>How surface smoothness is calculated</summary><p>{escape(SMOOTHNESS)}</p></details>
<h2>Source and extraction</h2><p>{escape(r["method"])}</p><p>{escape(author)}. {link("https://doi.org/" + doi, paper)}.{secondary}</p>
<p>{link(r["source"], "Source data file")} · {escape(r["location"])}</p><details><summary>Source file SHA-256</summary><code>{r["sha256"]}</code></details>'''
    page(r["id"] + ".html", title, r["abstract"], body, structured_data=dataset_ld)


def select(key, label, values):
    options = "".join(f"<option>{escape(x)}</option>" for x in values)
    return f'<label>{label}<select id="{key}"><option value="">All</option>{options}</select></label>'


def sortable_header(key, label, numeric=False):
    kind = ' data-type="number"' if numeric else ""
    return (f'<th scope="col"><button type="button" data-sort="{key}"{kind}>'
            f'{escape(label)}<span aria-hidden="true"></span></button></th>')


def catalogue():
    headers = "".join([
        sortable_header("pair", "Drug pair"),
        sortable_header("study", "Study"),
        sortable_header("model", "Model system"),
        sortable_header("paper", "Published call"),
        sortable_header("mean", "Mean Bliss (pp)", True),
        sortable_header("surface", "Surface smoothness", True),
    ])
    rows = []
    for r in sorted(RECORDS, key=lambda v: (v["a"].casefold(), v["b"].casefold(), v["model"])):
        paper = r["paper_call"] or ""
        author = r["paper"][0]
        surface, _, _, _ = surface_smoothness(_load_matrix_data(r)[2])
        mean = "" if r["score"] is None else r["score"]
        display = "—" if r["score"] is None else f'{mean:+.1f}'
        rows.append(
            f'''<tr data-study-id="{r['study']}" data-study="{escape(author)}" data-bliss="{escape(r['label'])}" data-paper="{paper}">
<td>{link(r["id"] + ".html", r["a"] + " × " + r["b"])}</td><td>{escape(author)}</td><td>{escape(r["model"])}</td>
<td data-value="{escape(paper)}">{escape(paper) or '—'}</td>
<td class="score" data-value="{mean}">{display}<small>{escape(r["label"])}</small></td>
<td class="score smoothness" data-value="{surface}">{surface:.2f}<span aria-hidden="true" style="--score:{surface:.2f}%"></span></td></tr>'''
        )
    featured = [link("index.html?search=chemgrid&sort=surface&dir=desc", "26 ChemGRID growth grids")]
    for a, b in [("Latrunculin B", "Tacrolimus"), ("Rapamycin", "Tacrolimus")]:
        r = next(r for r in RECORDS if r["a"] == a and r["b"] == b)
        featured.append(link(r["id"] + ".html", f'{r["paper_call"]} · {a} × {b}'))
    studies = sorted({r["paper"][0] for r in RECORDS})

    catalog_ld = {
        "@context": "https://schema.org",
        "@type": "DataCatalog",
        "name": "CheckerBoardR Published Drug Combination Checkerboards",
        "description": f"Searchable catalogue of {len(RECORDS)} measured drug combination checkerboard dose-response matrices including 26 ChemGRID archive grids.",
        "url": BASE + "index.html",
        "isAccessibleForFree": True,
        "publisher": {"@type": "Organization", "name": "ChemGrid", "url": "https://chemgrid.org/"},
    }

    body = f'''<p class="eyebrow">CheckerBoardR research catalogue</p><h1>Published checkerboards</h1>
<p class="lede">Explore {len(RECORDS)} measured dose-response matrices including 26 growth grids from the ChemGRID archive. Inspect the measurements, read the source study or open an editable copy in CheckerBoardR.</p>
<p class="examples">Featured &nbsp; {" &nbsp; / &nbsp; ".join(featured)}</p>
<search aria-label="Search and filter published checkerboards"><section class="filters"><label>Search <input type="search" id="search" placeholder="Drug, cell line or author" autocorrect="off" autocapitalize="none" spellcheck="false"></label>
{select("study", "Study", studies)}{select("paper", "Published call", ["Synergy", "Antagonism", "Independent"])}{select("bliss", "Catalogue Bliss", ["Synergy", "Antagonism", "Within ±10 points", "Growth only"])}</section></search>
<p class="score-note"><b>Surface smoothness (0–100)</b> measures how consistently responses rise or fall along each row and column. Sort low to high to inspect spikes and dips. The score alone cannot identify pipetting errors. <b>Mean Bliss</b> measures interaction in percentage points (pp). Growth-only records have incomplete dose maps and omit interaction scores.</p>
<details class="score-method"><summary>How to read the smoothness score</summary><p>{escape(SMOOTHNESS)}</p></details>
<div class="sort-info"><strong id="count" aria-live="polite">{len(RECORDS)} matrices</strong><span>Select a column heading to sort. Select it again to reverse.</span></div>
<div class="scroll table-wrapper" tabindex="0" role="region" aria-label="Published checkerboards table"><table class="results"><thead><tr>{headers}</tr></thead>
<tbody>{"".join(rows)}</tbody></table></div>
<details><summary>Coverage and interpretation</summary><p>The 26 ChemGRID pairs include the 20 smoothest distinct pairs and six further pairs scoring ≥75 with no local reversal above 15% of the grid range. Each pair is represented by one time point. They retain the original well order. The other 396 grids include all 175 distinct-drug yeast experiments from Cokol’s supplement, the 210 DECREASE matrices, seven ES1 grids from the BRAID release, and two examples each from the Mathews Griner and O’Neil screens supplied by SynergyFinder. Each row represents one drug pair in one model system.</p>
<p>Published calls were transcribed for the unambiguous pairs in Cokol Figure 3A. A dash means a paper-level call has not been assigned here. Numerical Bliss scores are catalogue reanalyses. {escape(METHOD)}</p></details>
'''
    page(
        "index.html",
        "Published drug combination checkerboards",
        "Search 422 measured drug combination grids by drug, study, model system or interaction, view Bliss heatmaps, and open them in CheckerBoardR.",
        body,
        structured_data=catalog_ld,
    )


def sitemap():
    # Preserve the application's other entries when regenerating the catalogue.
    ns = "http://www.sitemaps.org/schemas/sitemap/0.9"
    ET.register_namespace("", ns)
    path = ROOT / "www/sitemap.xml"
    doc = ET.parse(path)
    root = doc.getroot()
    fici_url = "https://checkerboardr.chemgrid.org/fici-calculator.html"
    has_fici = False
    for node in list(root):
        loc = node.findtext(f"{{{ns}}}loc", "")
        if loc.startswith(BASE):
            root.remove(node)
        elif loc == fici_url:
            has_fici = True
    if not has_fici:
        url_el = ET.SubElement(root, f"{{{ns}}}url")
        ET.SubElement(url_el, f"{{{ns}}}loc").text = fici_url
        ET.SubElement(url_el, f"{{{ns}}}changefreq").text = "monthly"
        ET.SubElement(url_el, f"{{{ns}}}priority").text = "0.9"
    for file in ["index.html"] + [r["id"] + ".html" for r in RECORDS]:
        ET.SubElement(ET.SubElement(root, f"{{{ns}}}url"), f"{{{ns}}}loc").text = BASE + file
    ET.indent(doc, space="  ")
    doc.write(path, encoding="utf-8", xml_declaration=True)


if __name__ == "__main__":
    for record in RECORDS:
        details(record)
    catalogue()
    sitemap()
