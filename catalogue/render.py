"""Render crawlable HTML from the extracted catalogue and update its sitemap."""
import csv
from html import escape
import json
from pathlib import Path
from xml.etree import ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT/"www/catalogue"
BASE = "https://checkerboardr.chemgrid.org/catalogue/"
RECORDS = json.loads((OUT/"records.json").read_text())
METHOD = ("Catalogue Bliss is observed inhibition minus the independent expectation A + B − A×B, "
          "averaged over wells with both drugs present, in percentage points. A and B are the measured single-agent "
          "inhibition fractions. CheckerBoardR limits inhibition to −20% through 100% for scoring. "
          "Means ≥ +10 and ≤ −10 flag synergy and antagonism for browsing. These descriptive cutoffs do not test statistical significance. "
          "A mean near zero can hide effects at individual doses. The app also reports a whole-grid mean including the single-agent axes.")
def link(url,title,css=""):
    return f'<a class="{css}" href="{escape(url,quote=True)}">{escape(title)}</a>'
def page(filename,title,description,body):
    (OUT/filename).write_text(f'''<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>{escape(title)} · CheckerBoardR</title><meta name="description" content="{escape(description,quote=True)}">
<link rel="canonical" href="{BASE}{filename}"><link rel="stylesheet" href="style.css"></head>
<body><header><nav aria-label="Primary">{link("../","CheckerBoardR")}<span>/</span>{link("index.html","Published checkerboards")}</nav></header>
<main>{body}</main><footer>{link("index.html","Catalogue")} · {link("../","CheckerBoardR analysis")}</footer></body></html>''')
def fnum(x):
    return f'{x:.6g}'
def matrix(r):
    rows=list(csv.reader((OUT/"matrices"/(r["id"]+".csv")).open()))
    ctrl=float(rows[1][1])
    header="".join(f'<th scope="col">{escape(v.removesuffix(r["unit"]))}</th>' for v in rows[0][1:])
    lines=[]
    for dose,*values in rows[1:]:
        cells=[]
        for val in values:
            v=float(val)
            inh=(1-v/ctrl) if r["kind"]=="viability" else v/100
            alpha=.06+.43*max(0,min(1,inh))
            cells.append(f'<td style="background:rgba(0,139,133,{alpha:.3f})" title="{escape(val)}">{fnum(v)}</td>')
        lines.append(f'<tr><th scope="row">{escape(dose.removesuffix(r["unit"]))}</th>{"".join(cells)}</tr>')
    return f'<div class="scroll"><table class="plate"><caption>{escape(r["endpoint"])} · {escape(r["b"])} down, {escape(r["a"])} across ({escape(r["unit"])})</caption><thead><tr><th scope="col">Dose</th>{header}</tr></thead><tbody>{"".join(lines)}</tbody></table></div>'
def details(r):
    a,b,model=map(escape,(r["a"],r["b"],r["model"]))
    title=f'{r["a"]} × {r["b"]} in {r["model"]}'
    author,paper,doi=r["paper"]
    high,xh,yh=r["high"]; low,xl,yl=r["low"]
    paper_result = f'<p><b>Published interaction</b> · {escape(r["paper_call"])} (Cokol et al., Figure 3A, Loewe-based classification).</p>' if r["paper_call"] else ""
    if r["study"]=="cokol" and {r["a"],r["b"]}=={"Benomyl","Tacrolimus"}:
        paper_result="<p>Figure 3A gives different marks in the reciprocal positions for this pair, so the catalogue leaves its published classification open.</p>"
    secondary = (" · "+link("https://doi.org/10.1038/srep25523","Twarog et al. (2016), BRAID reanalysis and data release")) if r["study"]=="stewart" else ""
    unit=escape(r["unit"])
    body=f'''<p class="eyebrow">{escape(author)} · {model}</p><h1>{a} × {b}</h1>
<p class="lede">{escape(r["abstract"])}</p>
<div class="actions">{link("../?example="+r["id"],"Open in CheckerBoardR","button")} {link("matrices/"+r["id"]+".csv","Download matrix CSV")}</div>
<h2>Interaction across doses</h2>{paper_result}
<p><b>Catalogue Bliss · {escape(r["label"])}</b> ({r["score"]:+.1f} percentage points). Across the tested combinations, the lowest deviation was {low:+.1f} points at {fnum(xl)} {unit} {a} and {fnum(yl)} {unit} {b}. The highest was {high:+.1f} points at {fnum(xh)} {unit} {a} and {fnum(yh)} {unit} {b}.</p>
<details><summary>How the catalogue scores a matrix</summary><p>{escape(METHOD)}</p></details>
<h2>Measured response</h2>{matrix(r)}<p class="muted">Darker cells indicate greater inhibition. Values are shown to six significant digits. The CSV retains the extracted precision.</p>
<h2>Source and extraction</h2><p>{escape(r["method"])}</p><p>{escape(author)}. {link("https://doi.org/"+doi,paper)}.{secondary}</p>
<p>{link(r["source"],"Source data file")} · {escape(r["location"])}</p><details><summary>Source file SHA-256</summary><code>{r["sha256"]}</code></details>'''
    page(r["id"]+".html",title,r["abstract"],body)
def select(key,label,values):
    options="".join(f'<option>{escape(x)}</option>' for x in values)
    return f'<label>{label}<select id="{key}"><option value="">All</option>{options}</select></label>'
def catalogue():
    rows=[]
    for r in sorted(RECORDS,key=lambda v:(v["a"].casefold(),v["b"].casefold(),v["model"])):
        paper=r["paper_call"] or ""
        author=r["paper"][0]
        rows.append(f'''<tr data-study="{escape(author)}" data-bliss="{escape(r['label'])}" data-paper="{paper}">
<td>{link(r["id"]+".html",r["a"]+" × "+r["b"])}<small>{escape(author)}</small></td><td>{escape(r["model"])}</td>
<td>{escape(paper) or '—'}</td><td>{r["score"]:+.1f}<small>{escape(r["label"])}</small></td></tr>''')
    featured=[]
    for a,b in [("Latrunculin B","Tacrolimus"),("Rapamycin","Tacrolimus")]:
        r=next(r for r in RECORDS if r["a"]==a and r["b"]==b)
        featured.append(link(r["id"]+".html",f'{r["paper_call"]} · {a} × {b}'))
    studies=sorted({r["paper"][0] for r in RECORDS})
    body=f'''<p class="eyebrow">CheckerBoardR research catalogue</p><h1>Published checkerboards</h1>
<p class="lede">Explore {len(RECORDS)} measured dose-response matrices from {len(studies)} experimental studies. Choose a drug pair to inspect its measurements, read the source paper, or open an editable heatmap.</p>
<p class="examples">From the same yeast study &nbsp; {" &nbsp; / &nbsp; ".join(featured)}</p>
<section aria-label="Search and filters" class="filters"><label>Search <input type="search" id="search" placeholder="Drug, cell line or author"></label>
{select("study","Study",studies)}{select("paper","Published call",["Synergy","Antagonism","Independent"])}{select("bliss","Catalogue Bliss",["Synergy","Antagonism","Within ±10 points"])}</section>
<p id="count" aria-live="polite">{len(RECORDS)} matrices</p><div class="scroll"><table class="results"><thead><tr><th>Drug pair and study</th><th>Model system</th><th>Published call</th><th>Mean Bliss (pp)</th></tr></thead>
<tbody>{"".join(rows)}</tbody></table></div>
<details><summary>Coverage and interpretation</summary><p>Coverage includes all 175 distinct-drug yeast experiments from Cokol’s supplement, the 210 DECREASE matrices, seven ES1 grids from the BRAID release, and two examples each from the Mathews Griner and O’Neil screens supplied by SynergyFinder. Each row represents one drug pair in one model system.</p>
<p>Published calls were transcribed for the unambiguous pairs in Cokol Figure 3A. A dash means a paper-level call has not been assigned here. Numerical Bliss scores are catalogue reanalyses. {escape(METHOD)}</p></details>
<script src="search.js" defer></script>'''
    page("index.html","Published drug combination checkerboards","Search measured drug combination grids by drug, study, model system or interaction and open them in CheckerBoardR.",body)
def sitemap():
    # Preserve the application's other entries when regenerating the catalogue.
    ns="http://www.sitemaps.org/schemas/sitemap/0.9"
    ET.register_namespace("",ns)
    path=ROOT/"www/sitemap.xml"
    doc=ET.parse(path)
    root=doc.getroot()
    for node in list(root):
        if node.findtext(f"{{{ns}}}loc","").startswith(BASE):
            root.remove(node)
    for file in ["index.html"]+[r["id"]+".html" for r in RECORDS]:
        ET.SubElement(ET.SubElement(root,f"{{{ns}}}url"),f"{{{ns}}}loc").text=BASE+file
    ET.indent(doc,space="  ")
    doc.write(path,encoding="utf-8",xml_declaration=True)
for record in RECORDS:
    details(record)
catalogue()
sitemap()
