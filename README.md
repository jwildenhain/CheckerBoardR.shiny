# CheckerBoardR.shiny (v2.2.0)
##### Modernized Shiny Webportal for Multi-Model Drug Combination Synergy & Antagonism Analysis

CheckerBoardR.shiny analyzes drug combinations and performs checkerboard synergy calculations for antibiotic, antifungal, and cancer studies. It supports endpoint-based fractional inhibitory concentration indices (FICI), relative cell viability normalization, percent inhibition mapping, and multiple response-surface models.

Online Portal: https://checkerboardr.chemgrid.org/

**If you use CheckerBoardR in your research, please cite the ChemGRID paper.**

Wildenhain J et al. [Systematic chemical-genetic and chemical-chemical interaction datasets for prediction of compound synergism](https://doi.org/10.1038/sdata.2016.95). *Scientific Data* **3**, 160095 (2016).

For a published checkerboard, also cite the original study linked from its catalogue entry.

Instant FICI Quick Calculator: https://checkerboardr.chemgrid.org/fici-calculator.html

Published Checkerboards Catalogue (422 matrices): https://checkerboardr.chemgrid.org/catalogue/index.html

TyersChem2 development deployment: http://checkerboardr.198.58.117.28.nip.io/

![CheckerBoardR 3D Plotly Synergy Surface](screenshot_3d_plotly.png)
![CheckerBoardR 2D Bliss Synergy Heatmap](www/checkerboardr-synergy-heatmap.png)

## Compare models and export a report

Open **Compare models** after loading a dose-labelled checkerboard. The default panels show Bliss, Loewe and HSA scores with one symmetric colour scale. Each score is 100 times the difference between adjusted inhibition and the model reference, expressed in percentage points (pp). Summary statistics exclude zero-dose controls. The single-plot summary in **Data visualization** still uses fractional units over the full grid.

**Opposite** marks a combination with at least one score above the positive tolerance and one below the negative tolerance among the three models. Scores on the boundaries count as neutral. The default is zero with a numerical noise floor of 0.00000001 pp. **Spread** is the maximum minus minimum score. The table puts conflicts first, then sorts by decreasing spread. These are descriptive flags. Examine boundary-limited Loewe estimates before interpreting a conflict. The 26 coordinate-only archive grids remain growth-only.

Use **Figure builder** to choose two to five score panels, a title, layout, panel size, palette and optional well labels. ZIP and Consensus are available as extra panels. Outlines always refer to the same three-model comparison. X and Y flips and custom axis titles follow **Data visualization**. The signed scale stays fixed in direction. Dense figures thin ticks and omit well text when it would be too small. SVG preserves editable text and vector cells. PDF uses Cairo.

**Offline HTML report** includes the figure, source citation and edit status for published examples, settings, individual input matrices, model summaries, FICI and the full fractional results CSV. Keep the report private when it contains unpublished measurements. It opens without a server or external scripts.

Choose **Preview 3D surfaces and single-agent effects** in Compare models to inspect the extra plots. Every HTML report from Shiny or either MCP tool includes them, even when the preview is closed.

- **3D interaction scores** use the heatmap scale in percentage points. Select Front or Opposite corner to change the viewpoint offline. Each vertex represents one tested well. The colour of each triangle represents its mean vertex value. Dose steps have equal spacing, including for serial dilutions.
- **Single-agent dose responses** use the actual zero-dose row for A and zero-dose column for B. The dashed line marks the chosen FICI endpoint. Expand the table to inspect original and adjusted inhibition, curve predictions and replicate bootstrap limits. The mean absolute deviation compares the displayed curve with the adjusted measurements at tested doses.
- **Observed and expected inhibition** compares the adjusted grid with each selected reference surface in percent. ZIP uses the fitted combination response to calculate its scores. For grids with more than 600 wells the report embeds PNG surfaces to control file size. The complete results remain available in the CSV.

To verify and recreate the results from a saved report, run the following in the matching checkout.

```sh
Rscript --vanilla replay_report.R CheckerBoardR_report.html results.csv figure.svg
```

The third argument is optional and accepts SVG or PDF. Replay checks the calculation file checksum and recomputes the saved CSV before writing results. Use the recorded R version for reproducibility. Replicates are recalculated separately with the saved iteration count and seed. The embedded checksum checks version compatibility only.

### MCP comparison exports

Both stdio tools accept a top-level `figure` object. The output suffix selects a replayable report (`.html`), vector figure (`.svg` or `.pdf`) or plot (`.png`). PNG retains single-plot behaviour unless you request `plot_engine: "comparison"` or supply `figure`. The response includes the three-model summary in `structuredContent.comparison` and per-well values in `wells_pp` for comparison exports. A request to `calculate_synergy_from_csv` can use these arguments.

```json
{
  "input_path": "/absolute/path/antagonism.csv",
  "output_path": "/absolute/path/analysis.html",
  "figure": {
    "models": ["Bliss", "Loewe", "HSA", "ZIP"],
    "columns": 2, "panel_size": 4, "palette": "blue-red",
    "numbers": true, "highlight": true, "tolerance_pp": 1,
    "title": "Interaction scores"
  }
}
```

The same `figure` object works alongside `data_format` and `data_content` in `calculate_synergy_mcp`. For viability, the MCP defaults to the intersection of the zero-dose axes. Override it with one-based `control_row` and `control_col` in CSV arguments or JSON settings. Use `inhibition_percent` for explicitly percentage-based inputs. Both tools validate numeric cells and settings and pass JSON on standard input to a fixed R script running with `--vanilla`. Requested output names are handled separately by Python. Use the stdio server only with trusted local clients that have permission to read input files and write output paths.

## Interpreting the corrected calculations

See the [December 25 correction notice and FAQ](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/News-and-FAQ) for a worked example and a checklist for earlier reports.

The Loewe reference solves the dose-fraction equation using the fitted or interpolated single-agent curves. The solver bounds inhibition between −0.2 and 1. A plateau or response boundary can prevent an exact solution. The matrix export marks these estimates in `Loewe_limited`, including wells limited in any replicate. Recalculate earlier Loewe and Consensus results before using them in a report.

Heatmap inversion reverses the colours. In 3D it reverses the height axis. Scores, intervals and exported measurements retain their original signs. The methods paragraph describes the selected matrix on the fractional scale.

For pasted CSV, TSV or semicolon-separated data, include column doses in the first row and label the corner `conc` or leave it empty when the first column contains row doses. Scientific notation is accepted. MCP CSV imports preserve a separate unit for each axis and reject mixed units within one axis.

## Published checkerboards

The [production catalogue](https://checkerboardr.chemgrid.org/catalogue/index.html) contains 422 dose-response matrices including 26 original ChemGRID growth grids. Search by compound, cell line, author, published interaction, or recalculated Bliss result. Each page links the original paper and source data, describes the assay and extraction, and offers a CSV and a preloaded CheckerBoardR visualization. **Edit measurements** changes a session copy and recalculates the plots.

The [26 ChemGRID pairs](https://checkerboardr.chemgrid.org/catalogue/index.html?search=chemgrid&sort=surface&dir=desc) come from 335 distinct archived 8 × 8 growth grids. The first 20 were ranked by best smoothness per pair. Six further pairs scored at least 75 with no local reversal larger than 15% of the measured range. This is a descriptive selection rule. The selected wells in `catalogue/chemgrid.json` are in original plate order. The linked Supplementary Table S9 identifies pairs and time points. It does not supply per-well doses. The two BTB07186 recordings are additional 24 h readings of pairs listed at 18 h. Two parthenolide workbooks establish both concentration series but have conflicting compound labels. Five filenames identify the row and column compounds without specifying concentrations. CheckerBoardR displays the original growth data and disables interaction models for incomplete maps.

Cokol files list the second compound as the fastest-changing dose. The extractor transposes each raw block to put the first compound on columns, as verified against the labelled time courses in Supplementary Figure 1. Run `python3 tests/catalogue_sources.py /tmp/checkerboardr-sources` after extraction to repeat the coordinate audit with Poppler installed.

The catalogue averages Bliss deviations over the wells where both drugs are present and displays the result in percentage points. The Shiny summary also reports a whole-grid mean on the fraction scale. Published classifications retain the original authors’ reference model.

Select any column heading to sort. Select it again to reverse the order. The [lowest smoothness scores](https://checkerboardr.chemgrid.org/catalogue/index.html?sort=surface&dir=asc) are a starting point for reviewing uneven responses. Each record highlights the largest local spike or dip in the measured grid.

**Surface smoothness** is a descriptive score from 0 to 100. Across every row and column of the original measurements, divide the sum of absolute end-to-end changes by the sum of absolute adjacent changes and multiply by 100. A monotone grid scores 100 regardless of steepness. A completely flat grid also scores 100 by convention. Real biological responses or noise on a nearly flat surface can lower the score. Compare similar grids and check the source measurements before inferring a pipetting problem.

To reproduce the checked-in pages, run these from the application root with Python 3.9+, NumPy, openpyxl and Rscript installed. The extractor verifies source-file hashes before processing.

```sh
python3 catalogue/extract.py /tmp/checkerboardr-sources
python3 catalogue/render.py
Rscript tests/catalogue_data.R
```

## MCP usage

Production CheckerBoardR sends counters for its two stdio tools to the shared ChemGrid GA4 property. Use `app_name=checkerboardr` and `interface=mcp`. Standalone installations do not send analytics unless a local relay is installed. [Setup and opt-out](INSTALL.md#optional-production-mcp-analytics).

| Event | Count |
|---|---|
| `mcp_usage_start` | Each supported tool call, including invalid requests |
| `mcp_usage_complete` | Successful analysis with output written |
| `mcp_usage_failed` | Failed call, grouped by validation, calculation, timeout, I/O or other cause |
| `mcp_usage_file` | One generated PNG, SVG, PDF or offline HTML report per success |

The Monday report estimates clients using Total users on starts. A shared launcher may represent several people. Count files by output format. Count reference models and selected comparison panels on completions. For mean processing time, divide summed `duration_ms` by the event count for the same outcome. Use `usage_source=production` to separate normal traffic from `verification`. Discovery, unknown tools and reading an offline report do not count. Delivery is best effort. A missing event can indicate interrupted work or dropped analytics.

Only fixed tool, format, model, engine, source and outcome categories, timing and a pseudonymous client ID are sent. The relay never receives matrices, compound names, file paths, figure titles, results or error messages. The Python tool and R calculation do not need Analytics credentials.

## Website analytics

CheckerBoardR loads [one site-specific tracker](www/checkerboard-analytics.js) on the Shiny app, catalogue, dataset pages, guide and FICI calculator. It replaces the generic Shiny listener on this host. It preserves the CheckerBoardR and central ChemGRID GA4 destinations and the shared weekly event names. Filter the shared property by hostname `checkerboardr.chemgrid.org` and interface `web`. The MCP gateway is separate.

| Question | Events and fields |
| --- | --- |
| Which pages and pairs attract attention? | `page_view`, `dataset_view`, `paper_open`, `source_open`, `guide_view` |
| How do visitors browse? | `catalogue_search` with `public_term` and `result_count`, `catalogue_filter` with `filter_name` and `filter_value`, `catalogue_sort` with `sort_column` and `sort_direction` |
| Which pairs are used? | Follow `dataset_select` → `dataset_view` → `dataset_launch` → `dataset_open` → `dataset_edit`, `dataset_reset` or `dataset_download`. Segment by `dataset_id`, `study`, `drug_pair` and `download_type`. Direct app links can skip the catalogue. |
| Which outputs are used? | `model_select`, `matrix_select`, `visualization_select`, `visualization_view`. Compare `model`, `visualization`, `matrix_type` and `data_source`. |
| Are calculations working? | `analysis_start`, `web_analysis_complete`, `analysis_failed`, `analysis_abandoned`, `output_error`. Segment by `analysis_type` and `reason`. |
| Is FICI used? | `fici_view`, `fici_preset`, `fici_well_add`, `fici_well_remove`, `fici_endpoint_change` and analysis events for `fici`. Initial example values do not count. |

A Shiny connection or the first calculator action counts as a `web_app_start`. A qualifying plot after a sample, published grid, edit, upload or paste and a valid user-driven FICI calculation can each count as a completion. Model or view changes alone do not count again. When comparing with earlier weeks, the old generic tracker counted only upload and paste results. Result export clicks use `web_result_download` and the `output_format` parameter. Input matrices have separate download events. A click does not establish file receipt. Abandonment is a best-effort signal when pending work is superseded, the source changes, the session disconnects or the page exits. Use GA4 session funnels for visits that end before an analysis starts.

Free searches stay in the browser history entry. Only exact public catalogue names are shareable search terms. The tracker omits input data, upload names, custom labels, raw queries, result values and error text. Use event counts for actions and distinct users for audience size. To break down custom parameters in GA4 Explorations, register the needed event-scoped dimensions in each property and `result_count` as a numeric custom metric if absent.

Run `npm run test:ux:analytics` against local Shiny on port 3867 or set `CHECKERBOARDR_URL`. The test intercepts Google requests. It checks the event queue and scientific data independently of GA report processing.

## Documentation

The built-in [CheckerBoardR GitHub Wiki](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki) contains the complete user and scientific documentation:

* **[Wiki home](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki):** application overview and documentation map.
* **[Data input and preprocessing](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/Data-input-and-preprocessing):** checkerboard layout, upload formats, controls, replicates, baseline correction and FICI.
* **[Plots and settings](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/Plots-and-settings):** cropped examples of every visualization engine and an explanation of each display control.
* **[Algorithms and references](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/Algorithms-and-references):** HSA, Bliss, Loewe, ZIP, consensus, FICI and 4PL definitions with primary-paper links.
* **[MCP setup and LLM workflow](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/MCP-setup-and-LLM-workflow):** configure an MCP client, load CSV data through an LLM console, choose a model and plot, and validate the result.
* **[Installation guide](INSTALL.md):** native R, Docker, Shiny Server, MCP and test setup.

---

## Interactive Plotly loading improvements (16 November 2026)

* Displays a spinner and “Loading interactive 3D plot…” while the first surface loads or an existing surface is recalculated.
* After 15 seconds, explains that loading is still in progress and offers the 2D heatmap as an alternative. A lost connection prompts a page reload.
* Updates rotation, elevation and zoom through Plotly camera relayout, preserving the existing surface and WebGL canvas instead of rebuilding them on every slider change.
* Removes an artificial 150 ms pause from synergy calculations. The first 3D view can still take several seconds while calculations run and the browser downloads Plotly and initializes WebGL.
* Verified locally and on TyersChem2 with an automated browser check covering a deliberately held Plotly download, loading completion, camera reuse and theme refresh. Cross-browser and mobile appearance have not been manually reviewed.

## v2.1.5 FICI and Scientific References Release

* Calculates a dose-pair FICI matrix and minimum ΣFIC using a user-selectable inhibition endpoint.
* Reports single-agent endpoint concentrations and interprets minimum FICI conservatively: synergy ≤0.5, antagonism >4, otherwise indifference.
* Includes FICI values and audit metadata in matrix CSV exports and MCP results.
* Expands antibacterial, antifungal, and anticancer combination references.

## v2.1.4 Search Visibility Release

* Establishes `https://checkerboardr.chemgrid.org/` as the canonical application URL.
* Adds descriptive search, Open Graph and social-card metadata with a representative synergy surface.
* Adds `WebApplication` structured data for CheckerboardR's scientific analysis capabilities.
* Publishes `robots.txt`, `sitemap.xml` and a static checkerboard synergy guide for crawlable educational content.
* Adds automated SEO regression checks for metadata, structured data and public discovery files.

## v2.1.3 Production Readiness Release

* Prevents sample-download clicks from navigating to an HTML page before the Shiny download handler is ready.
* Verifies every bundled download byte-for-byte against its source fixture.
* Uses Cairo PostScript rendering so publication EPS exports support all configured plot fonts.
* Adds PDF, SVG, and EPS browser tests across 2D heatmaps, single-agent curves, and base-R 3D plots.
* Hardens MCP validation for formats, payloads, and output paths and adds JSON/XML integration tests.
* Preserves the ChemGrid production analytics integration.

## v2.1.2 Patch Release

* Replaces the numerically duplicated anticancer sample with a distinct illustrative synthetic synergy grid.
* Preserves numeric-leading concentration headers during TAB, CSV, pasted-data, and Excel ingestion.
* Normalizes R-generated concentration labels such as `X0uM`, `X.25uM`, and `.25uM` for readable previews and plots.
* Adds automated checks for duplicated sample matrices and malformed concentration labels.
* Makes each sample filename a direct download link and derives condition/axis labels from the first two underscore-separated filename terms.
* Adds a `Conditions` worksheet to `testData.xlsx` so Excel samples without filename metadata can provide editable Condition A/Condition B names.
* Validated on TyersChem2 across all 40 model/axis states for the two affected samples, plus 16 compatibility states for CSV, JSON, XML, and Excel samples.

## v2.1.1 Patch Release

* Fixes 2D heatmap annotations that previously recycled the zero-control score across every tile while the underlying colour scale remained correct.
* Adds sample-focused Playwright coverage for all six bundled datasets, five calculation models, and X/Y/Z flip states without using the computed summary table as an oracle.
* Adds a broader browser matrix for plotting-engine, fit-mode, and low-magnitude precision diagnostics.
* Documents the native Shiny Server and Apache development deployment workflow.
* Validated on TyersChem2 across 120 sample heatmap states with no failures or browser/Shiny errors.

---

## 🚀 Key Features in v2.2.0

### 1. Unified Synergy Modeling Engine
* **4-Parameter Logistic (4PL) Hill Curves:** Fits dose-response levels natively, computing $EC_{50}$, Slope (Hill coefficient), $E_{max}$, and $E_{min}$ using R's numeric optimization.
* **Synergy Models:** Computes **Highest Single Agent (HSA)**, **Bliss Independence**, **Loewe Additivity**, **Zero Interaction Potency (ZIP)**, and a conservative HSA/Bliss/Loewe **Consensus** landscape.
* **Fractional Inhibitory Concentration Index:** Computes minimum **FICI (ΣFIC)** from wells reaching a configurable inhibition endpoint and reports the corresponding single-agent endpoint concentrations.
* **Monotonic Linear Interpolation:** Fallback routines guarantee calculation completion even under highly noisy or partial data fits.
* **Reference and Fitted Maps:** Switch between observed inhibition, model reference effect, synergy score, and ZIP fitted-response matrices without changing the underlying calculation.
* **Replicate-aware Uncertainty:** Upload matched matrix files as independent replicates to calculate cell-level SD, SEM, and bootstrap 95% confidence intervals.
* **Explicit Baseline Correction:** Preserve the original input while optionally correcting negative values or the entire inhibition matrix using the fitted single-agent baseline.

### 2. Premium Publication-Quality Visualization Layouts
* **3D Interactive Plotly Surface:** Features dynamic 3D camera controls (Rotation/Azimuth, Elevation, Zoom/Distance) to allow researchers to view and export figures at identical angles.
* **2D ggplot Heatmap:** A beautifully formatted, contoured grid heatmap with exact text score annotations and clear legends.
* **1D Single-Agent Fit Curves:** Side-by-side dose-response curve fits for quick visual inspection.
* **2D Isobologram (MIC / Endpoint Contour):** Plots the selected inhibition contour. The additivity line and shading appear only when both single agents reach that same endpoint. The minimum FICI well is marked when available.
* **Classic 3D persp Fallback (Base R):** Uses your publication-ready Blue-Green-Yellow gradient color scheme with angle-aware projected axis labels that stay clear of concentration ticks.
* **Ready-to-Cite Methods Paragraph:** Auto-generates and copies a reproducible Materials & Methods summary citing the exact active model, curve-fitting mode, baseline settings, and FICI result.
* **Style Guide Presets:** Integrates **Nature (Classic Grey/Arial)**, **Science (High-Contrast White/Helvetica)**, **The Economist (Sleek Blue/Trebuchet MS)**, and **Financial Times (Warm Salmon/Georgia)** style templates.
* **Synergy Barometer:** Compare observed inhibition with all model reference effects at a selected dose pair.
* **Auditable Matrix Export:** Download original/adjusted inhibition, every reference and score matrix, ZIP fitted response, and replicate uncertainty in one tidy CSV.

The 2D heatmap builds a vector of display values before applying the ggplot text aesthetic. This ensures that every tile is annotated with its own model score, including when the Z-axis inversion is enabled.

### 3. Axis Flips & Bliss Valley Perspective Toggles
* Interactive checkboxes let you flip the X-axis (Drug A), Y-axis (Drug B), or Z-axis (Invert score heights).
* Enables researchers to seamlessly "look into the Bliss inhibition valleys".
* **Absolute Formatting:** Negated metrics remain mathematically correct, but their tooltip hovers, tick values, and legend ranges dynamically absolute-format as positive numbers to maintain high visual clarity.

### 4. Click-to-Load Sample Data Expansion & Paste Auto-Detect
* Click-to-load samples for **JSON Chemotherapy Grids**, **XML Antifungal Grids**, **Excel spreadsheets (`.xlsx`)**, and **Delimited CSV/TAB** formats.
* Includes a pasted text area with an **intelligent auto-detector** that decodes XML or JSON payloads dynamically and updates GUI input choices automatically.
* Includes a distinct illustrative synthetic anticancer synergy matrix in `anticancer_synergy.tab`; it replaces the former anticancer sample that duplicated `testData3.tab` numerically.
* Concentration labels are normalized for display: R-generated prefixes such as `X0uM` and `X.25uM` become `0uM` and `0.25uM`, while ordinary text labels remain unchanged.
* Every displayed sample filename is clickable. Filenames such as `paclitaxel_carboplatin.json` automatically label the two conditions and plot axes as Paclitaxel and Carboplatin; additional underscore terms are treated as suffixes.
* Excel samples can use a second `Conditions` worksheet with `Field` and `Value` columns. Rows named `Condition A` and `Condition B` provide condition names when the filename itself has no underscore pair.

### 5. Stdio Python MCP Server
* Integrated [checkerboardr_mcp_server.py](checkerboardr_mcp_server.py), allowing LLM coding assistants to perform calculations, compute scores, report FICI, and generate publication-ready plots programmatically.
* Exposes both `calculate_synergy_mcp` (structured JSON/XML payloads) and `calculate_synergy_from_csv` (direct CSV/TSV/TAB file paths), supporting `2d_ggplot`, `1d_curves`, `2d_isobologram`, and `3d_base` (with custom `theta`/`phi`, axis flips, `baseline_method`, and `fici_endpoint`). See the [MCP workflow](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/MCP-setup-and-LLM-workflow).

### 6. Docker Containerization
* Ships with a pre-configured [Dockerfile](Dockerfile) to build and deploy the R Shiny application in any containerized environment instantly.

---

## 📦 Installation

See [INSTALL.md](INSTALL.md) for native R, Docker, Shiny Server, MCP and test installation.

### Quick Docker start

To build and run the entire CheckerBoardR portal locally inside a container:

```bash
# Build the Docker image
docker build -t checkerboardr .

# Run the container (host port 3839 maps to Shiny port 3838)
docker run -p 3839:3838 checkerboardr
```

Access the app in your browser at **`http://localhost:3839`**.

### Quick native R start

```bash
R -q -e "shiny::runApp('.', host='127.0.0.1', port=3838)"
```

Access the app at **`http://127.0.0.1:3838`**.

---

## Native Shiny and Apache Deployment

The TyersChem2 development instance runs directly under Shiny Server behind Apache; Docker is not required for this deployment. The application source is installed at `/srv/shiny-server/checkerboardr`, with Apache exposing the public development URL shown above.

After updating application source files, restart Shiny Server and verify both the native application route and the Apache-facing URL before running the browser assessment.

---

## UX Regression Tests

Install the Playwright development dependency and its Chromium runtime:

```bash
npm install
npx playwright install chromium
```

Run the sample-only 2D heatmap assessment against a deployed instance:

```bash
CHECKERBOARDR_URL=http://checkerboardr.198.58.117.28.nip.io/ \
  npm run test:ux:sample-heatmaps
```

This test uses all six bundled sample datasets and validates:

* The uploaded matrix preview is numeric, rectangular, and concentration-labelled.
* Bliss, HSA, Loewe, ZIP, and raw Data 2D heatmaps render correctly.
* Preview-derived calculations agree with the heatmap colour ordering where they can be independently derived.
* Loewe and ZIP maintain expected zero-dose boundary behaviour and model-specific colour variation.
* X and Y flips mirror the heatmap, while the Z flip reverses its colour mapping.
* Heatmap cell labels are vectorized instead of recycling the zero-control value.

The sample assessment deliberately does not use the computed synergy summary table as its test oracle. Generated reports, screenshots, and heatmap artifacts are written below `test-results/checkerboardr-sample-heatmaps/` and are excluded from Git.

The broader visualization matrix can be run separately:

```bash
CHECKERBOARDR_URL=http://checkerboardr.198.58.117.28.nip.io/ \
  npm run test:ux:matrix
```

Run the capability workflow (reference/fitted maps, consensus, baseline correction, replicates, barometer, flips, and CSV export):

```bash
CHECKERBOARDR_URL=http://checkerboardr.198.58.117.28.nip.io/ \
  npm run test:ux:capabilities
```

Validate all bundled file downloads and the JSON/Excel condition-label fallbacks:

```bash
CHECKERBOARDR_URL=http://checkerboardr.198.58.117.28.nip.io/ \
  npm run test:ux:sample-downloads
```

The release-by-release iteration list and expected outcomes are maintained in [`tests/INTERFACE_TEST_MATRIX.md`](tests/INTERFACE_TEST_MATRIX.md).

The heatmap-label correction was validated against 120 sample states: six datasets, five models, and baseline/X/Y/Z views. All 120 states passed on the TyersChem2 development deployment.

---

## 📄 License & Citation

* **License:** Released under the [MIT License](LICENSE).
* **Citation:** Machine-readable citation metadata is provided in [`CITATION.cff`](CITATION.cff) (also available via GitHub's *Cite this repository* button).

## 🛠 Contributing
1. Fork it!
2. Create your feature branch: `git checkout -b my-new-feature`
3. Commit your changes: `git commit -am 'Add some feature'`
4. Push to the branch: `git push origin my-new-feature`
5. Submit a pull request :D
