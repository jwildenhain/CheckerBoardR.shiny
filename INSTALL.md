# Installing CheckerboardR

CheckerboardR can run as a native R Shiny application, a Docker container, or an application managed by Shiny Server. Its Python stdio MCP server uses the same R calculation files and can be registered independently with an MCP-capable LLM client.

## 1. Clone the repository

```bash
git clone git@github.com:jwildenhain/CheckerBoardR.shiny.git
cd CheckerBoardR.shiny
```

HTTPS alternative:

```bash
git clone https://github.com/jwildenhain/CheckerBoardR.shiny.git
cd CheckerBoardR.shiny
```

## 2. Native R installation

### Requirements

- R 4.x
- A C/C++ build toolchain and system development headers required by the selected R packages
- A modern browser

Install the R packages used by the application:

```bash
R -q -e "install.packages(c('shiny', 'plotly', 'ggplot2', 'RColorBrewer', 'jsonlite', 'xml2', 'readxl', 'svglite', 'htmltools'), repos='https://cloud.r-project.org/')"
```

When compiling SVG support on Linux, install the development headers for Fontconfig, FreeType, HarfBuzz, FriBidi and libpng. On shared hosts you can place compatible graphics packages under `r-library/` in the application root. Only the administrator should have write access to this optional directory. Rebuild these packages when changing the R graphics engine.

Start CheckerboardR from the repository root:

```bash
R -q -e "shiny::runApp('.', host='127.0.0.1', port=3838)"
```

Open <http://127.0.0.1:3838>.

To make the service reachable from another machine, bind to `0.0.0.0` only when the host firewall and reverse proxy are configured appropriately:

```bash
R -q -e "shiny::runApp('.', host='0.0.0.0', port=3838)"
```

## 3. Docker installation

Docker installs the application and required R packages in an image based on `rocker/shiny`:

```bash
docker build -t checkerboardr:2.2.0 .
docker run --name checkerboardr --rm -p 3839:3838 checkerboardr:2.2.0
```

Open <http://127.0.0.1:3839>.

For a background container:

```bash
docker run --name checkerboardr -d --restart unless-stopped -p 3839:3838 checkerboardr:2.2.0
```

Inspect its logs with:

```bash
docker logs checkerboardr
```

## 4. Shiny Server installation

Install R, the packages listed above and Shiny Server according to the operating system's supported procedure. Copy or clone the application into a dedicated directory such as:

```text
/srv/shiny-server/checkerboardr
```

The Shiny Server account must be able to read the application files and write to any explicitly configured export directory. Keep the Git checkout and deployment directory separate if releases need to be promoted atomically.

After deploying a release:

1. Restart or reload Shiny Server.
2. Verify the native Shiny route.
3. Verify the HTTPS reverse-proxy route.
4. Upload a known matrix and check the preview, FICI summary and each plot engine.
5. Run the browser regression tests against the deployed URL.

The canonical production URL is <https://checkerboardr.chemgrid.org/>.

## 5. MCP server installation

### Requirements

- Python 3
- `Rscript` available on `PATH`
- The native R packages listed above
- An MCP-capable LLM client

The MCP server uses stdio and does not need a listening network port. Register it with an absolute path:

```json
{
  "mcpServers": {
    "checkerboardr": {
      "command": "python3",
      "args": [
        "/absolute/path/to/CheckerBoardR.shiny/checkerboardr_mcp_server.py"
      ]
    }
  }
}
```

Restart the MCP client and check that it lists both tools.

- `calculate_synergy_from_csv` reads a local CSV, TSV or TAB matrix directly. Supply absolute input and output paths. Keep units consistent within each axis. The two axes may use different units.
- `calculate_synergy_mcp` accepts a JSON or XML payload and an absolute output path.

Both tools support PNG plots, shared-scale SVG/PDF figures and offline HTML reports. See [comparison arguments and replay](README.md#mcp-comparison-exports). Keep `mcp_usage.py`, `mcp_runner.R`, `Comparison.R`, `ReportPlots.R`, `AnalysisReport.R`, `SynergyCalculations.R` and `Make3DPlotFunctions.R` alongside the Python server. Install `svglite` for editable SVG and report generation. PDF requires R with Cairo support.

For PNG plots, use the following engines. Choose `2d_ggplot` for heatmaps, `1d_curves` for single-agent curves, `2d_isobologram` for the endpoint view or `3d_base` for a static 3D surface. Use Shiny for interactive Plotly. See [MCP setup and LLM workflow](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/MCP-setup-and-LLM-workflow) for examples.

Run the MCP checks from the repository root.

```bash
python3 tests/mcp_integration_test.py
python3 tests/mcp_units_test.py
python3 tests/mcp_comparison_test.py
python3 tests/mcp_usage_test.py
```

### Optional production MCP analytics

A standard clone requires no analytics credentials. Only install the relay on a managed Linux host where users have been informed of collection. The supplied systemd units assume a root-owned application in `/srv/shiny-server/checkerboardr`, with an MCP launcher in group `shiny`. Set the relay's `EnvironmentFile` to the operator-managed GA4 Measurement Protocol configuration for this property. The supplied path points to the shared ChemGrid analytics configuration. It must provide `GA4_MEASUREMENT_ID` and `GA4_API_SECRET` to systemd. Keep it outside the repository and the web root, readable only by the administrator. Never put credentials in MCP arguments or the launcher environment.

```bash
sudo install -m 0644 deploy/checkerboardr-metrics.{service,socket} /etc/systemd/system/
sudo systemctl daemon-reload
sudo systemctl enable --now checkerboardr-metrics.socket
sudo systemctl start checkerboardr-metrics.service
```

The socket accepts local datagrams only. The isolated service owns a persistent random salt. Keep its state across upgrades to preserve anonymous client estimates. By default the installation counts as one client. For multiple trusted launchers, provision a distinct random 32-character lowercase hex value per launcher in `CHECKERBOARDR_MCP_CLIENT_ID`. Generate it once with `python3 -c 'import secrets; print(secrets.token_hex(16))'`. Never use a person’s name or email. The relay sends a salted pseudonym. Set `CHECKERBOARDR_MCP_ANALYTICS=off` on a launcher to opt out.

Restart the relay after changing the service code and restart long-running MCP clients after updating the tool code. Check `journalctl -u checkerboardr-metrics.service` for delivery errors. For an intentional live verification only, set `CHECKERBOARDR_MCP_VERIFY=1` on the launcher and use a bundled sample. Check Realtime for the events and parameters described in the [MCP usage guide](README.md#mcp-usage). Automated tests use a private test socket or disable tracking. They require Unix socket support. To disable host collection, stop both units and disable the socket. The Shiny app and the public gateway run independently.

## 6. Test installation

Install the pinned Playwright development dependency:

```bash
npm install
npx playwright install chromium
```

Run calculation and MCP tests:

```bash
npm run test:unit
npm run test:mcp
```

Start CheckerboardR locally, then run browser tests in another terminal:

```bash
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:sample-heatmaps
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:sample-downloads
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:matrix
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:capabilities
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:exports
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:comparison
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:ux:plotly-loading
CHECKERBOARDR_URL=http://127.0.0.1:3838 npm run test:seo
```

Generated reports and screenshots are written below `test-results/` and are excluded from Git.

The Plotly loading test holds the actual library download until it has checked the visible loading state. It then verifies that the indicator clears, camera updates reuse the surface and canvas, and a theme change refreshes the plot without leaving the indicator visible. Set `CHECKERBOARDR_URL=https://checkerboardr.chemgrid.org` to run this check against production.

## 7. Documentation

User instructions, plot explanations, scientific references and the complete MCP/LLM console workflow are maintained in the repository's built-in [CheckerBoardR GitHub Wiki](https://github.com/jwildenhain/CheckerBoardR.shiny/wiki). The Wiki is versioned separately by GitHub and is intentionally not duplicated inside the application source tree.

## 8. Troubleshooting

### Interactive 3D plot takes time to appear

The first 3D view needs synergy calculations, the Plotly browser library and WebGL initialization. A spinner and “Loading interactive 3D plot…” message remain visible while it loads. After 15 seconds, the message suggests switching to the 2D heatmap while waiting. If the app reports a lost connection, reload the page to reconnect.

Camera sliders update the existing surface without rebuilding it. Changes to the data, model, theme or axis flips still require a refreshed surface. Deploy `www/plotly-loading.js` and `www/plotly-loading.css` together with `ui.R` and `server.R`; the UI and server changes depend on these assets.

### R package load failure

Start R and run `sessionInfo()`, then reinstall the named missing package. System libraries may be required when compiling `xml2` or graphical dependencies from source.

### Port already in use

Choose another local port:

```bash
R -q -e "shiny::runApp('.', host='127.0.0.1', port=3839)"
```

### MCP cannot find R

Run `Rscript --version` in the environment that launches the MCP client. GUI applications may inherit a smaller `PATH` than an interactive shell.

### FICI is not calculable

Both single agents must reach the selected inhibition endpoint within the tested concentrations. Expand the experimentally tested range or choose a scientifically justified prespecified endpoint; do not infer an untested MIC.

### CSV appears transposed

Columns represent Agent A and rows represent Agent B. Confirm that the LLM preserved this orientation during CSV-to-JSON conversion.
