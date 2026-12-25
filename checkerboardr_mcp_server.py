#!/usr/bin/env python3
import sys
import csv
import json
import math
import os
import re
import subprocess
import tempfile
import xml.etree.ElementTree as ET

def log(msg):
    sys.stderr.write(f"LOG: {msg}\n")
    sys.stderr.flush()

MAX_PAYLOAD_BYTES = 2 * 1024 * 1024
MAX_MATRIX_DIM = 64

def parse_xml_payload(xml_str):
    if len(xml_str.encode("utf-8")) > MAX_PAYLOAD_BYTES:
        raise ValueError("XML payload exceeds 2 MB limit")
    if re.search(r"<!\s*(DOCTYPE|ENTITY)", xml_str, re.IGNORECASE):
        raise ValueError("XML DTD and entity declarations are not permitted")
    root = ET.fromstring(xml_str)
    
    # Drug A
    drug_a_node = root.find("drug_a")
    drug_a_name = drug_a_node.attrib.get("name", "Drug A")
    conc_a_str = drug_a_node.find("concentrations").text.strip()
    concentrations_a = [float(x.strip()) for x in conc_a_str.split(",")]
    
    # Drug B
    drug_b_node = root.find("drug_b")
    drug_b_name = drug_b_node.attrib.get("name", "Drug B")
    conc_b_str = drug_b_node.find("concentrations").text.strip()
    concentrations_b = [float(x.strip()) for x in conc_b_str.split(",")]
    
    # Data type
    data_type = root.find("data_representation").text.strip()
    
    # Matrix rows
    matrix_node = root.find("matrix")
    matrix = []
    for row in matrix_node.findall("row"):
        row_vals = [float(x.strip()) for x in row.text.strip().split(",")]
        matrix.append(row_vals)
        
    # Settings
    settings_node = root.find("settings")
    settings = {
        "synergy_model": settings_node.find("synergy_model").text.strip(),
        "plot_engine": settings_node.find("plot_engine").text.strip(),
        "theme_preset": settings_node.find("theme_preset").text.strip(),
        "orientation": settings_node.find("orientation").text.strip()
    }
    
    return {
        "drug_a": drug_a_name,
        "drug_b": drug_b_name,
        "concentrations_a": concentrations_a,
        "concentrations_b": concentrations_b,
        "data_type": data_type,
        "matrix": matrix,
        "settings": settings
    }

def _parse_axis(labels):
    doses, units = [], set()
    for label in labels:
        token = label.strip()
        if token.lower() in {"control", "ctrl", "untreated", "vehicle"}:
            token = "0"
        match = re.fullmatch(r"X?([+]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?)\s*([^\d\s.+-].*)?", token)
        if not match or not math.isfinite(float(match[1])):
            raise ValueError(f"Invalid concentration label: {label}")
        doses.append(float(match[1]))
        if match[2]:
            units.add(match[2])
    if len(units) > 1:
        raise ValueError("Use one concentration unit per axis")
    return doses, next(iter(units), "")

def _derive_names_from_filename(input_path):
    stem = os.path.splitext(os.path.basename(input_path))[0]
    tokens = [t for t in stem.split("_") if t]
    if len(tokens) >= 2:
        fmt = lambda s: re.sub(r"[-.]+", " ", s).strip().title()
        return fmt(tokens[0]), fmt(tokens[1])
    return "Drug A", "Drug B"

def parse_delimited_file(input_path, drug_a=None, drug_b=None, data_type="viability", settings=None):
    if not isinstance(input_path, str) or not input_path.strip() or not os.path.isabs(input_path):
        raise ValueError("input_path must be a non-empty absolute path to a CSV/TSV/TAB file")
    if not os.path.isfile(input_path):
        raise ValueError(f"input_path does not exist: {input_path}")
    if os.path.getsize(input_path) > MAX_PAYLOAD_BYTES:
        raise ValueError("Input file exceeds 2 MB safety limit")
    with open(input_path, "r", encoding="utf-8-sig", newline="") as fh:
        sample = fh.read(4096)
        fh.seek(0)
        ext = os.path.splitext(input_path)[1].lower()
        if ext in {".tab", ".tsv"} or "\t" in sample.splitlines()[0]:
            delimiter = "\t"
        elif ";" in sample.splitlines()[0] and "," not in sample.splitlines()[0]:
            delimiter = ";"
        else:
            delimiter = ","
        rows = [row for row in csv.reader(fh, delimiter=delimiter) if any(cell.strip() for cell in row)]
    if len(rows) < 3 or len(rows[0]) < 3:
        raise ValueError("Delimited checkerboard file must include a concentration header row, concentration first column, and at least a 2x2 numeric grid")
    concentrations_a, unit_a = _parse_axis(rows[0][1:])
    concentrations_b, unit_b = _parse_axis([row[0] for row in rows[1:]])
    matrix = []
    for row in rows[1:]:
        if len(row) != len(concentrations_a) + 1:
            raise ValueError("Inconsistent column count in delimited checkerboard file")
        matrix.append([float(cell.strip()) for cell in row[1:len(concentrations_a) + 1]])
    inferred_a, inferred_b = _derive_names_from_filename(input_path)
    return {
        "drug_a": drug_a or inferred_a,
        "drug_b": drug_b or inferred_b,
        "unit_a": unit_a,
        "unit_b": unit_b,
        "concentrations_a": concentrations_a,
        "concentrations_b": concentrations_b,
        "data_type": data_type,
        "matrix": matrix,
        "settings": settings or {}
    }

def execute_synergy_R(params, output_path):
    drug_a = str(params.get("drug_a", "Drug A")).replace("\r", " ").replace("\n", " ").strip()[:120] or "Drug A"
    drug_b = str(params.get("drug_b", "Drug B")).replace("\r", " ").replace("\n", " ").strip()[:120] or "Drug B"
    conc_a = params.get("concentrations_a", [])
    conc_b = params.get("concentrations_b", [])
    matrix = params.get("matrix", [])
    data_type = params.get("data_type", "viability")
    
    settings = params.get("settings", {}) or {}
    synergy_model = settings.get("synergy_model", "Bliss")
    plot_engine = settings.get("plot_engine", "2d_ggplot")
    theme_preset = settings.get("theme_preset", "Nature")
    orientation = settings.get("orientation", "synergism")
    baseline_method = settings.get("baseline_method", "none")
    fici_endpoint = settings.get("fici_endpoint", 0.9)
    theta = settings.get("theta", -60)
    phi = settings.get("phi", 30)
    use_fit = settings.get("use_fit", True)
    flip_x = settings.get("flip_x", False)
    flip_y = settings.get("flip_y", False)
    flip_z = settings.get("flip_z", False)

    allowed = {
        "data_type": {"viability", "inhibition"},
        "synergy_model": {"Data", "HSA", "Bliss", "Loewe", "ZIP", "Consensus"},
        "plot_engine": {"2d_ggplot", "1d_curves", "2d_isobologram", "3d_base"},
        "theme_preset": {"Nature", "Science", "The Economist", "Financial Times"},
        "orientation": {"synergism", "antagonism"},
        "baseline_method": {"none", "negative", "all"},
    }
    chosen = {
        "data_type": data_type,
        "synergy_model": synergy_model,
        "plot_engine": plot_engine,
        "theme_preset": theme_preset,
        "orientation": orientation,
        "baseline_method": baseline_method,
    }
    if any(value not in allowed[key] for key, value in chosen.items()):
        raise ValueError("Unsupported analysis setting")
    if any(not isinstance(flag, bool) for flag in (use_fit, flip_x, flip_y, flip_z)):
        raise ValueError("Boolean analysis settings must be true or false")
    if isinstance(fici_endpoint, bool) or not isinstance(fici_endpoint, (int, float)) or not math.isfinite(fici_endpoint) or not (0 < float(fici_endpoint) <= 1.0):
        raise ValueError("fici_endpoint must be a finite number in (0, 1]")
    if any(isinstance(ang, bool) or not isinstance(ang, (int, float)) or not math.isfinite(ang) for ang in (theta, phi)):
        raise ValueError("theta and phi must be finite numbers")
    if not (-90 <= float(phi) <= 90):
        raise ValueError("phi must be between -90 and 90 degrees")
    if len(conc_a) < 2 or len(conc_b) < 2 or len(matrix) != len(conc_b) or any(len(row) != len(conc_a) for row in matrix):
        raise ValueError("Matrix dimensions must match concentration vectors")
    if len(conc_a) > MAX_MATRIX_DIM or len(conc_b) > MAX_MATRIX_DIM:
        raise ValueError(f"Matrix dimensions exceed {MAX_MATRIX_DIM}x{MAX_MATRIX_DIM} safety limit")
    numeric_values = conc_a + conc_b + [value for row in matrix for value in row]
    if any(isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) for value in numeric_values):
        raise ValueError("Concentrations and matrix values must be numeric")
    r_drug_a = json.dumps(drug_a)
    r_drug_b = json.dumps(drug_b)
    r_unit_a = json.dumps(str(params.get("unit_a", "uM")))
    r_unit_b = json.dumps(str(params.get("unit_b", "uM")))
    r_data_type, r_model, r_engine = map(json.dumps, (data_type, synergy_model, plot_engine))
    r_theme, r_orientation, r_baseline = map(json.dumps, (theme_preset, orientation, baseline_method))
    r_title = json.dumps(f"{drug_a} + {drug_b} Synergy")
    r_output_path = json.dumps(output_path)
    r_project_root = json.dumps(os.path.dirname(os.path.abspath(__file__)))
    r_use_fit = "TRUE" if use_fit else "FALSE"
    r_flip_x = "TRUE" if flip_x else "FALSE"
    r_flip_y = "TRUE" if flip_y else "FALSE"
    r_flip_z = "TRUE" if flip_z else "FALSE"
    
    # Flatten matrix
    flat_matrix = []
    for row in matrix:
        flat_matrix.extend(row)
        
    # Formulate R script
    r_template = f"""
source(file.path({r_project_root}, "SynergyCalculations.R"))
source(file.path({r_project_root}, "Make3DPlotFunctions.R"))

# Recreate data matrix
flat_vals <- c({", ".join(map(str, flat_matrix))})
conc_a <- c({", ".join(map(str, conc_a))})
conc_b <- c({", ".join(map(str, conc_b))})

xx <- matrix(flat_vals, nrow = length(conc_b), ncol = length(conc_a), byrow = TRUE)
colnames(xx) <- paste0(conc_a, {r_unit_a})
rownames(xx) <- paste0(conc_b, {r_unit_b})
xx <- as.data.frame(xx)

res <- calculate_synergy(
  xx, 
  data_type = {r_data_type},
  use_fit = {r_use_fit}, 
  control_row = 1, 
  control_col = 1,
  baseline_method = {r_baseline},
  fici_endpoint = {float(fici_endpoint)}
)
res$condition_A <- {r_drug_a}
res$condition_B <- {r_drug_b}
if (nzchar({r_unit_a})) res$axis_label_A <- paste0(res$condition_A, " (", {r_unit_a}, ")")
if (nzchar({r_unit_b})) res$axis_label_B <- paste0(res$condition_B, " (", {r_unit_b}, ")")

# Output summary stats
scores <- if ({r_model} == "Data") res$raw_inhibition else res[[{r_model}]]$scores
max_score <- max(scores, na.rm = TRUE)
min_score <- min(scores, na.rm = TRUE)
mean_score <- mean(scores, na.rm = TRUE)

cat("STATS_START\\n")
cat(jsonlite::toJSON(list(
  max_synergy = max_score, min_synergy = min_score, mean_synergy = mean_score,
  minimum_fici = res$FICI$minimum, fici_interpretation = res$FICI$interpretation,
  fici_endpoint = res$FICI$endpoint,
  drug_a_ic50 = if (!is.null(res$single_fit_A)) sprintf("%.4f", res$single_fit_A[3]) else "N/A",
  drug_b_ic50 = if (!is.null(res$single_fit_B)) sprintf("%.4f", res$single_fit_B[3]) else "N/A",
  dose_labels_a = colnames(res$raw_inhibition), dose_labels_b = rownames(res$raw_inhibition),
  loewe_limited_wells = sum(res$Loewe$limited)
), auto_unbox = TRUE, digits = 8, na = "null"), "\\n")
cat("STATS_END\\n")

# Render plot
png({r_output_path}, width = 800, height = 600, res = 120)
if ({r_engine} == "2d_ggplot") {{
  p <- ggplot_synergy_heatmap(res, {r_model}, {r_orientation}, {r_theme}, {r_title},
                              flip_x = {r_flip_x}, flip_y = {r_flip_y}, flip_z = {r_flip_z})
  print(p)
}} else if ({r_engine} == "1d_curves") {{
  p <- ggplot_single_agent_fits(res, {r_theme})
  print(p)
}} else if ({r_engine} == "2d_isobologram") {{
  p <- ggplot_isobologram(res, {r_theme}, {r_title}, flip_x = {r_flip_x}, flip_y = {r_flip_y})
  print(p)
}} else {{
  raw_plot(res, {r_model}, {r_theme}, theta = {float(theta)}, phi = {float(phi)},
           flip_x = {r_flip_x}, flip_y = {r_flip_y}, flip_z = {r_flip_z})
}}
dev.off()
"""

    with tempfile.NamedTemporaryFile(suffix=".R", mode="w", delete=False) as f:
        f.write(r_template)
        temp_script_path = f.name
        
    try:
        log(f"Running Rscript on {temp_script_path}")
        result = subprocess.run(
            ["Rscript", temp_script_path],
            capture_output=True,
            text=True,
            timeout=120
        )
        if result.returncode != 0:
            log(f"Rscript failed: {result.stderr}")
            raise RuntimeError(f"R synergy calculations failed: {result.stderr}")
            
        # Parse metrics out of stdout
        output_lines = result.stdout.split("\n")
        stats_json = None
        in_stats = False
        for line in output_lines:
            if line.strip() == "STATS_START":
                in_stats = True
                continue
            if line.strip() == "STATS_END":
                in_stats = False
                continue
            if in_stats:
                stats_json = json.loads(line.strip())
                break
                
        return stats_json
    finally:
        if os.path.exists(temp_script_path):
            os.remove(temp_script_path)

def main():
    log("CheckerBoardR MCP Server starting...")
    while True:
        try:
            line = sys.stdin.readline()
            if not line:
                break
                
            message = json.loads(line)
            method = message.get("method")
            msg_id = message.get("id")
            
            if method == "initialize":
                response = {
                    "jsonrpc": "2.0",
                    "id": msg_id,
                    "result": {
                        "protocolVersion": "2024-11-05",
                        "capabilities": {
                            "tools": {}
                        },
                        "serverInfo": {
                            "name": "checkerboardr-mcp-server",
                            "version": "2.1.5"
                        }
                    }
                }
                sys.stdout.write(json.dumps(response) + "\n")
                sys.stdout.flush()
                
            elif method == "notifications/initialized":
                pass
                
            elif method == "tools/list":
                response = {
                    "jsonrpc": "2.0",
                    "id": msg_id,
                    "result": {
                        "tools": [
                            {
                                "name": "calculate_synergy_mcp",
                                "description": "Loads a structured drug combination payload (JSON or XML), calculates FICI plus HSA/Bliss/Loewe/ZIP/Consensus interactions using the R backend, and saves the rendered plot (2d_ggplot, 1d_curves, 2d_isobologram, or 3d_base with optional theta/phi) as a PNG image.",
                                "inputSchema": {
                                    "type": "object",
                                    "properties": {
                                        "data_format": {
                                            "type": "string",
                                            "enum": ["json", "xml"],
                                            "description": "Format of the drug combination payload"
                                        },
                                        "data_content": {
                                            "type": "string",
                                            "description": "The raw JSON or XML string containing drug names, concentrations, and the viability/inhibition matrix"
                                        },
                                        "output_path": {
                                            "type": "string",
                                            "description": "Absolute path where the resulting PNG plot image should be saved"
                                        }
                                    },
                                    "required": ["data_format", "data_content", "output_path"]
                                }
                            },
                            {
                                "name": "calculate_synergy_from_csv",
                                "description": "Reads a local CSV, TSV, or TAB checkerboard file directly by absolute path, computes FICI plus HSA/Bliss/Loewe/ZIP/Consensus synergy metrics via R, and saves a rendered PNG plot.",
                                "inputSchema": {
                                    "type": "object",
                                    "properties": {
                                        "input_path": {
                                            "type": "string",
                                            "description": "Absolute path to a CSV, TSV, or TAB checkerboard file with concentrations in the header row and first column"
                                        },
                                        "output_path": {
                                            "type": "string",
                                            "description": "Absolute path where the resulting PNG plot image should be saved"
                                        },
                                        "drug_a": {"type": "string", "description": "Optional name for column drug (Drug A)"},
                                        "drug_b": {"type": "string", "description": "Optional name for row drug (Drug B)"},
                                        "data_type": {"type": "string", "enum": ["viability", "inhibition"], "default": "viability"},
                                        "synergy_model": {"type": "string", "enum": ["Data", "HSA", "Bliss", "Loewe", "ZIP", "Consensus"], "default": "Bliss"},
                                        "plot_engine": {"type": "string", "enum": ["2d_ggplot", "1d_curves", "2d_isobologram", "3d_base"], "default": "2d_ggplot"},
                                        "theme_preset": {"type": "string", "enum": ["Nature", "Science", "The Economist", "Financial Times"], "default": "Nature"},
                                        "orientation": {"type": "string", "enum": ["synergism", "antagonism"], "default": "synergism"},
                                        "fici_endpoint": {"type": "number", "description": "Fractional inhibition endpoint in (0, 1], default 0.9"},
                                        "baseline_method": {"type": "string", "enum": ["none", "negative", "all"], "default": "none"},
                                        "theta": {"type": "number", "description": "3D azimuth rotation angle in degrees (default -60)"},
                                        "phi": {"type": "number", "description": "3D elevation angle in [-90, 90] degrees (default 30)"}
                                    },
                                    "required": ["input_path", "output_path"]
                                }
                            }
                        ]
                    }
                }
                sys.stdout.write(json.dumps(response) + "\n")
                sys.stdout.flush()
                
            elif method == "tools/call":
                params = message.get("params", {})
                tool_name = params.get("name")
                arguments = params.get("arguments", {})
                
                if tool_name in {"calculate_synergy_mcp", "calculate_synergy_from_csv"}:
                    try:
                        requested_output = arguments.get("output_path")
                        if not isinstance(requested_output, str) or not requested_output.strip():
                            raise ValueError("output_path must be a non-empty absolute PNG path")
                        output_path = os.path.abspath(requested_output)
                        if not os.path.isabs(requested_output) or not output_path.lower().endswith(".png"):
                            raise ValueError("output_path must be an absolute path ending in .png")
                        os.makedirs(os.path.dirname(output_path), exist_ok=True)
                        if tool_name == "calculate_synergy_mcp":
                            data_format = arguments.get("data_format")
                            data_content = arguments.get("data_content")
                            if data_format not in {"json", "xml"}:
                                raise ValueError("data_format must be 'json' or 'xml'")
                            if not isinstance(data_content, str) or not data_content.strip():
                                raise ValueError("data_content must be a non-empty string")
                            if len(data_content.encode("utf-8")) > MAX_PAYLOAD_BYTES:
                                raise ValueError("data_content exceeds 2 MB safety limit")
                            if data_format == "json":
                                parsed_data = json.loads(data_content)
                            else:
                                parsed_data = parse_xml_payload(data_content)
                        else:
                            csv_settings = {
                                k: arguments[k]
                                for k in ("synergy_model", "plot_engine", "theme_preset", "orientation",
                                          "fici_endpoint", "baseline_method", "theta", "phi",
                                          "use_fit", "flip_x", "flip_y", "flip_z")
                                if k in arguments and arguments[k] is not None
                            }
                            parsed_data = parse_delimited_file(
                                input_path=arguments.get("input_path"),
                                drug_a=arguments.get("drug_a"),
                                drug_b=arguments.get("drug_b"),
                                data_type=arguments.get("data_type", "viability"),
                                settings=csv_settings
                            )
                            
                        stats = execute_synergy_R(parsed_data, output_path)
                        
                        summary_text = (
                            f"Success! Synergy plot generated and saved to: {output_path}\n\n"
                            f"=== Computed Synergy Summary ===\n"
                            f"Drug A: {parsed_data.get('drug_a')} | Drug B: {parsed_data.get('drug_b')}\n"
                            f"Reference Model: {parsed_data.get('settings', {}).get('synergy_model', 'Bliss')}\n"
                            f"Max Synergy: {stats.get('max_synergy')}\n"
                            f"Max Antagonism: {stats.get('min_synergy')}\n"
                            f"Mean Grid Score: {stats.get('mean_synergy')}\n"
                            f"Loewe wells limited by response boundaries: {stats.get('loewe_limited_wells')}\n"
                            f"Minimum FICI: {stats.get('minimum_fici')}\n"
                            f"FICI Interpretation: {stats.get('fici_interpretation')}\n"
                            f"FICI Endpoint: {stats.get('fici_endpoint')}\n"
                            f"Drug A IC50 (Fitted 4PL): {stats.get('drug_a_ic50')} {parsed_data.get('unit_a', 'uM')}\n"
                            f"Drug B IC50 (Fitted 4PL): {stats.get('drug_b_ic50')} {parsed_data.get('unit_b', 'uM')}\n"
                        )
                        
                        response = {
                            "jsonrpc": "2.0",
                            "id": msg_id,
                            "result": {
                                "content": [
                                    {
                                        "type": "text",
                                        "text": summary_text
                                    }
                                ],
                                "isError": False
                            }
                        }
                    except Exception as e:
                        response = {
                            "jsonrpc": "2.0",
                            "id": msg_id,
                            "result": {
                                "content": [
                                    {
                                        "type": "text",
                                        "text": f"Error running synergy MCP: {str(e)}"
                                    }
                                ],
                                "isError": True
                            }
                        }
                    sys.stdout.write(json.dumps(response) + "\n")
                    sys.stdout.flush()
                elif msg_id is not None:
                    response = {
                        "jsonrpc": "2.0",
                        "id": msg_id,
                        "error": {
                            "code": -32602,
                            "message": f"Unknown tool: {tool_name}"
                        }
                    }
                    sys.stdout.write(json.dumps(response) + "\n")
                    sys.stdout.flush()
            else:
                if msg_id is not None:
                    response = {
                        "jsonrpc": "2.0",
                        "id": msg_id,
                        "error": {
                            "code": -32601,
                            "message": f"Method not found: {method}"
                        }
                    }
                    sys.stdout.write(json.dumps(response) + "\n")
                    sys.stdout.flush()
        except Exception as e:
            log(f"Unhandled error in loop: {str(e)}")

if __name__ == "__main__":
    main()
