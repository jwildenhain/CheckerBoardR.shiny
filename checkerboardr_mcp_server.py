#!/usr/bin/env python3
import sys
import csv
import json
import math
import os
import re
import shutil
import subprocess
import tempfile
import time
import mcp_usage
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

FIGURE_DEFAULTS = {
    "models": ["Bliss", "Loewe", "HSA"], "columns": 3, "panel_size": 3.5,
    "title": "", "palette": "blue-red", "numbers": False, "highlight": True, "tolerance_pp": 0,
}
FIGURE_SCHEMA = {
    "type": "object", "additionalProperties": False,
    "description": "Build a shared-scale figure. Opposite signs always compare Bliss, Loewe and HSA in percentage points.",
    "properties": {
        "models": {"type": "array", "uniqueItems": True, "minItems": 2, "maxItems": 5,
                   "items": {"type": "string", "enum": ["Bliss", "Loewe", "HSA", "ZIP", "Consensus"]}},
        "title": {"type": "string", "maxLength": 120},
        "palette": {"type": "string", "enum": ["blue-red", "purple-green"]},
        "numbers": {"type": "boolean"}, "highlight": {"type": "boolean"},
        "columns": {"type": "integer", "minimum": 1, "maximum": 3},
        "panel_size": {"type": "number", "minimum": 3, "maximum": 6, "description": "Inches per panel"},
        "tolerance_pp": {"type": "number", "minimum": 0, "maximum": 100}
    }
}
OUTPUT_SCHEMA = {"type": "string", "description": (
    "Absolute output path. Use .svg or .pdf for editable multi-panel figures, .html for a "
    "self-contained replayable report with 3D surfaces and single-agent curves or .png for a plot. Supplying figure enables comparison PNGs.")}


def validated_figure(options):
    if not isinstance(options, dict) or options.keys() - FIGURE_DEFAULTS.keys():
        raise ValueError("Unknown figure options")
    figure = {**FIGURE_DEFAULTS, **options}
    models = figure["models"]
    allowed = FIGURE_SCHEMA["properties"]["models"]["items"]["enum"]
    if (not isinstance(models, list) or not 2 <= len(models) <= 5 or
            any(m not in allowed for m in models) or len(set(models)) != len(models)):
        raise ValueError("Choose two to five distinct score models")
    if (not isinstance(figure["title"], str) or len(figure["title"]) > 120
            or any(ord(c) < 32 for c in figure["title"])):
        raise ValueError("Figure title must be at most 120 characters")
    if figure["palette"] not in FIGURE_SCHEMA["properties"]["palette"]["enum"]:
        raise ValueError("Unsupported figure palette")
    if not all(isinstance(figure[k], bool) for k in ("numbers", "highlight")):
        raise ValueError("Figure flags must be booleans")
    for k in ("columns", "panel_size", "tolerance_pp"):
        v, spec = figure[k], FIGURE_SCHEMA["properties"][k]
        if (type(v) not in (float, int) or (k == "columns" and type(v) is not int)
                or not spec["minimum"] <= v <= spec["maximum"]):
            raise ValueError(f"Invalid figure {k}")
    return figure


def execute_synergy_R(params, output_path, figure=None):
    if not isinstance(params, dict) or not isinstance(params.get("settings", {}), dict):
        raise ValueError("Expected an object with optional settings")
    ext = os.path.splitext(output_path)[1].lower()
    if not os.path.isabs(output_path) or ext not in (".png", ".svg", ".pdf", ".html"):
        raise ValueError("output_path must be an absolute path ending in .png, .svg, .pdf or .html")
    for key in ("drug_a", "drug_b", "unit_a", "unit_b"):
        label = params.get(key, "")
        if not isinstance(label, str) or len(label) > 120 or any(ord(c) < 32 for c in label):
            raise ValueError(f"{key} must be a single line of text up to 120 characters")
    drug_a = params.get("drug_a", "").strip() or "Drug A"
    drug_b = params.get("drug_b", "").strip() or "Drug B"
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
        "data_type": {"viability", "inhibition", "inhibition_percent"},
        "synergy_model": {"Data", "HSA", "Bliss", "Loewe", "ZIP", "Consensus"},
        "plot_engine": {"2d_ggplot", "1d_curves", "2d_isobologram", "3d_base", "comparison"},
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
    if any(not isinstance(value, str) or value not in allowed[key] for key, value in chosen.items()):
        raise ValueError("Unsupported analysis setting")
    if any(not isinstance(flag, bool) for flag in (use_fit, flip_x, flip_y, flip_z)):
        raise ValueError("Boolean analysis settings must be true or false")
    if isinstance(fici_endpoint, bool) or not isinstance(fici_endpoint, (int, float)) or not math.isfinite(fici_endpoint) or not (0 < float(fici_endpoint) <= 1.0):
        raise ValueError("fici_endpoint must be a finite number in (0, 1]")
    if any(isinstance(ang, bool) or not isinstance(ang, (int, float)) or not math.isfinite(ang) for ang in (theta, phi)):
        raise ValueError("theta and phi must be finite numbers")
    if not (-90 <= float(phi) <= 90):
        raise ValueError("phi must be between -90 and 90 degrees")
    if not all(isinstance(x, list) for x in (conc_a, conc_b, matrix)) or not all(isinstance(row, list) for row in matrix):
        raise ValueError("Expected concentration arrays and a rectangular numeric matrix")
    if len(conc_a) < 2 or len(conc_b) < 2 or len(matrix) != len(conc_b) or any(len(row) != len(conc_a) for row in matrix):
        raise ValueError("Matrix dimensions must match concentration vectors")
    if len(conc_a) > MAX_MATRIX_DIM or len(conc_b) > MAX_MATRIX_DIM:
        raise ValueError(f"Matrix dimensions exceed {MAX_MATRIX_DIM}x{MAX_MATRIX_DIM} safety limit")
    numeric_values = conc_a + conc_b + [value for row in matrix for value in row]
    if any(isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) for value in numeric_values):
        raise ValueError("Concentrations and matrix values must be numeric")
    if any(min(axis) < 0 or axis.count(0) != 1 for axis in (conc_a, conc_b)):
        raise ValueError("Each concentration axis needs one zero and non-negative doses")
    control_row = settings.get("control_row", conc_b.index(0) + 1)
    control_col = settings.get("control_col", conc_a.index(0) + 1)
    for n, axis in ((control_row, conc_b), (control_col, conc_a)):
        if type(n) is not int or not 1 <= n <= len(axis):
            raise ValueError("Control coordinates must be within the matrix")
    if figure is None:
        figure = settings.get("figure")
    if figure is not None or ext != ".png":
        chosen["plot_engine"] = "comparison"
    payload = dict(chosen, drug_a=drug_a, drug_b=drug_b,
                   unit_a=str(params.get("unit_a", "uM")), unit_b=str(params.get("unit_b", "uM")),
                   concentrations_a=conc_a, concentrations_b=conc_b, matrix=matrix,
                   control_row=control_row, control_col=control_col,
                   theta=theta, phi=phi, use_fit=use_fit, fici_endpoint=fici_endpoint,
                   flip_x=flip_x, flip_y=flip_y, flip_z=flip_z, format=ext[1:],
                   figure=validated_figure({} if figure is None else figure))
    # The interpreter and script are fixed. No request field becomes R source,
    # a command-line option, or a graphics device filename.
    root = os.path.dirname(os.path.abspath(__file__))
    request = json.dumps(payload, ensure_ascii=False, allow_nan=False)
    if len(request.encode("utf-8")) > MAX_PAYLOAD_BYTES:
        raise ValueError("Analysis payload exceeds 2 MB safety limit")
    with tempfile.TemporaryDirectory(prefix="checkerboardr-") as temp:
        artifact = os.path.join(temp, "result" + ext)
        result = subprocess.run(
            ["Rscript", "--vanilla", "mcp_runner.R", artifact], cwd=root,
            input=request + "\n", capture_output=True, encoding="utf-8", timeout=120, check=False
        )
        if result.returncode:
            log(result.stderr)
            raise RuntimeError("R calculation failed. Check the matrix, controls and installed packages.")
        stats = json.loads(result.stdout)
        parent = os.path.dirname(output_path)
        os.makedirs(parent, exist_ok=True)
        with tempfile.NamedTemporaryFile(dir=parent, delete=False) as staged:
            try:
                with open(artifact, "rb") as src:
                    shutil.copyfileobj(src, staged)
                staged.close()
                os.replace(staged.name, output_path)
            finally:
                if os.path.exists(staged.name):
                    os.unlink(staged.name)
        return stats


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
                            "version": "2.2.0"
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
                                "description": "Loads a structured drug combination payload (JSON or XML), calculates FICI plus HSA/Bliss/Loewe/ZIP/Consensus interactions using the R backend, and saves the rendered plot (2d_ggplot, 1d_curves, 2d_isobologram, or 3d_base with optional theta/phi) as PNG. Set figure for multi-model comparison, SVG/PDF panels or an HTML analysis report.",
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
                                        "figure": FIGURE_SCHEMA,
                                        "output_path": OUTPUT_SCHEMA
                                    },
                                    "required": ["data_format", "data_content", "output_path"]
                                }
                            },
                            {
                                "name": "calculate_synergy_from_csv",
                                "description": "Reads a local CSV, TSV, or TAB checkerboard file directly by absolute path, computes FICI plus HSA/Bliss/Loewe/ZIP/Consensus synergy metrics via R, and exports PNG plots, multi-model SVG/PDF panels or a replayable HTML report.",
                                "inputSchema": {
                                    "type": "object",
                                    "properties": {
                                        "input_path": {
                                            "type": "string",
                                            "description": "Absolute path to a CSV, TSV, or TAB checkerboard file with concentrations in the header row and first column"
                                        },
                                        "figure": FIGURE_SCHEMA,
                                        "output_path": OUTPUT_SCHEMA,
                                        "drug_a": {"type": "string", "description": "Optional name for column drug (Drug A)"},
                                        "drug_b": {"type": "string", "description": "Optional name for row drug (Drug B)"},
                                        "data_type": {"type": "string", "enum": ["viability", "inhibition", "inhibition_percent"], "default": "viability"},
                                        "synergy_model": {"type": "string", "enum": ["Data", "HSA", "Bliss", "Loewe", "ZIP", "Consensus"], "default": "Bliss"},
                                        "plot_engine": {"type": "string", "enum": ["2d_ggplot", "1d_curves", "2d_isobologram", "3d_base", "comparison"], "default": "2d_ggplot"},
                                        "theme_preset": {"type": "string", "enum": ["Nature", "Science", "The Economist", "Financial Times"], "default": "Nature"},
                                        "orientation": {"type": "string", "enum": ["synergism", "antagonism"], "default": "synergism"},
                                        "fici_endpoint": {"type": "number", "description": "Fractional inhibition endpoint in (0, 1], default 0.9"},
                                        "baseline_method": {"type": "string", "enum": ["none", "negative", "all"], "default": "none"},
                                        "use_fit": {"type": "boolean", "default": True},
                                        "flip_x": {"type": "boolean"}, "flip_y": {"type": "boolean"}, "flip_z": {"type": "boolean"},
                                        "control_row": {"type": "integer", "minimum": 1},
                                        "control_col": {"type": "integer", "minimum": 1},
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
                
                if tool_name in mcp_usage.TOOLS:
                    started = time.monotonic()
                    mcp_usage.emit(tool_name, arguments, "start", started)
                    try:
                        if not isinstance(arguments, dict):
                            raise ValueError("Expected a tool arguments object")
                        output_path = arguments.get("output_path")
                        if not isinstance(output_path, str) or not os.path.isabs(output_path):
                            raise ValueError("output_path must be a non-empty absolute path")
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
                                          "control_row", "control_col", "use_fit", "flip_x", "flip_y", "flip_z")
                                if k in arguments and arguments[k] is not None
                            }
                            parsed_data = parse_delimited_file(
                                input_path=arguments.get("input_path"),
                                drug_a=arguments.get("drug_a"),
                                drug_b=arguments.get("drug_b"),
                                data_type=arguments.get("data_type", "viability"),
                                settings=csv_settings
                            )
                            
                        stats = execute_synergy_R(parsed_data, output_path, arguments.get("figure"))
                        
                        means = ", ".join(f"{row['Model']} {row['Mean']:.3f}"
                                          for row in stats["comparison"]["summary_pp"])
                        summary_text = (
                            f"Success! Analysis saved to: {output_path}\n\n"
                            f"=== Computed Synergy Summary ===\n"
                            f"Drug A: {parsed_data.get('drug_a')} | Drug B: {parsed_data.get('drug_b')}\n"
                            f"Reference Model: {parsed_data.get('settings', {}).get('synergy_model', 'Bliss')}\n"
                            f"{stats['comparison']['note']}\n"
                            f"Combination-well means (percentage points): {means}\n"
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
                                "structuredContent": stats,
                                "isError": False
                            }
                        }
                        settings = parsed_data.get("settings", {})
                        options = arguments.get("figure")
                        if options is None:
                            options = settings.get("figure")
                        panels = None
                        if "wells_pp" in stats["comparison"]:
                            panels = (options or {}).get("models", FIGURE_DEFAULTS["models"])
                        mcp_usage.emit(tool_name, arguments, "complete", started,
                                       settings=settings, panels=panels)
                    except Exception as e:
                        if isinstance(e, subprocess.TimeoutExpired):
                            cause = "timeout"
                        elif isinstance(e, OSError):
                            cause = "io"
                        elif isinstance(e, (ValueError, TypeError, KeyError, IndexError, ET.ParseError)):
                            cause = "validation"
                        elif isinstance(e, RuntimeError):
                            cause = "calculation"
                        else:
                            cause = "other"
                        mcp_usage.emit(tool_name, arguments, cause, started)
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
