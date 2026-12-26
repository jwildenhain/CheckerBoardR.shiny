"""Best-effort local MCP counters. No network credentials or request payloads."""
import json
import os
import re
import socket
import time

SOCKET = "/run/checkerboardr-metrics.sock"
TOOLS = ("calculate_synergy_mcp", "calculate_synergy_from_csv")
MODELS = ("Bliss", "Loewe", "HSA", "ZIP", "Consensus", "Data")
FORMATS = ("html", "svg", "png", "pdf")
ENGINES = ("2d_ggplot", "1d_curves", "2d_isobologram", "3d_base", "comparison")
OUTCOMES = ("start", "complete", "validation", "timeout", "calculation", "io", "other")


def category(value, choices):
    return value if isinstance(value, str) and value in choices else "unknown"


def clean(record):
    """Rebuild from finite vocabularies on both sides of the socket."""
    tool = record["tool"]
    outcome = record["outcome"]
    if tool not in TOOLS or outcome not in OUTCOMES:
        raise ValueError("Unrecognized MCP event")
    client = record.get("client", "")
    event = dict(tool=tool, outcome=outcome,
                 client=client if re.fullmatch("[a-f0-9]{32}", client) else "",
                 usage_source=category(record.get("usage_source"), ("production", "verification")),
                 input_format=category(record.get("input_format"), ("csv", "json", "xml")),
                 output_format=category(record.get("output_format"), FORMATS))
    if outcome != "start":
        event["duration_ms"] = max(1, min(300000, int(record["duration_ms"])))
    if outcome == "complete":
        event["model"] = category(record.get("model"), MODELS)
        event["plot_engine"] = category(record.get("plot_engine"), ENGINES)
        panels = record.get("panels", [])
        event["panels"] = [m for m in MODELS[:-1] if isinstance(panels, list) and m in panels]
    return event


def emit(tool, arguments, outcome, started, *, settings=None, panels=None):
    # A missing/overloaded relay should never delay an analysis or its response.
    try:
        if (os.environ.get("CHECKERBOARDR_MCP_ANALYTICS", "").lower() in ("off", "false", "0")
                or not hasattr(socket, "AF_UNIX") or not os.path.exists(SOCKET)):
            return
        args = arguments if isinstance(arguments, dict) else {}
        path = args.get("output_path")
        ext = os.path.splitext(path)[1][1:].lower() if isinstance(path, str) else ""
        settings = settings or {}
        record = clean(dict(
            tool=tool, outcome=outcome, duration_ms=round((time.monotonic() - started) * 1000),
            client=os.environ.get("CHECKERBOARDR_MCP_CLIENT_ID", ""),
            usage_source="verification" if os.environ.get("CHECKERBOARDR_MCP_VERIFY") == "1" else "production",
            input_format="csv" if tool == TOOLS[1] else args.get("data_format"),
            output_format=ext, model=settings.get("synergy_model", "Bliss"),
            plot_engine="comparison" if panels else settings.get("plot_engine", "2d_ggplot"),
            panels=panels))
        with socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM) as channel:
            channel.setblocking(False)
            channel.sendto(json.dumps(record).encode(), SOCKET)
    except Exception:
        # Never log user inputs or corrupt JSON-RPC on stdout.
        pass
