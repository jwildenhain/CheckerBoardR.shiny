"""Local systemd datagram receiver for the shared ChemGrid GA4 property."""
import hashlib
import hmac
import http.client
import json
import os
from pathlib import Path
import secrets
import socket
import sys
import time
from urllib.parse import urlencode

from mcp_usage import clean


def payload(record, salt):
    event = clean(record)
    outcome = event.pop("outcome")
    client = event.pop("client") or "installation"
    digest = hmac.digest(salt, client.encode(), hashlib.sha256).hex()
    params = dict(app_name="checkerboardr", interface="mcp", engagement_time_msec=1,
                  session_id=int(time.time() // 1800) * 1800, **event)
    events = []
    if outcome == "start":
        events.append(dict(name="mcp_usage_start", params=params))
    elif outcome == "complete":
        panels = params.pop("panels")
        if panels:
            params["panel_models"] = ",".join(panels)
        events.append(dict(name="mcp_usage_complete", params=params))
        # Count the latency once, on the terminal event, never the companion file.
        file_params = {k: v for k, v in params.items() if k != "duration_ms"}
        events.append(dict(name="mcp_usage_file", params=file_params))
    else:
        params["failure_category"] = outcome
        events.append(dict(name="mcp_usage_failed", params=params))
    return dict(client_id=f"{int(digest[:8], 16)}.{int(digest[8:16], 16)}",
                non_personalized_ads=True, events=events)


def send(body, measurement, secret):
    # Fixed host, no redirects, no retry that could duplicate a counted action.
    query = urlencode(dict(measurement_id=measurement, api_secret=secret))
    conn = http.client.HTTPSConnection("www.google-analytics.com", timeout=3)
    try:
        conn.request("POST", "/mp/collect?" + query, json.dumps(body).encode(),
                     {"Content-Type": "application/json"})
        response = conn.getresponse()
        if not 200 <= response.status < 300:
            raise OSError("GA4 request failed")
    finally:
        conn.close()


def main():
    measurement = os.environ.get("GA4_MEASUREMENT_ID")
    secret = os.environ.get("GA4_API_SECRET")
    if not measurement or not secret:
        sys.exit("Missing GA4 service configuration")
    salt_file = Path(os.environ["STATE_DIRECTORY"]) / "client-salt"
    if not salt_file.exists():
        salt_file.write_bytes(secrets.token_bytes(32))
    salt = salt_file.read_bytes()
    if len(salt) != 32:
        sys.exit("Invalid analytics state")
    with socket.socket(fileno=3) as channel:
        while True:
            raw = channel.recv(1025)
            try:
                if len(raw) > 1024:
                    raise ValueError()
                body = payload(json.loads(raw), salt)
                send(body, measurement, secret)
                print("GA4 accepted HTTP request:", ",".join(e["name"] for e in body["events"]), flush=True)
            except Exception:
                # Exception texts can include the request URL or private data.
                print("Dropped an invalid or undeliverable analytics message", file=sys.stderr)


if __name__ == "__main__":
    main()
