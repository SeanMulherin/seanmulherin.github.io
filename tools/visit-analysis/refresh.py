"""Generate a public daily series from private Firestore event times."""
import argparse
import csv
import json
import math
import os
import ssl
import subprocess
import tempfile
from collections import Counter
from datetime import date, datetime, time, timedelta, timezone
from pathlib import Path
from urllib.error import HTTPError
from urllib.parse import urlencode
from urllib.request import Request, urlopen
from zoneinfo import ZoneInfo

PACIFIC = ZoneInfo("America/Los_Angeles")
START = date(2026, 11, 18)
ROOT = Path(__file__).resolve().parents[2]
OUTPUT = ROOT / "assets/data/visit-analysis.json"
AUDIENCE = ("//iam.googleapis.com/projects/884520998565/locations/global/"
            "workloadIdentityPools/homepage-visit-analysis/providers/github")
DATABASE = "projects/portfolio-blog-f49c1/databases/(default)"
BATCH = 500


def request(url, *, token=None, payload=None):
    headers = {"Content-Type": "application/json"}
    if token:
        headers["Authorization"] = "Bearer " + token
    body = None if payload is None else json.dumps(payload).encode()
    context = ssl.create_default_context()
    if not context.get_ca_certs() and Path("/etc/ssl/cert.pem").is_file():
        context.load_verify_locations("/etc/ssl/cert.pem")
    try:
        with urlopen(Request(url, data=body, headers=headers), timeout=60,
                     context=context) as response:
            return json.load(response)
    except HTTPError as error:
        # Do not log URLs, credentials or Firestore response bodies.
        raise RuntimeError(f"Request to {Request(url).host} returned HTTP {error.code}") from None


def cloud_token():
    url = os.environ["ACTIONS_ID_TOKEN_REQUEST_URL"]
    url += ("&" if "?" in url else "?") + urlencode({"audience": "https:" + AUDIENCE})
    jwt = request(url, token=os.environ["ACTIONS_ID_TOKEN_REQUEST_TOKEN"])["value"]
    return request("https://sts.googleapis.com/v1/token", payload={
        "audience": AUDIENCE,
        "grantType": "urn:ietf:params:oauth:grant-type:token-exchange",
        "requestedTokenType": "urn:ietf:params:oauth:token-type:access_token",
        "subjectTokenType": "urn:ietf:params:oauth:token-type:jwt",
        "scope": "https://www.googleapis.com/auth/datastore",
        "subjectToken": jwt,
    })["access_token"]


def read_times(token, cutoff):
    end = cutoff.astimezone(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    field = {"fieldPath": "visited_at"}
    query = {
        "from": [{"collectionId": "homepage_pageviews"}],
        "select": {"fields": [field]},
        "where": {"fieldFilter": {"field": field, "op": "LESS_THAN",
                                  "value": {"timestampValue": end}}},
        "orderBy": [{"field": f, "direction": "ASCENDING"}
                    for f in (field, {"fieldPath": "__name__"})],
        "limit": BATCH,
    }
    body = {"structuredQuery": query}
    seen = set()
    while True:
        page = request(f"https://firestore.googleapis.com/v1/{DATABASE}/documents:runQuery",
                       token=token, payload=body)
        if not isinstance(page, list) or not page or any("error" in row for row in page):
            raise ValueError("Incomplete Firestore response")
        body.setdefault("readTime", page[-1]["readTime"])
        docs = [r["document"] for r in page if "document" in r]
        for doc in docs:
            if doc["name"] in seen:
                raise ValueError("Duplicate document in pageview query")
            seen.add(doc["name"])
            yield doc["fields"]["visited_at"]["timestampValue"]
        if len(docs) < BATCH:
            return
        query["startAt"] = {"before": False, "values": [
            docs[-1]["fields"]["visited_at"], {"referenceValue": docs[-1]["name"]}]}


def validate(data, counts, stop):
    """Reject extra fields, missing days and inconsistent statistics before publication."""
    if set(data) != {"asOf", "count", "rmse", "history"}:
        raise ValueError("Unexpected output fields")
    history = data["history"]
    if (data["asOf"] != (stop - timedelta(days=1)).isoformat()
            or len(history) != (stop - START).days or data["count"] != sum(counts.values())):
        raise ValueError("Incomplete date range or count")
    for i, row in enumerate(history):
        day = START + timedelta(days=i)
        if (set(row) != {"date", "actual", "fitted", "lower", "upper"}
                or row["date"] != day.isoformat() or row["actual"] != counts[day]
                or any(not math.isfinite(row[k]) or row[k] < 0 for k in ("lower", "upper", "fitted"))
                or row["lower"] > row["upper"]):
            raise ValueError("Invalid daily result")
    rmse = math.sqrt(sum((r["actual"] - r["fitted"])**2 for r in history) / len(history))
    if not math.isclose(data["rmse"], rmse, abs_tol=1e-7):
        raise ValueError("RMSE mismatch")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--account", help="Use a local gcloud account instead of GitHub OIDC")
    args = parser.parse_args()
    stop = datetime.now(PACIFIC).date()
    cutoff = datetime.combine(stop, time.min, tzinfo=PACIFIC)
    token = (subprocess.run(["gcloud", "auth", "print-access-token", "--quiet",
                             "--account", args.account], capture_output=True, check=True,
                            text=True, timeout=60).stdout.strip() if args.account else cloud_token())
    counts = Counter()
    OUTPUT.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as private:
        source = Path(private) / "times.csv"
        with source.open("w", newline="") as f:
            writer = csv.writer(f)
            writer.writerow(["visited_at"])
            for stamp in read_times(token, cutoff):
                instant = datetime.fromisoformat(stamp.replace("Z", "+00:00"))
                day = instant.astimezone(PACIFIC).date()
                if not START <= day < stop:
                    raise ValueError("Pageview outside observation window")
                counts[day] += 1
                writer.writerow([stamp])
        if not counts or min(counts) != START:
            raise ValueError("Missing launch history")
        result = Path(private) / "daily.json"
        subprocess.run(["Rscript", "--vanilla", Path(__file__).with_name("fit.R"),
                        source, result, stop.isoformat()], check=True)
        data = json.loads(result.read_text())
        validate(data, counts, stop)
        with tempfile.NamedTemporaryFile(mode="w", dir=OUTPUT.parent, delete=False) as out:
            json.dump(data, out, separators=(",", ":"), allow_nan=False)
            out.write("\n")
        Path(out.name).replace(OUTPUT)


if __name__ == "__main__":
    main()
