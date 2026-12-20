"""Build the daily series and a raster visit map from one private snapshot."""
import argparse
import base64
import csv
import json
import math
import os
import ssl
import struct
import subprocess
import tempfile
from collections import Counter, defaultdict
from datetime import date, datetime, time, timedelta, timezone
from pathlib import Path
from urllib.error import HTTPError
from urllib.parse import urlencode
from urllib.request import Request, urlopen
from zoneinfo import ZoneInfo

from geonamescache import GeonamesCache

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


def read_visits(token, cutoff):
    end = cutoff.astimezone(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    field = {"fieldPath": "visited_at"}
    query = {
        "from": [{"collectionId": "homepage_pageviews"}],
        "select": {"fields": [{"fieldPath": name} for name in
                              ("visited_at", "latitude", "longitude", "country", "region")]},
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
            fields = doc["fields"]
            codes = tuple(fields.get(k, {}).get("stringValue", "").upper()
                          for k in ("country", "region"))
            yield fields["visited_at"]["timestampValue"], location(fields), codes
        if len(docs) < BATCH:
            return
        query["startAt"] = {"before": False, "values": [
            docs[-1]["fields"]["visited_at"], {"referenceValue": docs[-1]["name"]}]}


def location(fields):
    """Missing or invalid geography must not exclude a visit from the time series."""
    coords = []
    for key, limit in (("latitude", 90), ("longitude", 180)):
        cell = fields.get(key, {})
        value = cell.get("doubleValue", cell.get("integerValue"))
        try:
            coordinate = float(value)
        except (TypeError, ValueError):
            return None
        if not -limit <= coordinate <= limit:
            return None
        coords.append(round(coordinate, 1))
    return tuple(coords) if any(coords) else None


def place_labels(groups):
    """Match rounded points locally. Only names from GeoNames enter the feed."""
    geo = GeonamesCache()
    countries = geo.get_countries()
    states = geo.get_us_states()
    cities = defaultdict(list)
    for city in geo.get_cities().values():
        cities[city["countrycode"]].append(city)
    for (lat, lon), codes in groups:
        (country, region), _ = codes.most_common(1)[0]
        name = countries.get(country, {}).get("name", "Unknown location")
        state = states.get(region) if country == "US" else None
        if country in ("HK", "SG", "MO"):
            yield name
            continue
        # Prefer a regional center within 10 km, otherwise the nearest
        # city within 25 km. Never cross a known country or US state border.
        nearby = []
        for city in cities[country]:
            if state and city["admin1code"] != region:
                continue
            dy = city["latitude"] - lat
            dx = (city["longitude"] - lon + 180) % 360 - 180
            distance = 111.2 * math.hypot(dy, dx * math.cos(math.radians(lat)))
            if distance <= 25:
                nearby.append((max(10, distance), -city["population"], city["name"]))
        if nearby:
            area = region if state else name
            yield f"{min(nearby)[2]} area, {area}"
        else:
            yield state["name"] + ", US" if state else name


def render_map(private, locations):
    # Publish the same grouped counts used for the image, with pixel positions
    # from the actual graphics device. No event times or raw coordinates.
    if not locations:
        raise ValueError("No usable locations in the visit history")
    source, image, pixels = private / "points.csv", private / "markers.png", private / "pixels.csv"
    groups = sorted(locations.items(), key=lambda g: (-g[1].total(), g[0]))
    with source.open("w", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(("lat", "lon", "visits"))
        for (lat, lon), codes in groups:
            writer.writerow((lat, lon, codes.total()))
    subprocess.run(["Rscript", "--vanilla", Path(__file__).with_name("map.R"),
                    source, image, pixels], check=True)
    png = image.read_bytes()
    if (len(png) < 33 or not png.startswith(b"\x89PNG\r\n\x1a\n")
            or struct.unpack_from(">II", png, 16) != (2048, 858)
            or not png.endswith(b"IEND\xaeB`\x82")):
        raise ValueError("Invalid map image")
    points = []
    with pixels.open() as stream:
        for row, label, (_, codes) in zip(csv.DictReader(stream), place_labels(groups), groups, strict=True):
            x, y, r = (float(row[key]) for key in ("x", "y", "r"))
            if not (0 <= x <= 2048 and 0 <= y <= 858 and 0 < r <= 52 and label):
                raise ValueError("Invalid map marker")
            points.append(dict(x=x, y=y, r=r, label=label, visits=codes.total()))
    return {"mapped": sum(p["visits"] for p in points), "points": points,
            "png": base64.b64encode(png).decode("ascii")}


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
    locations = defaultdict(Counter)
    OUTPUT.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as private:
        source = Path(private) / "times.csv"
        with source.open("w", newline="") as f:
            writer = csv.writer(f)
            writer.writerow(["visited_at"])
            for stamp, point, codes in read_visits(token, cutoff):
                instant = datetime.fromisoformat(stamp.replace("Z", "+00:00"))
                day = instant.astimezone(PACIFIC).date()
                if not START <= day < stop:
                    raise ValueError("Pageview outside observation window")
                counts[day] += 1
                if point is not None:
                    locations[point][codes] += 1
                writer.writerow([stamp])
        if not counts or min(counts) != START:
            raise ValueError("Missing launch history")
        markers = render_map(Path(private), locations)
        result = Path(private) / "daily.json"
        subprocess.run(["Rscript", "--vanilla", Path(__file__).with_name("fit.R"),
                        source, result, stop.isoformat()], check=True)
        data = json.loads(result.read_text())
        validate(data, counts, stop)
        if markers["mapped"] > data["count"]:
            raise ValueError("Location count exceeds total pageviews")
        data["map"] = markers
        print(f"Mapped {markers['mapped']} of {data['count']} pageviews through {data['asOf']}.")
        with tempfile.NamedTemporaryFile(mode="w", dir=OUTPUT.parent, delete=False) as out:
            json.dump(data, out, separators=(",", ":"), allow_nan=False)
            out.write("\n")
        Path(out.name).replace(OUTPUT)


if __name__ == "__main__":
    main()
