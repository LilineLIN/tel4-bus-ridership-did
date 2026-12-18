"""Download public URA source files; keep hashes and public source metadata.

Run with Python 3. Uses only the standard library. Cached files are not replaced.
The API's temporary signed links are used in memory and are not stored.
"""

from datetime import datetime
from hashlib import sha256
from pathlib import Path
from urllib.request import Request, urlopen
from zoneinfo import ZoneInfo
import json

ROOT = Path(__file__).resolve().parents[1]
RAW = ROOT / "data" / "raw"
META = ROOT / "metadata"
DATASETS = [
    ("d_a8c3546b26712e35021f3a681d0353ae", "MasterPlan2025LandUseLayer.geojson",
     "URA Master Plan 2025 Land Use Layer", "Planned land-use context; postdates TEL4 opening"),
    ("d_2c06c9fe8ae724b5d33efa1f203e2c38", "MasterPlan2025RailStationLayer.geojson",
     "URA Master Plan 2025 Rail Station Layer", "Indicative station outlines; filter to LTA-confirmed TEL4 stations"),
    ("d_8594ae9ff96d0c708bc2af633048edfb", "MasterPlan2019SubzoneBoundary.geojson",
     "URA Master Plan 2019 Subzone Boundary (No Sea)", "Geographic orientation only; not the treatment boundary"),
]


def fetch(url):
    return urlopen(Request(url, headers={"User-Agent": "A5302-research-data-check/1.0"}), timeout=90)


def main():
    RAW.mkdir(parents=True, exist_ok=True)
    META.mkdir(parents=True, exist_ok=True)
    manifest_path = META / "sources.json"
    previous = json.loads(manifest_path.read_text()) if manifest_path.exists() else []
    previous = {x["dataset_id"]: x for x in previous}
    records = []
    for dataset_id, filename, title, role in DATASETS:
        destination = RAW / filename
        if not destination.exists():
            api = f"https://api-open.data.gov.sg/v1/public/api/datasets/{dataset_id}/poll-download"
            with fetch(api) as response:
                payload = json.load(response)
            if payload.get("code") != 0 or not payload.get("data", {}).get("url"):
                raise RuntimeError(f"Dataset not ready: {dataset_id}; code={payload.get('code')}")
            print(f"Downloading {title}", flush=True)
            part = destination.with_suffix(".geojson.part")
            with fetch(payload["data"]["url"]) as response, part.open("wb") as output:
                while block := response.read(1024 * 1024):
                    output.write(block)
            # Check the payload before giving it the final source filename.
            with part.open() as source:
                geo = json.load(source)
            if geo.get("type") != "FeatureCollection" or not geo.get("features"):
                raise RuntimeError(f"Invalid source GeoJSON: {dataset_id}")
            part.rename(destination)
            downloaded_at = datetime.now(ZoneInfo("Asia/Singapore")).isoformat()
        else:
            downloaded_at = previous.get(dataset_id, {}).get("downloaded_at_sgt", "cached; earlier date unknown")
        checksum = sha256()
        with destination.open("rb") as source:
            for block in iter(lambda: source.read(1024 * 1024), b""):
                checksum.update(block)
        records.append({
            "dataset_id": dataset_id, "title": title, "role": role,
            "public_source_url": f"https://data.gov.sg/datasets/{dataset_id}/view",
            "local_file": str(destination.relative_to(ROOT)),
            "downloaded_at_sgt": downloaded_at,
            "bytes": destination.stat().st_size, "sha256": checksum.hexdigest(),
            "licence": "Singapore Open Data Licence; attribute URA and data.gov.sg",
        })
        manifest_path.write_text(json.dumps(records, indent=2) + "\n")
        print(f"Ready: {filename} ({destination.stat().st_size:,} bytes)", flush=True)


if __name__ == "__main__":
    main()
