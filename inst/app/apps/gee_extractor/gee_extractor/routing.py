"""FROM/TO topology from saved HydroBASINS boundaries, without Earth Engine calls."""
from __future__ import annotations

import csv
import hashlib
import io
import json

from fastapi import HTTPException

from gee_extractor.core.storage import get_job_dir, load_state


def routing_from_geojson(data: dict, expected_outlet: int | None = None) -> dict:
    """Keep internal links; retain the external NEXT_DOWN in a separate outlet record."""
    basins = {}
    for feature in data.get("features", []):
        props = feature["properties"]
        try:
            hybas = int(props["HYBAS_ID"])
            ws_id = int(props.get("WS_ID", hybas))
            downstream = int(props["NEXT_DOWN"])
            if any(float(value) != integer for value, integer in
                   [(props["HYBAS_ID"], hybas), (props.get("WS_ID", hybas), ws_id),
                    (props["NEXT_DOWN"], downstream)]):
                raise ValueError("Non-integer identifier")
        except (KeyError, TypeError, ValueError, OverflowError) as exc:
            raise ValueError("HydroBASINS routing requires integer HYBAS_ID, WS_ID and NEXT_DOWN.") from exc
        if hybas <= 0 or ws_id <= 0 or downstream < 0 or hybas in basins:
            raise ValueError("Invalid or duplicate HydroBASINS identifier.")
        basins[hybas] = (ws_id, downstream)
    if not basins or len({value[0] for value in basins.values()}) != len(basins):
        raise ValueError("Routing requires non-empty catchments with unique WS_ID values.")

    links = []; outlets = []
    for hybas, (ws_id, downstream) in sorted(basins.items()):
        if downstream in basins:
            links.append({"FROM": ws_id, "TO": basins[downstream][0]})
        else:
            outlets.append({"WS_ID": ws_id, "HYBAS_ID": hybas, "NEXT_DOWN": downstream})
    # Walk each chain: a cycle must never reach the app's upstream traversal.
    for start in basins:
        seen = set(); node = start
        while node in basins:
            if node in seen:
                raise ValueError("HydroBASINS routing contains a cycle or self-link.")
            seen.add(node)
            node = basins[node][1]
    if len(outlets) != 1:
        raise ValueError("Expected one connected upstream domain with one outlet.")
    if expected_outlet is not None and outlets[0]["HYBAS_ID"] != int(expected_outlet):
        raise ValueError("Routing outlet does not match the selected HydroBASINS basin.")
    return {"links": links, "outlets": outlets, "catchment_count": len(basins),
            "link_count": len(links), "outlet_ws_id": outlets[0]["WS_ID"],
            "method": "HydroBASINS NEXT_DOWN; internal links only, external outlet recorded separately"}


def routing_csv(network: dict, outlets: bool = False) -> str:
    """Serialize exact integer identifiers, including header-only single-basin topology."""
    stream = io.StringIO()
    writer = csv.DictWriter(stream, fieldnames=["WS_ID", "HYBAS_ID", "NEXT_DOWN"] if outlets else ["FROM", "TO"])
    writer.writeheader()
    writer.writerows(network["outlets" if outlets else "links"])
    return stream.getvalue()


def job_routing(job_id: str) -> dict:
    """Read new or legacy jobs from their saved full-resolution subcatchments."""
    if len(job_id) != 32 or any(c not in "0123456789abcdef" for c in job_id):
        raise HTTPException(status_code=400, detail="Invalid job ID")
    if load_state(job_id) is None:
        raise HTTPException(status_code=404, detail="Job not found")
    root = get_job_dir(job_id)
    candidates = [root / "spatial/source/Upstream_HydroBASINS.geojson",
                  root / "raw/Upstream_HydroBASINS.geojson"]
    source = next((path for path in candidates if path.exists()), None)
    if source is None:
        raise HTTPException(status_code=404, detail="Saved HydroBASINS subcatchments are not available for routing.")
    manifest_path = root / "spatial/app_manifest.json"
    selection = json.loads(manifest_path.read_text()).get("selection", {}) if manifest_path.exists() else {}
    try:
        network = routing_from_geojson(json.loads(source.read_text()), selection.get("seed_hybas_id"))
    except ValueError as exc:
        raise HTTPException(status_code=422, detail=str(exc)) from exc
    network.update(source=str(source.relative_to(root)), source_sha256=hashlib.sha256(source.read_bytes()).hexdigest())
    return network
