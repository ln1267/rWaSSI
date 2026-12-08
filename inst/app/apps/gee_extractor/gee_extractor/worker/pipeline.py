from __future__ import annotations

from dataclasses import dataclass
from datetime import date, timedelta
import json
from pathlib import Path
import re

import numpy as np
import pandas as pd
from PIL import Image

from gee_extractor.core.config import settings
from gee_extractor.core.models import ExtractionRequest
from gee_extractor.core.storage import append_log, get_raw_dir


SOIL_BAND_NAMES = [
    "UZTWM",
    "UZFWM",
    "UZK",
    "ZPERC",
    "REXP",
    "LZTWM",
    "LZFSM",
    "LZFPM",
    "LZSK",
    "LZPK",
    "PFREE",
]

NLCD_CLASS_LABELS = {
    11: "Open Water",
    12: "Perennial Ice/Snow",
    21: "Developed, Open Space",
    22: "Developed, Low Intensity",
    23: "Developed, Medium Intensity",
    24: "Developed, High Intensity",
    31: "Barren Land",
    41: "Deciduous Forest",
    42: "Evergreen Forest",
    43: "Mixed Forest",
    51: "Dwarf Scrub",
    52: "Shrub/Scrub",
    71: "Grassland/Herbaceous",
    72: "Sedge/Herbaceous",
    73: "Lichens",
    74: "Moss",
    81: "Pasture/Hay",
    82: "Cultivated Crops",
    90: "Woody Wetlands",
    95: "Emergent Herbaceous Wetlands",
}


@dataclass
class ResolvedAssets:
    in_usa: bool
    soil_image_id: str
    impervious_image_id: str
    lai_asset_id: str
    lai_asset_type: str
    lai_band: str


def _log(job_id: str, message: str) -> None:
    append_log(job_id, message)


def _resolve_asset(asset_override: str, setting_value: str) -> str:
    asset_override = (asset_override or "").strip()
    if asset_override:
        return asset_override
    return (setting_value or "").strip()


def _is_point_in_usa(ee: object, latitude: float, longitude: float) -> bool:
    point = ee.Geometry.Point([longitude, latitude])
    collection = ee.FeatureCollection(settings.usa_boundary_collection_id)
    usa = collection.filter(ee.Filter.eq(settings.usa_boundary_name_field, settings.usa_boundary_name_value))
    return int(usa.filterBounds(point).size().getInfo()) > 0


def _get_asset_type(ee: object, asset_id: str) -> str:
    asset_id = asset_id.strip()
    if not asset_id:
        return ""

    try:
        info = ee.data.getAsset(asset_id)
        asset_type = (info or {}).get("type", "")
        if asset_type in {"IMAGE", "IMAGE_COLLECTION"}:
            return asset_type
    except Exception:
        pass

    try:
        ee.ImageCollection(asset_id).limit(1).size().getInfo()
        return "IMAGE_COLLECTION"
    except Exception:
        pass

    try:
        ee.Image(asset_id).bandNames().size().getInfo()
        return "IMAGE"
    except Exception as exc:
        raise RuntimeError(f"Could not determine asset type for `{asset_id}`.") from exc


def _resolve_runtime_assets(ee: object, request: ExtractionRequest, job_id: str) -> ResolvedAssets:
    in_usa = _is_point_in_usa(ee, request.latitude, request.longitude)

    soil_default = settings.usa_soil_image_id if in_usa and settings.usa_soil_image_id else settings.soil_image_id
    soil_image_id = _resolve_asset(request.assets.soil_image_id, soil_default)
    impervious_default = settings.usa_nlcd_collection_id if in_usa and settings.usa_nlcd_collection_id else settings.impervious_image_id
    impervious_image_id = _resolve_asset(request.assets.impervious_image_id, impervious_default)

    lai_default = settings.usa_lai_image_id if in_usa and settings.usa_lai_image_id else settings.lai_collection_id
    lai_asset_id = _resolve_asset(request.assets.lai_collection_id, lai_default)
    lai_band = _resolve_asset(request.assets.lai_band, settings.lai_band)
    lai_asset_type = _get_asset_type(ee, lai_asset_id) if lai_asset_id else ""

    _log(
        job_id,
        "Asset selection: "
        f"in_usa={in_usa}, "
        f"soil={soil_image_id or 'none'}, "
        f"lai={lai_asset_id or 'none'} ({lai_asset_type or 'n/a'}), "
        f"impervious={impervious_image_id or 'none'}",
    )

    return ResolvedAssets(
        in_usa=in_usa,
        soil_image_id=soil_image_id,
        impervious_image_id=impervious_image_id,
        lai_asset_id=lai_asset_id,
        lai_asset_type=lai_asset_type,
        lai_band=lai_band,
    )


def _normalize_soil_image(ee: object, image, job_id: str):
    band_names = ee.Image(image).bandNames().getInfo()
    if [str(name).upper() for name in band_names] == SOIL_BAND_NAMES:
        return ee.Image(image)

    generic = [f"b{i}" for i in range(1, len(SOIL_BAND_NAMES) + 1)]
    if [str(name).lower() for name in band_names] == generic:
        _log(job_id, "Renaming generic soil bands b1-b11 to SAC-SMA parameter names.")
        return ee.Image(image).rename(SOIL_BAND_NAMES)

    return ee.Image(image)


def _normalize_impervious_image(ee: object, image, job_id: str):
    image = ee.Image(image)
    band_names = [str(name) for name in image.bandNames().getInfo()]
    if "change_year_index" in band_names:
        _log(job_id, "Converting GAIA change_year_index to built-up fraction mask (change_year_index > 0, unmask 0).")
        return image.select(["change_year_index"]).gt(0).unmask(0).rename(["impervious"]).toFloat()
    return image


def _load_nlcd_image(ee: object, band_name: str, job_id: str):
    collection_id = (settings.usa_nlcd_collection_id or "").strip()
    if not collection_id:
        raise RuntimeError("USA_NLCD_COLLECTION_ID is not configured.")

    target_index = str(settings.usa_nlcd_year)
    image = ee.Image(ee.ImageCollection(collection_id).filter(ee.Filter.eq("system:index", target_index)).first())
    band_count = int(image.bandNames().size().getInfo())
    if band_count < 1:
        raise RuntimeError(f"NLCD image `{target_index}` was not found in {collection_id}.")
    _log(job_id, f"Using NLCD {target_index} band `{band_name}` from {collection_id}.")
    return image.select([band_name])


def _load_impervious_image(ee: object, resolved_assets: ResolvedAssets, job_id: str):
    asset_id = (resolved_assets.impervious_image_id or "").strip()
    if not asset_id:
        return None

    asset_type = _get_asset_type(ee, asset_id)
    if resolved_assets.in_usa and asset_type == "IMAGE_COLLECTION":
        image = _load_nlcd_image(ee, "impervious", job_id).divide(100).rename(["impervious"]).toFloat()
        return image

    return _normalize_impervious_image(ee, ee.Image(asset_id), job_id)


def _load_landcover_image(ee: object, resolved_assets: ResolvedAssets, job_id: str):
    if not resolved_assets.in_usa or not settings.usa_nlcd_collection_id:
        return None
    return _load_nlcd_image(ee, "landcover", job_id)


def _landcover_label(class_value: int) -> str:
    return NLCD_CLASS_LABELS.get(int(class_value), f"Class {int(class_value)}")


def _landcover_class_values(ee: object, landcover_image, geometry, scale_m: int, job_id: str) -> list[int]:
    histogram = (
        ee.Image(landcover_image)
        .rename(["landcover"])
        .reduceRegion(
            reducer=ee.Reducer.frequencyHistogram(),
            geometry=geometry,
            scale=scale_m,
            bestEffort=True,
            maxPixels=1_000_000_000,
        )
        .get("landcover")
    )
    values = histogram.getInfo() if histogram is not None else None
    if not values:
        return []
    classes = sorted(int(float(key)) for key, count in values.items() if float(count) > 0)
    _log(job_id, f"Land-cover classes in domain: {classes}")
    return classes


def _build_global_climate_collection(ee: object, start_iso: str, end_exclusive: str):
    chirps = ee.ImageCollection(settings.chirps_collection_id).filterDate(start_iso, end_exclusive).select(["precipitation"])
    era5 = ee.ImageCollection(settings.era5_land_daily_collection_id).filterDate(start_iso, end_exclusive).select(["temperature_2m"])
    joined = ee.Join.inner().apply(
        chirps,
        era5,
        ee.Filter.equals(leftField="system:time_start", rightField="system:time_start"),
    )

    def _merge_joined(feature):
        feature = ee.Feature(feature)
        chirps_img = ee.Image(feature.get("primary")).rename(["ppt"])
        era5_img = ee.Image(feature.get("secondary")).select(["temperature_2m"]).subtract(273.15).rename(["tmean"])
        return chirps_img.addBands(era5_img).copyProperties(chirps_img, ["system:time_start"])

    return ee.ImageCollection(joined.map(_merge_joined))


def _attach_mean_elevation(ee: object, zones, scale_m: int, job_id: str):
    dem_image_id = (settings.dem_image_id or "").strip()
    dem_band = (settings.dem_band or "").strip()
    if not dem_image_id or not dem_band:
        return zones

    _log(job_id, f"Computing mean elevation from {dem_image_id}:{dem_band} ...")
    dem = ee.Image(dem_image_id).select([dem_band])
    zonal = dem.reduceRegions(collection=zones, reducer=ee.Reducer.mean(), scale=scale_m)
    zonal = zonal.map(
        lambda f: ee.Feature(f)
        .set("Elev_m", ee.Number(f.get("mean")))
        .select(ee.Feature(f).propertyNames().remove("mean").add("Elev_m"))
    )
    _log(job_id, "Attached mean elevation to spatial units.")
    return zonal


def _lai_band_names_for_range(band_names: list[str], start_date: date, end_date: date) -> list[str]:
    selected: list[str] = []
    for band_name in band_names:
        match = re.fullmatch(r"LAI_(\d{4})_(\d{3})", str(band_name), flags=re.IGNORECASE)
        if match is None:
            continue
        year = int(match.group(1))
        doy = int(match.group(2))
        band_date = date(year, 1, 1) + timedelta(days=doy - 1)
        if start_date <= band_date <= end_date:
            selected.append(str(band_name))
    return selected


def _select_lai_image_bands(ee: object, image, start_date: date, end_date: date):
    image = ee.Image(image)
    band_names = image.bandNames().getInfo()
    selected = _lai_band_names_for_range(band_names, start_date, end_date)
    if len(selected) < 1:
        return None, []
    return image.select(selected), selected


def _safe_name(value: str) -> str:
    return re.sub(r"[^A-Za-z0-9_-]+", "_", value.strip()).strip("_")


def _collection_size(collection) -> int:
    return int(collection.size().getInfo())


def _date_chunks_by_year(start_date: date, end_date: date) -> list[tuple[date, date]]:
    chunks: list[tuple[date, date]] = []
    cursor = start_date
    while cursor <= end_date:
        year_end = date(cursor.year, 12, 31)
        chunk_end = min(year_end, end_date)
        chunks.append((cursor, chunk_end))
        cursor = chunk_end + timedelta(days=1)
    return chunks


def _initialize_ee(job_id: str) -> tuple[object, object]:
    try:
        import ee
    except Exception as exc:  # pragma: no cover - import error depends on env.
        raise RuntimeError("earthengine-api is not installed. Install requirements first.") from exc

    try:
        project = (settings.ee_project or "").strip() or None
        if settings.ee_use_service_account:
            key_file = (settings.ee_private_key_file or "").strip()
            account = (settings.ee_service_account_email or "").strip()
            if not key_file or not account:
                raise RuntimeError("Service account mode is enabled but EE credentials are missing in env settings.")
            credentials = ee.ServiceAccountCredentials(account, key_file)
            ee.Initialize(credentials, project=project)
            if project:
                _log(job_id, f"Initialized Earth Engine with service account credentials and project={project}.")
            else:
                _log(job_id, "Initialized Earth Engine with service account credentials.")
        else:
            ee.Initialize(project=project)
            if project:
                _log(job_id, f"Initialized Earth Engine with default credentials and project={project}.")
            else:
                _log(job_id, "Initialized Earth Engine with default credentials.")
    except Exception as exc:
        raise RuntimeError(
            "Earth Engine initialization failed. Run `earthengine authenticate`, set an Earth Engine-enabled project "
            "with `earthengine set_project <PROJECT_ID>`, or configure EE_PROJECT / service account env vars."
        ) from exc

    try:
        import geemap
    except Exception as exc:  # pragma: no cover - import error depends on env.
        raise RuntimeError("geemap is not installed. Install requirements first.") from exc

    return ee, geemap


def _hydrobasins_collection(ee: object, level: int):
    asset_id = settings.hydrobasins_template.format(level=level)
    return ee.FeatureCollection(asset_id)


def _pick_seed_basin(ee: object, basins, latitude: float, longitude: float):
    point = ee.Geometry.Point([longitude, latitude])
    candidates = (
        basins.filterBounds(point)
        .map(
            lambda f: f.set(
                {
                    "contains": f.geometry().contains(point, 1),
                    "area_m2": f.geometry().area(1),
                }
            )
        )
        .filter(ee.Filter.eq("contains", True))
        .sort("area_m2")
    )
    count = int(candidates.size().getInfo())
    if count < 1:
        raise RuntimeError("No HydroBASINS polygon contains the selected point.")
    return point, ee.Feature(candidates.first())


def _upstream_basins(ee: object, basins, seed_hybas_id, max_iter: int = 80):
    init_state = ee.Dictionary({"frontier": ee.List([seed_hybas_id]), "acc": ee.List([seed_hybas_id])})

    def _step(_, state):
        state = ee.Dictionary(state)
        frontier = ee.List(state.get("frontier"))
        acc = ee.List(state.get("acc"))
        parents = (
            ee.List(basins.filter(ee.Filter.inList("NEXT_DOWN", frontier)).aggregate_array("HYBAS_ID"))
            .distinct()
            .removeAll(acc)
        )
        return ee.Dictionary({"frontier": parents, "acc": acc.cat(parents).distinct()})

    final_state = ee.Dictionary(ee.List.sequence(1, max_iter).iterate(_step, init_state))
    upstream_ids = ee.List(final_state.get("acc"))
    remaining = ee.List(basins.filter(ee.Filter.inList("NEXT_DOWN", ee.List(final_state.get("frontier"))))
                        .aggregate_array("HYBAS_ID")).removeAll(upstream_ids)
    if int(remaining.size().getInfo()) > 0:
        raise RuntimeError("Upstream traversal exceeded its limit; domain is incomplete. Select another HydroBASINS level.")
    return basins.filter(ee.Filter.inList("HYBAS_ID", upstream_ids))


def _annotate_feature(ee: object, feature, spatial_unit: str, ws_id=None, extra_props: dict | None = None):
    feature = ee.Feature(feature)
    geom = feature.geometry()
    centroid = geom.centroid(1).coordinates()
    props = {
        "SpatialUnit": spatial_unit,
        "Latitude": ee.Number(centroid.get(1)),
        "Longitude": ee.Number(centroid.get(0)),
        "Area_m2": geom.area(1),
    }
    if ws_id is not None:
        props["WS_ID"] = ee.Number(ws_id).toInt64()
    if extra_props:
        props.update(extra_props)
    return feature.set(props)


def _annotate_hydrobasins(ee: object, basins):
    return basins.map(
        lambda f: _annotate_feature(
            ee,
            f,
            spatial_unit="hydrobasins",
            ws_id=ee.Number(ee.Feature(f).get("HYBAS_ID")).toInt64(),
        )
    )


def _build_routing_fc(ee: object, watersheds):
    return watersheds.map(
        lambda f: ee.Feature(
            None,
            {
                "FROM": ee.Number(f.get("HYBAS_ID")).toInt64(),
                "TO": ee.Number(f.get("NEXT_DOWN")).toInt64(),
                "WS_ID": ee.Number(f.get("HYBAS_ID")).toInt64(),
            },
        )
    )


def _build_grid_features(ee: object, domain_geom, cell_size_m: int):
    grid_projection = ee.Projection("EPSG:3857").atScale(cell_size_m)
    base_grid = domain_geom.coveringGrid(grid_projection, cell_size_m).map(
        lambda f: ee.Feature(f).set("ClippedArea_m2", ee.Feature(f).geometry().intersection(domain_geom, 1).area(1))
    )
    base_grid = base_grid.filter(ee.Filter.gt("ClippedArea_m2", 0))
    grid_count = int(base_grid.size().getInfo())
    if grid_count < 1:
        raise RuntimeError("Grid generation produced zero cells.")
    if grid_count > settings.max_grid_cells:
        raise RuntimeError(
            f"Grid generation produced {grid_count} cells, exceeding max_grid_cells={settings.max_grid_cells}. "
            "Increase grid_cell_size_m or reduce the domain."
        )

    grid_list = base_grid.toList(grid_count)

    def _grid_feature(idx):
        idx = ee.Number(idx).toInt()
        feature = ee.Feature(grid_list.get(idx.subtract(1)))
        clipped = feature.geometry().intersection(domain_geom, 1)
        area_m2 = ee.Number(feature.get("ClippedArea_m2"))
        centroid = clipped.centroid(1).coordinates()
        return ee.Feature(clipped).set(
            {
                "WS_ID": idx.toInt64(),
                "GridID": ee.String("grid_").cat(idx.format()),
                "GridCell_m": cell_size_m,
                "SpatialUnit": "grid",
                "Latitude": ee.Number(centroid.get(1)),
                "Longitude": ee.Number(centroid.get(0)),
                "Area_m2": area_m2,
            }
        )

    return ee.FeatureCollection(ee.List.sequence(1, grid_count).map(_grid_feature))


def _build_spatial_units(ee: object, request: ExtractionRequest, job_id: str):
    _log(job_id, f"Loading HydroBASINS level {request.hydrobasins_level} ...")
    basins = _hydrobasins_collection(ee, request.hydrobasins_level)

    _, seed_feature = _pick_seed_basin(ee, basins, request.latitude, request.longitude)
    seed_id = seed_feature.get("HYBAS_ID")
    seed_id_val = int(seed_id.getInfo())
    _log(job_id, f"Selected seed HYBAS_ID={seed_id_val}")

    upstream = _upstream_basins(ee, basins, seed_id)
    upstream_count = int(upstream.size().getInfo())
    _log(job_id, f"Upstream HydroBASINS polygon count: {upstream_count}")
    upstream_annotated = _annotate_hydrobasins(ee, upstream)

    domain_geom = upstream.geometry().dissolve(1)
    routing_fc = None

    if request.spatial_unit == "grid":
        zones = _build_grid_features(ee, domain_geom, request.grid_cell_size_m)
        zone_count = int(zones.size().getInfo())
        _log(job_id, f"Grid cell count after clipping: {zone_count}")
        return zones, routing_fc, upstream_annotated

    zones = upstream_annotated
    routing_fc = _build_routing_fc(ee, upstream)
    return zones, routing_fc, upstream_annotated


def _grid_region_geometry(zones):
    return zones.geometry().dissolve(1)


def _zonal_img(ee: object, image, zones, scale_m: int):
    return image.reduceRegions(collection=zones, reducer=ee.Reducer.mean(), scale=scale_m)


def _zonal_img_mode(ee: object, image, zones, scale_m: int):
    return image.reduceRegions(collection=zones, reducer=ee.Reducer.mode(), scale=scale_m)


def _zonal_ts(ee: object, image_collection, zones, scale_m: int):
    def _per_image(img):
        date_code = ee.Date(img.get("system:time_start")).format("YYYYMMdd")
        stats = img.reduceRegions(collection=zones, reducer=ee.Reducer.mean(), scale=scale_m)
        return stats.map(lambda f: f.set("system:index", date_code))

    return ee.FeatureCollection(image_collection.map(_per_image).flatten())


def _annotate_landcover_fc(ee: object, fc, class_value: int):
    class_id = ee.Number(class_value).toInt()
    class_label = _landcover_label(class_value)
    return fc.map(lambda f: ee.Feature(f).set({"LandcoverClass": class_id, "LandcoverLabel": class_label}))


def _export_landcover_summary_by_class(
    ee: object,
    geemap: object,
    image,
    zones,
    landcover_image,
    class_values: list[int],
    scale_m: int,
    out_csv: Path,
    reducer_kind: str,
    job_id: str,
) -> bool:
    chunk_dir = out_csv.parent / "_chunks"
    chunk_dir.mkdir(parents=True, exist_ok=True)
    chunk_paths: list[Path] = []

    for class_value in class_values:
        masked = ee.Image(image).updateMask(ee.Image(landcover_image).eq(class_value))
        summary_fc = _reduce_image_to_zone_fc(ee, masked, zones, scale_m, reducer_kind)
        summary_fc = _annotate_landcover_fc(ee, summary_fc, class_value)
        chunk_csv = chunk_dir / f"{out_csv.stem}_lc_{class_value}{out_csv.suffix}"
        _export_fc_csv(geemap, summary_fc, chunk_csv, job_id)
        chunk_paths.append(chunk_csv)

    if len(chunk_paths) < 1:
        return False

    _merge_chunk_csvs(chunk_paths, out_csv, job_id, out_csv.stem)
    return True


def _export_landcover_aggregations(
    ee: object,
    geemap: object,
    zones,
    request: ExtractionRequest,
    resolved_assets: ResolvedAssets,
    raw_dir: Path,
    job_id: str,
) -> list[str]:
    warnings: list[str] = []
    if request.spatial_unit != "hydrobasins":
        warnings.append("Land-cover aggregation currently supports hydrobasin catchments only; skipped for grid jobs.")
        _log(job_id, warnings[-1])
        return warnings
    if not resolved_assets.in_usa:
        warnings.append("Land-cover aggregation currently supports USA jobs only because it uses NLCD land cover.")
        _log(job_id, warnings[-1])
        return warnings

    landcover_img = _load_landcover_image(ee, resolved_assets, job_id)
    if landcover_img is None:
        warnings.append("Land-cover aggregation skipped: NLCD land-cover image is unavailable for this job.")
        _log(job_id, warnings[-1])
        return warnings

    classes = _landcover_class_values(ee, landcover_img, zones.geometry().dissolve(1), request.scale_m, job_id)
    if len(classes) < 1:
        warnings.append("Land-cover aggregation skipped: no land-cover classes were found inside the extraction domain.")
        _log(job_id, warnings[-1])
        return warnings

    lc_dir = raw_dir / "landcover"
    lc_dir.mkdir(parents=True, exist_ok=True)

    area_img = ee.Image.pixelArea().rename(["Area_m2"])
    _export_landcover_summary_by_class(
        ee,
        geemap,
        area_img,
        zones,
        landcover_img,
        classes,
        request.scale_m,
        lc_dir / "Landcover_Area_ByCatchment.csv",
        "sum",
        job_id,
    )

    start_date = request.start_date.isoformat()
    end_exclusive = (request.end_date + timedelta(days=1)).isoformat()

    if resolved_assets.in_usa and request.dataset_options.prism:
        prism = (
            ee.ImageCollection(settings.prism_collection_id)
            .filterDate(start_date, end_exclusive)
            .select(["ppt", "tmean"])
        )
        if _collection_size(prism) > 0:
            prism_summary = prism.select("ppt").sum().rename("ppt_total").addBands(
                prism.select("tmean").mean().rename("tmean_mean")
            )
            _export_landcover_summary_by_class(
                ee,
                geemap,
                prism_summary,
                zones,
                landcover_img,
                classes,
                request.scale_m,
                lc_dir / "Climate_PRISM_ByLandcover.csv",
                "mean",
                job_id,
            )

    if resolved_assets.in_usa and request.dataset_options.daymet:
        daymet = (
            ee.ImageCollection(settings.daymet_collection_id)
            .filterDate(start_date, end_exclusive)
            .select(["prcp", "tmax", "tmin"])
        )
        if _collection_size(daymet) > 0:
            daymet_tavg = daymet.map(lambda img: img.select("tmax").add(img.select("tmin")).divide(2).rename("tmean"))
            daymet_summary = daymet.select("prcp").sum().rename("ppt_total").addBands(
                daymet_tavg.mean().rename("tmean_mean")
            )
            _export_landcover_summary_by_class(
                ee,
                geemap,
                daymet_summary,
                zones,
                landcover_img,
                classes,
                request.scale_m,
                lc_dir / "Climate_Daymet_ByLandcover.csv",
                "mean",
                job_id,
            )

    if request.dataset_options.gridmet_eto:
        gridmet = (
            ee.ImageCollection(settings.gridmet_collection_id)
            .filterDate(start_date, end_exclusive)
            .select(["eto"])
        )
        if _collection_size(gridmet) > 0:
            gridmet_summary = gridmet.sum().rename(["eto_total"])
            _export_landcover_summary_by_class(
                ee,
                geemap,
                gridmet_summary,
                zones,
                landcover_img,
                classes,
                request.scale_m,
                lc_dir / "PET_GRIDMET_ByLandcover.csv",
                "mean",
                job_id,
            )

    if request.dataset_options.lai:
        if resolved_assets.lai_asset_type == "IMAGE_COLLECTION" and resolved_assets.lai_asset_id and resolved_assets.lai_band:
            lai = (
                ee.ImageCollection(resolved_assets.lai_asset_id)
                .filterDate(start_date, end_exclusive)
                .select([resolved_assets.lai_band])
            )
            if _collection_size(lai) > 0:
                lai_summary = lai.mean().rename(["lai_mean"])
                _export_landcover_summary_by_class(
                    ee,
                    geemap,
                    lai_summary,
                    zones,
                    landcover_img,
                    classes,
                    request.scale_m,
                    lc_dir / "LAI_ByLandcover.csv",
                    "mean",
                    job_id,
                )
        elif resolved_assets.lai_asset_type == "IMAGE" and resolved_assets.lai_asset_id:
            lai_image = ee.Image(resolved_assets.lai_asset_id)
            selected_image, selected_bands = _select_lai_image_bands(ee, lai_image, request.start_date, request.end_date)
            if selected_image is not None and len(selected_bands) > 0:
                lai_summary = selected_image.reduce(ee.Reducer.mean()).rename(["lai_mean"])
                _export_landcover_summary_by_class(
                    ee,
                    geemap,
                    lai_summary,
                    zones,
                    landcover_img,
                    classes,
                    request.scale_m,
                    lc_dir / "LAI_ByLandcover.csv",
                    "mean",
                    job_id,
                )

    if request.dataset_options.soil and resolved_assets.soil_image_id:
        soil_img = _normalize_soil_image(ee, ee.Image(resolved_assets.soil_image_id), job_id)
        _export_landcover_summary_by_class(
            ee,
            geemap,
            soil_img,
            zones,
            landcover_img,
            classes,
            request.scale_m,
            lc_dir / "Soil_ByLandcover.csv",
            "mean",
            job_id,
        )

    if request.dataset_options.impervious:
        imp_img = _load_impervious_image(ee, resolved_assets, job_id)
        if imp_img is not None:
            _export_landcover_summary_by_class(
                ee,
                geemap,
                imp_img,
                zones,
                landcover_img,
                classes,
                request.scale_m,
                lc_dir / "Impervious_ByLandcover.csv",
                "mean",
                job_id,
            )

    dem_image_id = (settings.dem_image_id or "").strip()
    dem_band = (settings.dem_band or "").strip()
    if dem_image_id and dem_band:
        dem = ee.Image(dem_image_id).select([dem_band]).rename(["Elev_m"])
        _export_landcover_summary_by_class(
            ee,
            geemap,
            dem,
            zones,
            landcover_img,
            classes,
            request.scale_m,
            lc_dir / "Elevation_ByLandcover.csv",
            "mean",
            job_id,
        )

    _log(job_id, f"Saved land-cover aggregation summaries to {lc_dir}.")
    return warnings


def _export_fc_csv(geemap: object, fc, out_csv: Path, job_id: str) -> None:
    out_csv.parent.mkdir(parents=True, exist_ok=True)
    _log(job_id, f"Exporting {out_csv.name} ...")
    geemap.ee_export_vector(fc, filename=str(out_csv))
    _log(job_id, f"Saved {out_csv.name}")


def _export_fc_geojson(fc, out_geojson: Path, job_id: str) -> None:
    out_geojson.parent.mkdir(parents=True, exist_ok=True)
    _log(job_id, f"Exporting {out_geojson.name} ...")
    out_geojson.write_text(json.dumps(fc.getInfo()), encoding="utf-8")
    _log(job_id, f"Saved {out_geojson.name}")


def _export_image_tif(geemap: object, image, out_tif: Path, region, scale_m: int, job_id: str) -> None:
    out_tif.parent.mkdir(parents=True, exist_ok=True)
    _log(job_id, f"Exporting {out_tif.name} ...")
    geemap.ee_export_image(
        image,
        filename=str(out_tif),
        region=region,
        scale=scale_m,
        file_per_band=False,
    )
    _log(job_id, f"Saved {out_tif.name}")


def _zone_property_raster(ee: object, zones, property_name: str, region):
    return zones.reduceToImage(properties=[property_name], reducer=ee.Reducer.first()).rename(property_name).clip(region)


def _export_grid_zone_tif(ee: object, geemap: object, zones, tif_dir: Path, region, cell_size_m: int, job_id: str) -> None:
    zone_img = _zone_property_raster(ee, zones, "WS_ID", region).toInt32()
    _export_image_tif(geemap, zone_img, tif_dir / "Grid_WS_ID.tif", region, cell_size_m, job_id)


def _reduce_image_to_zone_fc(ee: object, image, zones, scale_m: int, reducer_kind: str):
    if reducer_kind == "sum":
        reducer = ee.Reducer.sum()
    elif reducer_kind == "mode":
        reducer = ee.Reducer.mode()
    else:
        reducer = ee.Reducer.mean()
    return image.reduceRegions(collection=zones, reducer=reducer, scale=scale_m)


def _export_grid_summary_bands(
    ee: object,
    geemap: object,
    image,
    zones,
    tif_dir: Path,
    region,
    reduce_scale_m: int,
    export_scale_m: int,
    prefix: str,
    reducer_kind: str,
    job_id: str,
) -> None:
    zone_fc = _reduce_image_to_zone_fc(ee, image, zones, reduce_scale_m, reducer_kind)
    band_names = image.bandNames().getInfo()
    for band_name in band_names:
        raster = _zone_property_raster(ee, zone_fc, band_name, region)
        out_name = f"{prefix}_{_safe_name(band_name)}.tif"
        _export_image_tif(geemap, raster, tif_dir / out_name, region, export_scale_m, job_id)


def _export_grid_tifs(
    ee: object,
    geemap: object,
    zones,
    request: ExtractionRequest,
    resolved_assets: ResolvedAssets,
    tif_dir: Path,
    job_id: str,
) -> None:
    region = _grid_region_geometry(zones)
    export_scale_m = request.grid_cell_size_m
    reduce_scale_m = request.scale_m

    _export_grid_zone_tif(ee, geemap, zones, tif_dir, region, export_scale_m, job_id)

    start_date = request.start_date.isoformat()
    end_exclusive = (request.end_date + timedelta(days=1)).isoformat()

    if resolved_assets.in_usa:
        if request.dataset_options.prism:
            prism = (
                ee.ImageCollection(settings.prism_collection_id)
                .filterDate(start_date, end_exclusive)
                .select(["ppt", "tmean"])
            )
            if _collection_size(prism) > 0:
                prism_summary = prism.select("ppt").sum().rename("ppt_total").addBands(
                    prism.select("tmean").mean().rename("tmean_mean")
                )
                _export_grid_summary_bands(
                    ee, geemap, prism_summary, zones, tif_dir, region, reduce_scale_m, export_scale_m, "PRISM_grid", "mean", job_id
                )
            else:
                _log(job_id, "PRISM grid export skipped: image collection is empty for the selected date range.")

        if request.dataset_options.daymet:
            daymet = (
                ee.ImageCollection(settings.daymet_collection_id)
                .filterDate(start_date, end_exclusive)
                .select(["prcp", "tmax", "tmin"])
            )
            if _collection_size(daymet) > 0:
                daymet_tavg = daymet.map(
                    lambda img: img.select("tmax").add(img.select("tmin")).divide(2).rename("tavg")
                )
                daymet_summary = daymet.select("prcp").sum().rename("prcp_total").addBands(
                    daymet_tavg.mean().rename("tavg_mean")
                )
                _export_grid_summary_bands(
                    ee, geemap, daymet_summary, zones, tif_dir, region, reduce_scale_m, export_scale_m, "Daymet_grid", "mean", job_id
                )
            else:
                _log(job_id, "Daymet grid export skipped: image collection is empty for the selected date range.")
    elif request.dataset_options.prism or request.dataset_options.daymet:
        global_climate = _build_global_climate_collection(ee, start_date, end_exclusive)
        if _collection_size(global_climate) > 0:
            global_summary = global_climate.select("ppt").sum().rename("ppt_total").addBands(
                global_climate.select("tmean").mean().rename("tmean_mean")
            )
            _export_grid_summary_bands(
                ee,
                geemap,
                global_summary,
                zones,
                tif_dir,
                region,
                reduce_scale_m,
                export_scale_m,
                "Climate_Global_CHIRPS_ERA5_grid",
                "mean",
                job_id,
            )
        else:
            _log(job_id, "Global climate grid export skipped: CHIRPS+ERA5 merged collection is empty for the selected date range.")

    if request.dataset_options.gridmet_eto:
        gridmet = (
            ee.ImageCollection(settings.gridmet_collection_id)
            .filterDate(start_date, end_exclusive)
            .select(["eto"])
        )
        if _collection_size(gridmet) > 0:
            gridmet_summary = gridmet.sum().rename(["eto_total"])
            _export_grid_summary_bands(
                ee, geemap, gridmet_summary, zones, tif_dir, region, reduce_scale_m, export_scale_m, "GRIDMET_grid", "mean", job_id
            )
        else:
            _log(job_id, "GRIDMET grid export skipped: image collection is empty for the selected date range.")

    if request.dataset_options.lai:
        if resolved_assets.lai_asset_type == "IMAGE_COLLECTION" and resolved_assets.lai_asset_id and resolved_assets.lai_band:
            lai = (
                ee.ImageCollection(resolved_assets.lai_asset_id)
                .filterDate(start_date, end_exclusive)
                .select([resolved_assets.lai_band])
            )
            if _collection_size(lai) > 0:
                lai_summary = lai.mean().rename(["lai_mean"])
                _export_grid_summary_bands(
                    ee, geemap, lai_summary, zones, tif_dir, region, reduce_scale_m, export_scale_m, "LAI_grid", "mean", job_id
                )
            else:
                _log(job_id, "LAI grid export skipped: image collection is empty for the selected date range.")
        elif resolved_assets.lai_asset_type == "IMAGE" and resolved_assets.lai_asset_id:
            lai_image = ee.Image(resolved_assets.lai_asset_id)
            selected_image, selected_bands = _select_lai_image_bands(ee, lai_image, request.start_date, request.end_date)
            if selected_image is not None and len(selected_bands) > 0:
                lai_summary = selected_image.reduce(ee.Reducer.mean()).rename(["lai_mean"])
                _export_grid_summary_bands(
                    ee, geemap, lai_summary, zones, tif_dir, region, reduce_scale_m, export_scale_m, "LAI_grid", "mean", job_id
                )
            else:
                _log(job_id, "LAI grid export skipped: no stacked-image bands matched the selected date range.")

    if request.dataset_options.soil:
        if resolved_assets.soil_image_id:
            soil_img = _normalize_soil_image(ee, ee.Image(resolved_assets.soil_image_id), job_id)
            _export_grid_summary_bands(
                ee, geemap, soil_img, zones, tif_dir, region, reduce_scale_m, export_scale_m, "Soil_grid", "mean", job_id
            )

    landcover_img = _load_landcover_image(ee, resolved_assets, job_id)
    if landcover_img is not None:
        _export_grid_summary_bands(
            ee, geemap, landcover_img.rename(["landcover"]), zones, tif_dir, region, reduce_scale_m, export_scale_m, "NLCD_grid", "mode", job_id
        )

    if request.dataset_options.impervious:
        imp_img = _load_impervious_image(ee, resolved_assets, job_id)
        if imp_img is not None:
            _export_grid_summary_bands(
                ee, geemap, imp_img, zones, tif_dir, region, reduce_scale_m, export_scale_m, "Impervious_grid", "mean", job_id
            )


def _chunk_dir(raw_dir: Path) -> Path:
    path = raw_dir / "yearly"
    path.mkdir(parents=True, exist_ok=True)
    return path


def _chunk_csv_path(raw_dir: Path, out_csv: Path, chunk_start: date) -> Path:
    return _chunk_dir(raw_dir) / f"{out_csv.stem}_{chunk_start.year}{out_csv.suffix}"


def _merge_chunk_csvs(chunk_paths: list[Path], out_csv: Path, job_id: str, dataset_label: str) -> None:
    frames: list[pd.DataFrame] = []
    for path in chunk_paths:
        if not path.exists():
            continue
        frame = pd.read_csv(path)
        if len(frame) > 0:
            frames.append(frame)

    if len(frames) < 1:
        raise RuntimeError(f"{dataset_label}: no chunk outputs were available to merge.")

    merged = pd.concat(frames, ignore_index=True, sort=False)
    sort_cols = [col for col in ["WS_ID", "system:index"] if col in merged.columns]
    if sort_cols:
        merged = merged.sort_values(sort_cols)
    out_csv.parent.mkdir(parents=True, exist_ok=True)
    merged.to_csv(out_csv, index=False)
    _log(job_id, f"Merged {len(frames)} chunks into {out_csv.name} ({len(merged)} rows).")


def _merge_wide_chunk_csvs(chunk_paths: list[Path], out_csv: Path, job_id: str, dataset_label: str) -> None:
    merged: pd.DataFrame | None = None
    used = 0

    for path in chunk_paths:
        if not path.exists():
            continue
        frame = pd.read_csv(path)
        if len(frame) < 1:
            continue
        if "WS_ID" not in frame.columns and "HYBAS_ID" in frame.columns:
            frame["WS_ID"] = frame["HYBAS_ID"]
        if "WS_ID" not in frame.columns:
            raise RuntimeError(f"{dataset_label}: chunk {path.name} does not contain WS_ID.")

        frame = frame.sort_values("WS_ID").drop_duplicates("WS_ID")
        if merged is None:
            merged = frame
        else:
            keep_cols = ["WS_ID"] + [col for col in frame.columns if col != "WS_ID" and col not in merged.columns]
            merged = merged.merge(frame[keep_cols], on="WS_ID", how="outer")
        used += 1

    if merged is None:
        raise RuntimeError(f"{dataset_label}: no chunk outputs were available to merge.")

    merged = merged.sort_values("WS_ID")
    out_csv.parent.mkdir(parents=True, exist_ok=True)
    merged.to_csv(out_csv, index=False)
    _log(job_id, f"Merged {used} wide chunks into {out_csv.name} ({len(merged)} rows).")


def _export_zonal_ts_yearly(
    ee: object,
    geemap: object,
    zones,
    scale_m: int,
    raw_dir: Path,
    out_csv: Path,
    dataset_label: str,
    build_collection,
    request: ExtractionRequest,
    job_id: str,
) -> bool:
    chunk_paths: list[Path] = []

    for chunk_start, chunk_end in _date_chunks_by_year(request.start_date, request.end_date):
        start_iso = chunk_start.isoformat()
        end_exclusive = (chunk_end + timedelta(days=1)).isoformat()
        _log(job_id, f"{dataset_label}: processing {chunk_start.isoformat()} to {chunk_end.isoformat()} ...")
        collection = build_collection(start_iso, end_exclusive)
        if _collection_size(collection) < 1:
            _log(job_id, f"{dataset_label}: no images for {chunk_start.year}; skipping chunk.")
            continue

        chunk_csv = _chunk_csv_path(raw_dir, out_csv, chunk_start)
        chunk_fc = _zonal_ts(ee, collection, zones, scale_m)
        _export_fc_csv(geemap, chunk_fc, chunk_csv, job_id)
        chunk_paths.append(chunk_csv)

    if len(chunk_paths) < 1:
        return False

    _merge_chunk_csvs(chunk_paths, out_csv, job_id, dataset_label)
    return True


def _export_lai_image_yearly(
    ee: object,
    geemap: object,
    zones,
    scale_m: int,
    raw_dir: Path,
    out_csv: Path,
    image,
    request: ExtractionRequest,
    job_id: str,
) -> bool:
    chunk_paths: list[Path] = []

    for chunk_start, chunk_end in _date_chunks_by_year(request.start_date, request.end_date):
        _log(job_id, f"LAI image: processing {chunk_start.isoformat()} to {chunk_end.isoformat()} ...")
        selected_image, selected_bands = _select_lai_image_bands(ee, image, chunk_start, chunk_end)
        if selected_image is None or len(selected_bands) < 1:
            _log(job_id, f"LAI image: no bands for {chunk_start.year}; skipping chunk.")
            continue

        chunk_csv = _chunk_csv_path(raw_dir, out_csv, chunk_start)
        chunk_fc = _zonal_img(ee, selected_image, zones, scale_m)
        _export_fc_csv(geemap, chunk_fc, chunk_csv, job_id)
        chunk_paths.append(chunk_csv)

    if len(chunk_paths) < 1:
        return False

    _merge_wide_chunk_csvs(chunk_paths, out_csv, job_id, "LAI")
    return True


def _write_dry_run_upstream_geojson(job_id: str, request: ExtractionRequest) -> None:
    raw_dir = get_raw_dir(job_id)
    lon0 = request.longitude
    lat0 = request.latitude
    dx = 0.06
    dy = 0.04

    def _square_feature(hybas_id: int, next_down: int, lon_shift: float, lat_shift: float):
        min_lon = lon0 + lon_shift - dx
        max_lon = lon0 + lon_shift + dx
        min_lat = lat0 + lat_shift - dy
        max_lat = lat0 + lat_shift + dy
        return {
            "type": "Feature",
            "properties": {
                "WS_ID": hybas_id,
                "HYBAS_ID": hybas_id,
                "NEXT_DOWN": next_down,
                "SpatialUnit": "hydrobasins",
            },
            "geometry": {
                "type": "Polygon",
                "coordinates": [[
                    [min_lon, min_lat],
                    [max_lon, min_lat],
                    [max_lon, max_lat],
                    [min_lon, max_lat],
                    [min_lon, min_lat],
                ]],
            },
        }

    fc = {
        "type": "FeatureCollection",
        "features": [
            _square_feature(101, 102, -0.12, 0.08),
            _square_feature(102, 103, -0.02, 0.02),
            _square_feature(103, -1, 0.08, -0.04),
        ],
    }
    (raw_dir / "Upstream_HydroBASINS.geojson").write_text(json.dumps(fc), encoding="utf-8")


def _write_placeholder_tif(path: Path, width: int = 16, height: int = 16, value: int = 1) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    arr = np.full((height, width), value, dtype=np.uint16)
    Image.fromarray(arr).save(path, format="TIFF")


def _write_dry_run_grid_tifs(job_id: str, request: ExtractionRequest) -> None:
    tif_dir = get_raw_dir(job_id) / "tif"
    _write_placeholder_tif(tif_dir / "Grid_WS_ID.tif", value=1)
    if request.dataset_options.prism:
        _write_placeholder_tif(tif_dir / "PRISM_grid_ppt_total.tif", value=25)
        _write_placeholder_tif(tif_dir / "PRISM_grid_tmean_mean.tif", value=15)
        _write_placeholder_tif(tif_dir / "Climate_Global_CHIRPS_ERA5_grid_ppt_total.tif", value=25)
        _write_placeholder_tif(tif_dir / "Climate_Global_CHIRPS_ERA5_grid_tmean_mean.tif", value=15)
    if request.dataset_options.daymet:
        _write_placeholder_tif(tif_dir / "Daymet_grid_prcp_total.tif", value=27)
        _write_placeholder_tif(tif_dir / "Daymet_grid_tavg_mean.tif", value=15)
    if request.dataset_options.gridmet_eto:
        _write_placeholder_tif(tif_dir / "GRIDMET_grid_eto_total.tif", value=32)
    if request.dataset_options.lai:
        _write_placeholder_tif(tif_dir / "LAI_grid_lai_mean.tif", value=2)
    if request.dataset_options.soil:
        _write_placeholder_tif(tif_dir / "Soil_grid_uztwm.tif", value=40)
    _write_placeholder_tif(tif_dir / "NLCD_grid_landcover_mode.tif", value=42)
    if request.dataset_options.impervious:
        _write_placeholder_tif(tif_dir / "Impervious_grid_mean.tif", value=5)


def _write_dry_run_raw(job_id: str, request: ExtractionRequest) -> list[str]:
    raw_dir = get_raw_dir(job_id)
    warnings: list[str] = []

    if request.spatial_unit == "grid":
        zones = pd.DataFrame(
            {
                "WS_ID": [1001, 1002, 1003, 1004],
                "GridID": ["grid_1", "grid_2", "grid_3", "grid_4"],
                "GridCell_m": [request.grid_cell_size_m] * 4,
                "SpatialUnit": ["grid"] * 4,
                "Latitude": [34.91, 34.91, 34.95, 34.95],
                "Longitude": [-82.29, -82.23, -82.29, -82.23],
                "Elev_m": [820.0, 795.0, 780.0, 760.0],
                "Area_m2": [2.5e7] * 4,
            }
        )
        routing = None
    else:
        zones = pd.DataFrame(
            {
                "WS_ID": [101, 102, 103],
                "HYBAS_ID": [101, 102, 103],
                "NEXT_DOWN": [102, 103, -1],
                "SpatialUnit": ["hydrobasins"] * 3,
                "Latitude": [34.90, 34.95, 35.01],
                "Longitude": [-82.31, -82.25, -82.20],
                "Elev_m": [860.0, 790.0, 720.0],
                "Area_m2": [4.0e7, 5.5e7, 7.5e7],
            }
        )
        routing = pd.DataFrame({"FROM": [101, 102], "TO": [102, 103], "WS_ID": [101, 102]})

    ws_ids = zones["WS_ID"].tolist()
    dates = pd.date_range(request.start_date, request.end_date, freq="D")

    prism = pd.DataFrame(
        {
            "WS_ID": [ws for ws in ws_ids for _ in dates],
            "system:index": [d.strftime("%Y%m%d") for _ in ws_ids for d in dates],
            "ppt": [2.5 for _ in range(len(ws_ids) * len(dates))],
            "tmean": [15.0 for _ in range(len(ws_ids) * len(dates))],
        }
    )
    daymet = pd.DataFrame(
        {
            "WS_ID": [ws for ws in ws_ids for _ in dates],
            "system:index": [d.strftime("%Y%m%d") for _ in ws_ids for d in dates],
            "prcp": [2.7 for _ in range(len(ws_ids) * len(dates))],
            "tmax": [20.0 for _ in range(len(ws_ids) * len(dates))],
            "tmin": [10.0 for _ in range(len(ws_ids) * len(dates))],
        }
    )
    gridmet = pd.DataFrame(
        {
            "WS_ID": [ws for ws in ws_ids for _ in dates],
            "system:index": [d.strftime("%Y%m%d") for _ in ws_ids for d in dates],
            "eto": [3.2 for _ in range(len(ws_ids) * len(dates))],
        }
    )

    lai_dates = pd.date_range(request.start_date, request.end_date, freq="8D")
    lai = pd.DataFrame(
        {
            "WS_ID": [ws for ws in ws_ids for _ in lai_dates],
            "system:index": [d.strftime("%Y%m%d") for _ in ws_ids for d in lai_dates],
            settings.lai_band: [1.8 for _ in range(len(ws_ids) * len(lai_dates))],
        }
    )

    soil = pd.DataFrame(
        {
            "WS_ID": ws_ids,
            "uztwm": [40.0 + i for i in range(len(ws_ids))],
            "uzfwm": [80.0 + i for i in range(len(ws_ids))],
            "uzk": [0.2 for _ in ws_ids],
            "zperc": [25.0 for _ in ws_ids],
            "rexp": [1.2 for _ in ws_ids],
            "lztwm": [100.0 for _ in ws_ids],
            "lzfsm": [180.0 for _ in ws_ids],
            "lzfpm": [220.0 for _ in ws_ids],
            "lzsk": [0.1 for _ in ws_ids],
            "lzpk": [0.02 for _ in ws_ids],
            "pfree": [0.3 for _ in ws_ids],
        }
    )

    imp = pd.DataFrame({"WS_ID": ws_ids, "mean": [0.05 + 0.01 * i for i in range(len(ws_ids))]})
    landcover = pd.DataFrame({"WS_ID": ws_ids, "mode": [42 for _ in ws_ids]})

    zones.to_csv(raw_dir / "Spatial_units.csv", index=False)
    if request.spatial_unit == "hydrobasins":
        zones.to_csv(raw_dir / "Watersheds_upstream.csv", index=False)
    if routing is not None:
        routing.to_csv(raw_dir / "Routing_HydroBASINS_.csv", index=False)
    prism.to_csv(raw_dir / "Climate_PRISM_daily_.csv", index=False)
    daymet.to_csv(raw_dir / "Climate_Daymet_daily_.csv", index=False)
    gridmet.to_csv(raw_dir / "GRIDMET_ET0_daily_.csv", index=False)
    lai.to_csv(raw_dir / "LAI_8days_2000_2020.csv", index=False)
    soil.to_csv(raw_dir / "Soil_.csv", index=False)
    imp.to_csv(raw_dir / "Imp_.csv", index=False)
    landcover.to_csv(raw_dir / "Landcover_NLCD_2021_mode.csv", index=False)
    if request.aggregate_by_landcover and request.spatial_unit == "hydrobasins":
        lc_dir = raw_dir / "landcover"
        lc_dir.mkdir(parents=True, exist_ok=True)
        lc_area = pd.DataFrame(
            {
                "WS_ID": [101, 101, 102, 102, 103, 103],
                "LandcoverClass": [41, 82, 41, 82, 41, 82],
                "LandcoverLabel": ["Deciduous Forest", "Cultivated Crops"] * 3,
                "Area_m2": [2.6e7, 1.4e7, 2.0e7, 3.5e7, 4.2e7, 3.3e7],
            }
        )
        lc_area.to_csv(lc_dir / "Landcover_Area_ByCatchment.csv", index=False)
        pd.DataFrame(
            {
                "WS_ID": lc_area["WS_ID"],
                "LandcoverClass": lc_area["LandcoverClass"],
                "LandcoverLabel": lc_area["LandcoverLabel"],
                "ppt_total": [900, 780, 880, 760, 860, 740],
                "tmean_mean": [14.5, 15.1, 14.2, 15.3, 13.8, 15.0],
            }
        ).to_csv(lc_dir / "Climate_PRISM_ByLandcover.csv", index=False)
        pd.DataFrame(
            {
                "WS_ID": lc_area["WS_ID"],
                "LandcoverClass": lc_area["LandcoverClass"],
                "LandcoverLabel": lc_area["LandcoverLabel"],
                "lai_mean": [2.4, 1.6, 2.3, 1.7, 2.2, 1.8],
            }
        ).to_csv(lc_dir / "LAI_ByLandcover.csv", index=False)
        pd.DataFrame(
            {
                "WS_ID": lc_area["WS_ID"],
                "LandcoverClass": lc_area["LandcoverClass"],
                "LandcoverLabel": lc_area["LandcoverLabel"],
                "impervious": [0.04, 0.08, 0.05, 0.09, 0.06, 0.1],
            }
        ).to_csv(lc_dir / "Impervious_ByLandcover.csv", index=False)
        pd.DataFrame(
            {
                "WS_ID": lc_area["WS_ID"],
                "LandcoverClass": lc_area["LandcoverClass"],
                "LandcoverLabel": lc_area["LandcoverLabel"],
                "Elev_m": [860, 845, 790, 775, 720, 705],
            }
        ).to_csv(lc_dir / "Elevation_ByLandcover.csv", index=False)
        soil.merge(lc_area[["WS_ID", "LandcoverClass", "LandcoverLabel"]], on="WS_ID", how="right").to_csv(
            lc_dir / "Soil_ByLandcover.csv",
            index=False,
        )
    _write_dry_run_upstream_geojson(job_id, request)
    if request.spatial_unit == "grid":
        _write_dry_run_grid_tifs(job_id, request)

    _log(job_id, f"Dry-run raw files generated for spatial_unit={request.spatial_unit}.")
    warnings.append("Dry run mode was enabled. Outputs are synthetic test data.")
    if request.spatial_unit == "grid":
        warnings.append("Dry-run TIFF files are placeholders and are not georeferenced.")
    return warnings


def run_gee_extraction(job_id: str, request: ExtractionRequest) -> list[str]:
    if request.dry_run:
        return _write_dry_run_raw(job_id, request)

    ee, geemap = _initialize_ee(job_id)
    warnings: list[str] = []
    raw_dir = get_raw_dir(job_id)
    resolved_assets = _resolve_runtime_assets(ee, request, job_id)

    zones, routing_fc, upstream_fc = _build_spatial_units(ee, request, job_id)
    zones = _attach_mean_elevation(ee, zones, request.scale_m, job_id)
    zone_count = int(zones.size().getInfo())
    _log(job_id, f"Spatial extraction unit={request.spatial_unit}; zone count={zone_count}")

    _export_fc_geojson(upstream_fc, raw_dir / "Upstream_HydroBASINS.geojson", job_id)
    _export_fc_csv(geemap, zones, raw_dir / "Spatial_units.csv", job_id)
    if request.spatial_unit == "hydrobasins":
        _export_fc_csv(geemap, zones, raw_dir / "Watersheds_upstream.csv", job_id)
    if routing_fc is not None:
        _export_fc_csv(geemap, routing_fc, raw_dir / "Routing_HydroBASINS_.csv", job_id)
    if request.spatial_unit == "grid":
        _export_grid_tifs(ee, geemap, zones, request, resolved_assets, raw_dir / "tif", job_id)

    scale_m = request.scale_m

    if resolved_assets.in_usa:
        if request.dataset_options.prism:
            ok = _export_zonal_ts_yearly(
                ee=ee,
                geemap=geemap,
                zones=zones,
                scale_m=scale_m,
                raw_dir=raw_dir,
                out_csv=raw_dir / "Climate_PRISM_daily_.csv",
                dataset_label="PRISM",
                build_collection=lambda start_iso, end_exclusive: (
                    ee.ImageCollection(settings.prism_collection_id)
                    .filterDate(start_iso, end_exclusive)
                    .select(["ppt", "tmean"])
                ),
                request=request,
                job_id=job_id,
            )
            if not ok:
                warnings.append("PRISM extraction skipped: image collection is empty for the selected date range.")
                _log(job_id, warnings[-1])

        if request.dataset_options.daymet:
            ok = _export_zonal_ts_yearly(
                ee=ee,
                geemap=geemap,
                zones=zones,
                scale_m=scale_m,
                raw_dir=raw_dir,
                out_csv=raw_dir / "Climate_Daymet_daily_.csv",
                dataset_label="Daymet",
                build_collection=lambda start_iso, end_exclusive: (
                    ee.ImageCollection(settings.daymet_collection_id)
                    .filterDate(start_iso, end_exclusive)
                    .select(["prcp", "tmax", "tmin"])
                ),
                request=request,
                job_id=job_id,
            )
            if not ok:
                warnings.append("Daymet extraction skipped: image collection is empty for the selected date range.")
                _log(job_id, warnings[-1])
    elif request.dataset_options.prism or request.dataset_options.daymet:
        _log(job_id, "Outside USA: using merged CHIRPS precipitation + ERA5-Land temperature for climate.")
        ok = _export_zonal_ts_yearly(
            ee=ee,
            geemap=geemap,
            zones=zones,
            scale_m=scale_m,
            raw_dir=raw_dir,
            out_csv=raw_dir / "Climate_Global_CHIRPS_ERA5_daily_.csv",
            dataset_label="CHIRPS_ERA5",
            build_collection=lambda start_iso, end_exclusive: _build_global_climate_collection(ee, start_iso, end_exclusive),
            request=request,
            job_id=job_id,
        )
        if not ok:
            warnings.append("Global climate extraction skipped: CHIRPS+ERA5 merged collection is empty for the selected date range.")
            _log(job_id, warnings[-1])

    if request.dataset_options.gridmet_eto:
        ok = _export_zonal_ts_yearly(
            ee=ee,
            geemap=geemap,
            zones=zones,
            scale_m=scale_m,
            raw_dir=raw_dir,
            out_csv=raw_dir / "GRIDMET_ET0_daily_.csv",
            dataset_label="GRIDMET_ET0",
            build_collection=lambda start_iso, end_exclusive: (
                ee.ImageCollection(settings.gridmet_collection_id)
                .filterDate(start_iso, end_exclusive)
                .select(["eto"])
            ),
            request=request,
            job_id=job_id,
        )
        if not ok:
            warnings.append("GRIDMET extraction skipped: image collection is empty for the selected date range.")
            _log(job_id, warnings[-1])

    if request.dataset_options.lai:
        if resolved_assets.lai_asset_type == "IMAGE_COLLECTION" and resolved_assets.lai_asset_id and resolved_assets.lai_band:
            ok = _export_zonal_ts_yearly(
                ee=ee,
                geemap=geemap,
                zones=zones,
                scale_m=scale_m,
                raw_dir=raw_dir,
                out_csv=raw_dir / "LAI_8days_2000_2020.csv",
                dataset_label="LAI",
                build_collection=lambda start_iso, end_exclusive: (
                    ee.ImageCollection(resolved_assets.lai_asset_id)
                    .filterDate(start_iso, end_exclusive)
                    .select([resolved_assets.lai_band])
                ),
                request=request,
                job_id=job_id,
            )
            if not ok:
                warnings.append("LAI extraction skipped: image collection is empty for the selected date range.")
                _log(job_id, warnings[-1])
        elif resolved_assets.lai_asset_type == "IMAGE" and resolved_assets.lai_asset_id:
            lai_img = ee.Image(resolved_assets.lai_asset_id)
            ok = _export_lai_image_yearly(
                ee=ee,
                geemap=geemap,
                zones=zones,
                scale_m=scale_m,
                raw_dir=raw_dir,
                out_csv=raw_dir / "LAI_8days_2000_2020.csv",
                image=lai_img,
                request=request,
                job_id=job_id,
            )
            if not ok:
                warnings.append("LAI extraction skipped: no stacked-image bands matched the selected date range.")
                _log(job_id, warnings[-1])
        else:
            warnings.append("LAI extraction skipped: no valid LAI asset is configured.")
            _log(job_id, warnings[-1])

    if request.dataset_options.soil:
        if resolved_assets.soil_image_id:
            soil_img = _normalize_soil_image(ee, ee.Image(resolved_assets.soil_image_id), job_id)
            soil_fc = _zonal_img(ee, soil_img, zones, scale_m)
            _export_fc_csv(geemap, soil_fc, raw_dir / "Soil_.csv", job_id)
        else:
            warnings.append("Soil extraction skipped: no soil_image_id configured.")
            _log(job_id, warnings[-1])

    landcover_img = _load_landcover_image(ee, resolved_assets, job_id)
    if landcover_img is not None:
        landcover_fc = _zonal_img_mode(ee, landcover_img.rename(["landcover"]), zones, scale_m)
        _export_fc_csv(geemap, landcover_fc, raw_dir / "Landcover_NLCD_2021_mode.csv", job_id)

    if request.dataset_options.impervious:
        imp_img = _load_impervious_image(ee, resolved_assets, job_id)
        if imp_img is not None:
            imp_fc = _zonal_img(ee, imp_img, zones, scale_m)
            _export_fc_csv(geemap, imp_fc, raw_dir / "Imp_.csv", job_id)
        else:
            warnings.append("Impervious extraction skipped: no impervious_image_id configured.")
            _log(job_id, warnings[-1])

    if request.aggregate_by_landcover:
        warnings.extend(_export_landcover_aggregations(ee, geemap, zones, request, resolved_assets, raw_dir, job_id))

    _log(job_id, "GEE extraction step completed.")
    return warnings
