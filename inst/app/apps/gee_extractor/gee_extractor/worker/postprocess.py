from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
import shutil

import numpy as np
import pandas as pd

from gee_extractor.core.config import settings
from gee_extractor.core.models import ExtractionRequest
from gee_extractor.core.storage import append_log, get_processed_dir, get_raw_dir


SOIL_KEYS = [
    "uztwm",
    "uzfwm",
    "uzk",
    "zperc",
    "rexp",
    "lztwm",
    "lzfsm",
    "lzfpm",
    "lzsk",
    "lzpk",
    "pfree",
]


@dataclass
class PostprocessResult:
    warnings: list[str]
    monthly_climate_source: str


def _log(job_id: str, message: str) -> None:
    append_log(job_id, message)


def _load_csv(path: Path) -> pd.DataFrame | None:
    if not path.exists():
        return None
    return pd.read_csv(path)


def _ensure_ws_id(df: pd.DataFrame) -> pd.DataFrame:
    out = df.copy()
    if "WS_ID" not in out.columns:
        if "HYBAS_ID" in out.columns:
            out["WS_ID"] = out["HYBAS_ID"]
        else:
            raise ValueError("Input table does not contain WS_ID or HYBAS_ID.")
    out["WS_ID"] = pd.to_numeric(out["WS_ID"], errors="coerce").astype("Int64")
    out = out.dropna(subset=["WS_ID"]).copy()
    out["WS_ID"] = out["WS_ID"].astype(int)
    return out


def _parse_date_index(df: pd.DataFrame) -> pd.Series:
    if "system:index" not in df.columns:
        raise ValueError("Missing system:index column in timeseries table.")
    raw = df["system:index"].astype(str)
    compact = raw.str.extract(r"(\d{8})", expand=False)
    dates = pd.to_datetime(compact, format="%Y%m%d", errors="coerce")

    missing = dates.isna()
    if missing.any():
        underscored = raw[missing].str.extract(r"(\d{4}_\d{2}_\d{2})", expand=False)
        dates.loc[missing] = pd.to_datetime(underscored, format="%Y_%m_%d", errors="coerce")
    return dates


def _monthly_from_daily(df: pd.DataFrame, sum_cols: list[str], mean_cols: list[str]) -> pd.DataFrame:
    out = df.copy()
    out["Date"] = pd.to_datetime(out["Date"])
    out["Year"] = out["Date"].dt.year
    out["Month"] = out["Date"].dt.month

    agg: dict[str, str] = {}
    for col in sum_cols:
        agg[col] = "sum"
    for col in mean_cols:
        agg[col] = "mean"

    grouped = out.groupby(["WS_ID", "Year", "Month"], as_index=False).agg(agg)
    return grouped


def _first_col(df: pd.DataFrame, options: list[str]) -> str | None:
    lower_map = {c.lower(): c for c in df.columns}
    for option in options:
        col = lower_map.get(option.lower())
        if col is not None:
            return col
    return None


def _prepare_climate(job_id: str, raw_dir: Path, daily_dir: Path, monthly_dir: Path, prefer_daymet: bool) -> tuple[str, list[str]]:
    warnings: list[str] = []
    prism = _load_csv(raw_dir / "Climate_PRISM_daily_.csv")
    daymet = _load_csv(raw_dir / "Climate_Daymet_daily_.csv")
    global_climate = _load_csv(raw_dir / "Climate_Global_CHIRPS_ERA5_daily_.csv")

    climate_sources: dict[str, pd.DataFrame] = {}

    if prism is not None and len(prism) > 0:
        prism = _ensure_ws_id(prism)
        prism["Date"] = _parse_date_index(prism)
        prism = prism.dropna(subset=["Date"]).copy()
        ppt_col = _first_col(prism, ["ppt", "prcp", "Ppt_mm"])
        t_col = _first_col(prism, ["tmean", "Tavg_C", "tavg"])
        if ppt_col and t_col:
            prism_daily = prism[["WS_ID", "Date", ppt_col, t_col]].rename(
                columns={ppt_col: "Ppt_mm", t_col: "Tavg_C"}
            )
            prism_daily["Ppt_mm"] = pd.to_numeric(prism_daily["Ppt_mm"], errors="coerce").clip(lower=0)
            prism_daily["Tavg_C"] = pd.to_numeric(prism_daily["Tavg_C"], errors="coerce")
            prism_daily = prism_daily.dropna(subset=["Ppt_mm", "Tavg_C"]).sort_values(["WS_ID", "Date"])
            prism_daily.to_csv(daily_dir / "Climate_PRISM_daily.csv", index=False)
            climate_sources["PRISM"] = prism_daily
            _monthly_from_daily(prism_daily, sum_cols=["Ppt_mm"], mean_cols=["Tavg_C"]).to_csv(
                monthly_dir / "Climate_PRISM_monthly.csv", index=False
            )
        else:
            warnings.append("PRISM file exists but required bands were not found.")

    if daymet is not None and len(daymet) > 0:
        daymet = _ensure_ws_id(daymet)
        daymet["Date"] = _parse_date_index(daymet)
        daymet = daymet.dropna(subset=["Date"]).copy()
        prcp_col = _first_col(daymet, ["prcp", "ppt", "Ppt_mm"])
        tmax_col = _first_col(daymet, ["tmax"])
        tmin_col = _first_col(daymet, ["tmin"])
        tavg_col = _first_col(daymet, ["tmean", "Tavg_C", "tavg"])

        if prcp_col and (tavg_col or (tmax_col and tmin_col)):
            daymet_daily = daymet[["WS_ID", "Date", prcp_col] + ([tavg_col] if tavg_col else [tmax_col, tmin_col])].copy()
            daymet_daily = daymet_daily.rename(columns={prcp_col: "Ppt_mm"})
            daymet_daily["Ppt_mm"] = pd.to_numeric(daymet_daily["Ppt_mm"], errors="coerce").clip(lower=0)
            if tavg_col:
                daymet_daily["Tavg_C"] = pd.to_numeric(daymet_daily[tavg_col], errors="coerce")
            else:
                daymet_daily["Tavg_C"] = (
                    pd.to_numeric(daymet_daily[tmax_col], errors="coerce")
                    + pd.to_numeric(daymet_daily[tmin_col], errors="coerce")
                ) / 2.0
            keep_cols = ["WS_ID", "Date", "Ppt_mm", "Tavg_C"]
            daymet_daily = daymet_daily[keep_cols].dropna(subset=["Ppt_mm", "Tavg_C"]).sort_values(["WS_ID", "Date"])
            daymet_daily.to_csv(daily_dir / "Climate_Daymet_daily.csv", index=False)
            climate_sources["Daymet"] = daymet_daily
            _monthly_from_daily(daymet_daily, sum_cols=["Ppt_mm"], mean_cols=["Tavg_C"]).to_csv(
                monthly_dir / "Climate_Daymet_monthly.csv", index=False
            )
        else:
            warnings.append("Daymet file exists but required bands were not found.")

    if global_climate is not None and len(global_climate) > 0:
        global_climate = _ensure_ws_id(global_climate)
        global_climate["Date"] = _parse_date_index(global_climate)
        global_climate = global_climate.dropna(subset=["Date"]).copy()
        ppt_col = _first_col(global_climate, ["ppt", "prcp", "precipitation", "Ppt_mm"])
        t_col = _first_col(global_climate, ["tmean", "temperature_2m", "Tavg_C", "tavg"])
        if ppt_col and t_col:
            global_daily = global_climate[["WS_ID", "Date", ppt_col, t_col]].rename(
                columns={ppt_col: "Ppt_mm", t_col: "Tavg_C"}
            )
            global_daily["Ppt_mm"] = pd.to_numeric(global_daily["Ppt_mm"], errors="coerce").clip(lower=0)
            global_daily["Tavg_C"] = pd.to_numeric(global_daily["Tavg_C"], errors="coerce")
            global_daily = global_daily.dropna(subset=["Ppt_mm", "Tavg_C"]).sort_values(["WS_ID", "Date"])
            global_daily.to_csv(daily_dir / "Climate_Global_CHIRPS_ERA5_daily.csv", index=False)
            climate_sources["CHIRPS_ERA5"] = global_daily
            _monthly_from_daily(global_daily, sum_cols=["Ppt_mm"], mean_cols=["Tavg_C"]).to_csv(
                monthly_dir / "Climate_Global_CHIRPS_ERA5_monthly.csv", index=False
            )
        else:
            warnings.append("Global CHIRPS+ERA5 climate file exists but required bands were not found.")

    if len(climate_sources) == 0:
        raise RuntimeError("No valid climate table could be prepared from raw extraction outputs.")

    selected = "Daymet" if prefer_daymet and "Daymet" in climate_sources else "PRISM"
    if selected not in climate_sources:
        selected = next(iter(climate_sources.keys()))

    selected_daily = climate_sources[selected]
    selected_monthly = _monthly_from_daily(selected_daily, sum_cols=["Ppt_mm"], mean_cols=["Tavg_C"])
    selected_monthly = selected_monthly.sort_values(["WS_ID", "Year", "Month"])

    selected_monthly.to_csv(monthly_dir / "Climate.csv", index=False)
    _log(job_id, f"Prepared Climate.csv from {selected} ({len(selected_monthly)} monthly rows).")
    return selected, warnings


def _prepare_pet(job_id: str, raw_dir: Path, daily_dir: Path, monthly_dir: Path) -> None:
    pet = _load_csv(raw_dir / "GRIDMET_ET0_daily_.csv")
    if pet is None or len(pet) < 1:
        return

    pet = _ensure_ws_id(pet)
    pet["Date"] = _parse_date_index(pet)
    eto_col = _first_col(pet, ["eto", "PET", "pet", "mean"])
    if eto_col is None:
        return

    daily = pet[["WS_ID", "Date", eto_col]].rename(columns={eto_col: "Veg"})
    daily["Veg"] = pd.to_numeric(daily["Veg"], errors="coerce").clip(lower=0)
    daily = daily.dropna(subset=["Date", "Veg"]).sort_values(["WS_ID", "Date"])
    daily.to_csv(daily_dir / "PETinfo_GRIDMET_ET0_daily.csv", index=False)

    monthly = _monthly_from_daily(daily, sum_cols=["Veg"], mean_cols=[])
    monthly.to_csv(monthly_dir / "PETinfo.csv", index=False)
    _log(job_id, f"Prepared PETinfo.csv ({len(monthly)} monthly rows).")


def _prepare_lai(job_id: str, raw_dir: Path, daily_dir: Path, monthly_dir: Path, lai_band_hint: str) -> None:
    lai = _load_csv(raw_dir / "LAI_8days_2000_2020.csv")
    if lai is None or len(lai) < 1:
        return

    lai = _ensure_ws_id(lai)

    if "system:index" in lai.columns:
        date = _parse_date_index(lai)
        value_col = _first_col(lai, [lai_band_hint, settings.lai_band, "LAI", "Lai", "Lai_500m", "mean", "Veg"])
        if value_col is None:
            return
        long = lai[["WS_ID", value_col]].copy()
        long["Date"] = date
        long["Veg"] = pd.to_numeric(long[value_col], errors="coerce")
        long = long.dropna(subset=["Date", "Veg"]).drop(columns=[value_col])

    else:
        # Support wide format LAI_YYYY_DDD columns.
        lai_cols = [c for c in lai.columns if c.startswith("LAI_")]
        if len(lai_cols) < 1:
            return
        long = lai[["WS_ID"] + lai_cols].melt(id_vars=["WS_ID"], var_name="code", value_name="Veg")
        parsed = long["code"].str.extract(r"LAI_(\d{4})_(\d{3})")
        long["Date"] = pd.to_datetime(parsed[0] + parsed[1], format="%Y%j", errors="coerce")
        long = long.drop(columns=["code"])
        long["Veg"] = pd.to_numeric(long["Veg"], errors="coerce")
        long = long.dropna(subset=["Date", "Veg"])

    long = long.sort_values(["WS_ID", "Date"]) 

    # Forward-fill from 8-day snapshots to daily.
    daily_parts: list[pd.DataFrame] = []
    for ws_id, ws_df in long.groupby("WS_ID"):
        ws_df = ws_df.drop_duplicates("Date").sort_values("Date")
        if ws_df.empty:
            continue
        idx = pd.date_range(ws_df["Date"].min(), ws_df["Date"].max(), freq="D")
        s = ws_df.set_index("Date")["Veg"].reindex(idx).ffill()
        daily_parts.append(pd.DataFrame({"WS_ID": int(ws_id), "Date": idx, "Veg": s.values}))

    if len(daily_parts) < 1:
        return

    daily = pd.concat(daily_parts, ignore_index=True)
    daily.to_csv(daily_dir / "LAI_daily.csv", index=False)

    monthly = _monthly_from_daily(daily, sum_cols=[], mean_cols=["Veg"])
    monthly.to_csv(monthly_dir / "LAI.csv", index=False)
    _log(job_id, f"Prepared LAI.csv ({len(monthly)} monthly rows).")


def _prepare_soil(job_id: str, raw_dir: Path, monthly_dir: Path, ws_ids: list[int]) -> bool:
    soil = _load_csv(raw_dir / "Soil_.csv")
    if soil is None or len(soil) < 1:
        out = pd.DataFrame({"WS_ID": sorted(set(ws_ids))})
        for key in SOIL_KEYS:
            out[key] = np.nan
        out.to_csv(monthly_dir / "Soilinfo.csv", index=False)
        _log(job_id, "Prepared Soilinfo.csv template (raw soil not available).")
        return False

    soil = _ensure_ws_id(soil)
    soil = soil.groupby("WS_ID", as_index=False).mean(numeric_only=True)
    lower_map = {c.lower(): c for c in soil.columns}
    out = pd.DataFrame({"WS_ID": sorted(set(ws_ids))})

    for key in SOIL_KEYS:
        src = lower_map.get(key)
        if src:
            merged = soil[["WS_ID", src]].rename(columns={src: key})
            merged[key] = pd.to_numeric(merged[key], errors="coerce")
            out = out.merge(merged, on="WS_ID", how="left")
        else:
            out[key] = np.nan

    out = out.sort_values("WS_ID")
    out.to_csv(monthly_dir / "Soilinfo.csv", index=False)
    _log(job_id, f"Prepared Soilinfo.csv ({len(out)} rows).")
    return True


def _prepare_imp(job_id: str, raw_dir: Path, monthly_dir: Path, ws_ids: list[int]) -> None:
    imp = _load_csv(raw_dir / "Imp_.csv")
    if imp is None or len(imp) < 1:
        out = pd.DataFrame({"WS_ID": ws_ids, "Veg": [np.nan for _ in ws_ids]})
        out.to_csv(monthly_dir / "Impinfo.csv", index=False)
        _log(job_id, "Prepared Impinfo.csv template (raw impervious not available).")
        return

    imp = _ensure_ws_id(imp)
    imp_col = _first_col(imp, ["mean", "impervious", "Imp", "Veg"])
    if imp_col is None:
        out = pd.DataFrame({"WS_ID": sorted(set(imp["WS_ID"])), "Veg": np.nan})
    else:
        out = imp[["WS_ID", imp_col]].rename(columns={imp_col: "Veg"})
        out["Veg"] = pd.to_numeric(out["Veg"], errors="coerce").clip(lower=0, upper=1)
        out = out.groupby("WS_ID", as_index=False)["Veg"].mean()

    out = out.sort_values("WS_ID")
    out.to_csv(monthly_dir / "Impinfo.csv", index=False)
    _log(job_id, f"Prepared Impinfo.csv ({len(out)} rows).")


def _prepare_cellinfo(job_id: str, raw_dir: Path, monthly_dir: Path, ws_ids: list[int]) -> None:
    spatial_units = _load_csv(raw_dir / "Spatial_units.csv")
    if spatial_units is None or len(spatial_units) < 1:
        cellinfo = pd.DataFrame(
            {
                "WS_ID": ws_ids,
                "Latitude": np.nan,
                "Longitude": np.nan,
                "Elev_m": np.nan,
                "Area_m2": np.nan,
                "Veg": 1.0,
            }
        )
    else:
        spatial_units = _ensure_ws_id(spatial_units)
        keep_cols = ["WS_ID"]
        for src, dst in [("Latitude", "Latitude"), ("Longitude", "Longitude"), ("Elev_m", "Elev_m"), ("Area_m2", "Area_m2")]:
            if src in spatial_units.columns:
                keep_cols.append(src)
        cellinfo = spatial_units[keep_cols].copy()
        rename_map = {col: col for col in keep_cols if col != "WS_ID"}
        cellinfo = cellinfo.rename(columns=rename_map)
        for col in ["Latitude", "Longitude", "Elev_m", "Area_m2"]:
            if col not in cellinfo.columns:
                cellinfo[col] = np.nan
        cellinfo["Veg"] = 1.0
        cellinfo = cellinfo.groupby("WS_ID", as_index=False).first()

    cellinfo = cellinfo.sort_values("WS_ID")
    cellinfo.to_csv(monthly_dir / "Cellinfo.csv", index=False)
    _log(job_id, f"Prepared Cellinfo.csv ({len(cellinfo)} rows).")


def _copy_routing(raw_dir: Path, monthly_dir: Path) -> bool:
    src = raw_dir / "Routing_HydroBASINS_.csv"
    if src.exists():
        dst = monthly_dir / "Routing.csv"
        dst.write_bytes(src.read_bytes())
        return True
    return False


def _copy_upstream_geojson(raw_dir: Path, out_dir: Path) -> bool:
    src = raw_dir / "Upstream_HydroBASINS.geojson"
    if src.exists():
        dst = out_dir / "Upstream_HydroBASINS.geojson"
        dst.write_bytes(src.read_bytes())
        return True
    return False


def _copy_landcover_aux_outputs(job_id: str, raw_dir: Path, out_dir: Path) -> bool:
    src_dir = raw_dir / "landcover"
    if not src_dir.exists():
        return False

    dst_dir = out_dir / "landcover"
    dst_dir.mkdir(parents=True, exist_ok=True)
    spatial_units = _load_csv(raw_dir / "Spatial_units.csv")
    zone_area = None
    if spatial_units is not None and "Area_m2" in spatial_units.columns:
        spatial_units = _ensure_ws_id(spatial_units)
        zone_area = spatial_units[["WS_ID", "Area_m2"]].rename(columns={"Area_m2": "CatchmentArea_m2"})

    for path in sorted(src_dir.glob("*.csv")):
        frame = pd.read_csv(path)
        if len(frame) > 0 and "WS_ID" in frame.columns:
            frame = _ensure_ws_id(frame)
        if path.name == "Landcover_Area_ByCatchment.csv" and zone_area is not None and "Area_m2" in frame.columns:
            frame["Area_m2"] = pd.to_numeric(frame["Area_m2"], errors="coerce")
            frame = frame.merge(zone_area, on="WS_ID", how="left")
            frame["Area_pct"] = np.where(
                pd.to_numeric(frame["CatchmentArea_m2"], errors="coerce") > 0,
                frame["Area_m2"] / frame["CatchmentArea_m2"],
                np.nan,
            )
            frame = frame.loc[frame["Area_m2"].fillna(0) > 0].copy()
        else:
            metadata = {"WS_ID", "LandcoverClass", "LandcoverLabel", "system:index"}
            value_cols = [col for col in frame.columns if col not in metadata]
            if value_cols:
                numeric = frame[value_cols].apply(pd.to_numeric, errors="coerce")
                frame = frame.loc[~numeric.isna().all(axis=1)].copy()
        sort_cols = [col for col in ["WS_ID", "LandcoverClass"] if col in frame.columns]
        if sort_cols:
            frame = frame.sort_values(sort_cols)
        frame.to_csv(dst_dir / path.name, index=False)

    chunk_dir = src_dir / "_chunks"
    if chunk_dir.exists():
        dst_chunk_dir = dst_dir / "_chunks"
        if dst_chunk_dir.exists():
            shutil.rmtree(dst_chunk_dir)
        shutil.copytree(chunk_dir, dst_chunk_dir)

    _log(job_id, f"Copied land-cover aggregation outputs to {dst_dir}.")
    return True


def build_rwassi_outputs(job_id: str, request: ExtractionRequest) -> PostprocessResult:
    raw_dir = get_raw_dir(job_id)
    out_dir = get_processed_dir(job_id)
    daily_dir = out_dir / "daily"
    monthly_dir = out_dir / "monthly"
    daily_dir.mkdir(parents=True, exist_ok=True)
    monthly_dir.mkdir(parents=True, exist_ok=True)

    warnings: list[str] = []

    climate_source, climate_warnings = _prepare_climate(
        job_id=job_id,
        raw_dir=raw_dir,
        daily_dir=daily_dir,
        monthly_dir=monthly_dir,
        prefer_daymet=False,
    )
    warnings.extend(climate_warnings)

    _prepare_pet(job_id, raw_dir, daily_dir, monthly_dir)
    _prepare_lai(job_id, raw_dir, daily_dir, monthly_dir, lai_band_hint=request.assets.lai_band)

    ws_ids = sorted(pd.read_csv(monthly_dir / "Climate.csv")["WS_ID"].dropna().astype(int).unique().tolist())
    has_soil = _prepare_soil(job_id, raw_dir, monthly_dir, ws_ids)
    _prepare_imp(job_id, raw_dir, monthly_dir, ws_ids)
    _prepare_cellinfo(job_id, raw_dir, monthly_dir, ws_ids)
    has_routing = _copy_routing(raw_dir, monthly_dir)
    has_upstream_geojson = _copy_upstream_geojson(raw_dir, out_dir)
    has_landcover_aux = _copy_landcover_aux_outputs(job_id, raw_dir, out_dir)

    if not has_soil:
        warnings.append("Soilinfo.csv is a template because raw Soil_.csv was not available for this job.")

    notes = [
        "rWaSSI GEE Extractor Notes",
        "",
        f"Spatial unit: {request.spatial_unit}",
        f"Climate source selected: {climate_source}",
        f"Zone count: {len(ws_ids)}",
        f"Date window: {request.start_date.isoformat()} to {request.end_date.isoformat()}",
        "",
        "Output files:",
        "- monthly/Climate.csv",
        "- monthly/LAI.csv",
        "- monthly/Soilinfo.csv",
        "- monthly/Impinfo.csv",
        "- monthly/Cellinfo.csv",
        "- monthly/PETinfo.csv (if GRIDMET selected)",
        "- daily/* source-normalized tables",
    ]

    if request.spatial_unit == "grid":
        notes.append(f"- grid cell size: {request.grid_cell_size_m} m")
        notes.append("- raw/tif/*.tif grid summary rasters")
    if has_upstream_geojson:
        notes.append("- Upstream_HydroBASINS.geojson")
    else:
        notes.append("- raw/Upstream_HydroBASINS.geojson")
    if (raw_dir / "yearly").exists():
        notes.append("- raw/yearly/*.csv yearly time-series chunks merged into canonical raw CSVs")
    if (raw_dir / "Climate_Global_CHIRPS_ERA5_daily_.csv").exists():
        notes.append("- raw/Climate_Global_CHIRPS_ERA5_daily_.csv")
    if (raw_dir / "Landcover_NLCD_2021_mode.csv").exists():
        notes.append("- raw/Landcover_NLCD_2021_mode.csv")
    if has_landcover_aux:
        notes.append("- landcover/*.csv auxiliary catchment-by-land-cover summaries")
    if has_routing:
        notes.append("- monthly/Routing.csv")

    if warnings:
        notes.append("")
        notes.append("Warnings:")
        notes.extend([f"- {w}" for w in warnings])

    (out_dir / "PROCESSING_NOTES.txt").write_text("\n".join(notes), encoding="utf-8")
    _log(job_id, "Postprocessing completed.")

    return PostprocessResult(warnings=warnings, monthly_climate_source=climate_source)
