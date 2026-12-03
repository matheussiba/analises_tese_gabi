#!/usr/bin/env python3
"""
Standardize environmental columns and fill missing values from coordinates.

Data sources:
  - WorldClim 2.1 (country tiles + global elevation)
  - Open-Meteo cache (optional fallback when present)
  - SoilGrids v2.0 classification API: WRB soil class
"""

from __future__ import annotations

import argparse
import re
import statistics
import sys
import time
from pathlib import Path

import pandas as pd
import requests

SCRIPT_DIR = Path(__file__).resolve().parent
if str(SCRIPT_DIR) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIR))

from coord_utils import parse_coords  # noqa: E402
from openmeteo_fetch import cache_key, load_cache, save_cache  # noqa: E402
from worldclim_utils import (  # noqa: E402
    country_to_iso,
    ensure_elevation,
    sample_climate,
)

PRECIP_COL = "precipitation (annual (mm))"
SOIL_COL = "soil type"
ELEV_COL = "elevation (altitude média (m))"
TEMP_COL = "temperature (mean annual mean (°C))"
COORDS_COL = "coordinates (decimal degree)"
STATUS_COL = "status_final"

SOIL_PAUSE_S = 1.0
SOIL_MAX_RETRIES = 4


def is_empty(series: pd.Series) -> pd.Series:
    s = series.astype("string")
    return s.isna() | (s.str.strip() == "")


def parse_numbers(text: object) -> list[float]:
    """Extract numeric values; ranges and lists are collapsed to means later."""
    if pd.isna(text) or not str(text).strip():
        return []
    raw = str(text).strip()
    if not re.search(r"\d", raw):
        return []

    work = raw
    numbers: list[float] = []

    range_pat = re.compile(
        r"(\d+(?:[.,]\d+)?)\s*(?:to|a|-|–)\s*(\d+(?:[.,]\d+)?)",
        flags=re.IGNORECASE,
    )
    for m in range_pat.finditer(work):
        a = float(m.group(1).replace(",", "."))
        b = float(m.group(2).replace(",", "."))
        numbers.append((a + b) / 2.0)
    work = range_pat.sub(" ", work)

    for part in re.split(r"[;]+", work):
        part = part.strip()
        if not part:
            continue
        for token in re.findall(r"\d+(?:[.,]\d+)?", part):
            numbers.append(float(token.replace(",", ".")))

    return numbers


def mean_or_none(values: list[float]) -> float | None:
    if not values:
        return None
    return statistics.mean(values)


def format_precip(value: float) -> str:
    return str(int(round(value)))


def format_elevation(value: float) -> str:
    return str(int(round(value)))


def format_temperature(value: float) -> str:
    return f"{value:.1f}".replace(".", ",")


def standardize_precip(text: object) -> str:
    nums = parse_numbers(text)
    m = mean_or_none(nums)
    return format_precip(m) if m is not None else ""


def standardize_elevation(text: object) -> str:
    nums = parse_numbers(text)
    m = mean_or_none(nums)
    return format_elevation(m) if m is not None else ""


def standardize_temperature(text: object) -> str:
    nums = parse_numbers(text)
    m = mean_or_none(nums)
    return format_temperature(m) if m is not None else ""


def standardize_soil(text: object) -> str:
    if pd.isna(text) or not str(text).strip():
        return ""
    parts = [p.strip() for p in str(text).split(";")]
    seen: list[str] = []
    for p in parts:
        if p and p not in seen:
            seen.append(p)
    return "; ".join(seen)


def fetch_soil_wrb(lat: float, lon: float, session: requests.Session) -> str:
    last_err: Exception | None = None
    for attempt in range(SOIL_MAX_RETRIES):
        try:
            if attempt:
                time.sleep(SOIL_PAUSE_S * (2**attempt))
            else:
                time.sleep(SOIL_PAUSE_S)
            resp = session.get(
                "https://rest.isric.org/soilgrids/v2.0/classification/query",
                params={"lon": lon, "lat": lat},
                timeout=60,
            )
            if resp.status_code == 429:
                last_err = requests.HTTPError("429 Too Many Requests", response=resp)
                continue
            resp.raise_for_status()
            data = resp.json()
            name = data.get("wrb_class_name")
            if not name:
                raise ValueError("No WRB class returned")
            return str(name)
        except Exception as exc:
            last_err = exc
    raise last_err or RuntimeError("SoilGrids request failed")




def lookup_env_for_coords(
    coord_str: object,
    country: str,
    climate_cache: dict,
    soil_cache: dict,
    session: requests.Session,
    need_climate: bool,
    need_soil: bool,
    elev_tif: Path,
    wc_dir: Path,
    tile_cache: dict,
) -> dict[str, str]:
    points = parse_coords(coord_str)
    if not points:
        return {}

    iso = country_to_iso(country)
    precip_vals: list[float] = []
    temp_vals: list[float] = []
    elev_vals: list[float] = []
    soil_names: list[str] = []

    for lat, lon in points:
        ck = cache_key(lat, lon)
        if need_climate:
            cl = None
            if ck in climate_cache:
                cl = climate_cache[ck]
            elif iso:
                try:
                    cl = sample_climate(lat, lon, iso, wc_dir, elev_tif, tile_cache)
                    climate_cache[ck] = cl
                except Exception as exc:
                    print(
                        f"  WARN climate point {ck} ({iso}): {exc}",
                        file=sys.stderr,
                    )
            if cl:
                precip_vals.append(cl["precipitation_mm"])
                temp_vals.append(cl["temperature_c"])
                elev_vals.append(cl["elevation_m"])

        if need_soil:
            if ck not in soil_cache:
                try:
                    soil_cache[ck] = fetch_soil_wrb(lat, lon, session)
                except Exception:
                    soil_cache[ck] = ""
            if soil_cache[ck]:
                soil_names.append(soil_cache[ck])

    out: dict[str, str] = {}
    if precip_vals:
        out[PRECIP_COL] = format_precip(statistics.mean(precip_vals))
    if temp_vals:
        out[TEMP_COL] = format_temperature(statistics.mean(temp_vals))
    if elev_vals:
        out[ELEV_COL] = format_elevation(statistics.mean(elev_vals))
    if soil_names:
        seen: list[str] = []
        for s in soil_names:
            if s not in seen:
                seen.append(s)
        out[SOIL_COL] = "; ".join(seen)
    return out


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--skiprows", type=int, default=0)
    parser.add_argument(
        "--cache",
        type=Path,
        default=None,
        help="JSON cache for API lookups",
    )
    parser.add_argument(
        "--all-rows",
        action="store_true",
        help="Process every row (default: status_final=yes only)",
    )
    args = parser.parse_args()

    print(f"Reading {args.input} ...")
    df = pd.read_csv(args.input, skiprows=args.skiprows, encoding="utf-8", dtype=str)
    df = df.fillna("")

    country_col = "country"
    for col in (
        PRECIP_COL,
        SOIL_COL,
        ELEV_COL,
        TEMP_COL,
        COORDS_COL,
        STATUS_COL,
        country_col,
    ):
        if col not in df.columns:
            print(f"Missing column: {col}", file=sys.stderr)
            return 1

    mask = (
        pd.Series(True, index=df.index)
        if args.all_rows
        else df[STATUS_COL].str.lower().str.strip() == "yes"
    )

    print(f"Standardizing {mask.sum()} rows ...")
    def cell_empty(val: object) -> bool:
        return pd.isna(val) or not str(val).strip()

    for idx in df.index[mask]:
        if not cell_empty(df.at[idx, PRECIP_COL]):
            df.at[idx, PRECIP_COL] = standardize_precip(df.at[idx, PRECIP_COL])
        if not cell_empty(df.at[idx, ELEV_COL]):
            df.at[idx, ELEV_COL] = standardize_elevation(df.at[idx, ELEV_COL])
        if not cell_empty(df.at[idx, TEMP_COL]):
            df.at[idx, TEMP_COL] = standardize_temperature(df.at[idx, TEMP_COL])
        if not cell_empty(df.at[idx, SOIL_COL]):
            df.at[idx, SOIL_COL] = standardize_soil(df.at[idx, SOIL_COL])

    rows_to_process = df.index[mask & ~is_empty(df[COORDS_COL])]
    print(f"Rows with coordinates to lookup: {len(rows_to_process)}")

    cache_path = args.cache
    if cache_path is None:
        cache_path = (
            Path(__file__).resolve().parent.parent
            / "data"
            / "references"
            / "env_lookup_cache.json"
        )
    disk_cache = load_cache(cache_path)
    climate_cache: dict = disk_cache.get("climate", {})
    soil_cache: dict = disk_cache.get("soil", {})

    wc_dir = Path(__file__).resolve().parent.parent / "data" / "references" / "worldclim"
    print(f"WorldClim data: {wc_dir}")
    elev_tif = ensure_elevation(wc_dir)
    tile_cache: dict = {}

    isos_needed: set[str] = set()
    for idx in rows_to_process:
        iso = country_to_iso(df.at[idx, country_col])
        if iso:
            isos_needed.add(iso)
    print(f"Country tiles to use: {', '.join(sorted(isos_needed))}")

    filled_counts = {PRECIP_COL: 0, SOIL_COL: 0, ELEV_COL: 0, TEMP_COL: 0}

    with requests.Session() as session:
        for n, idx in enumerate(rows_to_process, start=1):
            missing_cols = [
                c
                for c in (PRECIP_COL, SOIL_COL, ELEV_COL, TEMP_COL)
                if cell_empty(df.at[idx, c])
            ]
            if not missing_cols:
                continue
            if n % 10 == 0 or n == 1:
                print(f"  lookup {n}/{len(rows_to_process)} id={df.at[idx, 'id']}")
            need_climate = any(
                cell_empty(df.at[idx, c]) for c in (PRECIP_COL, ELEV_COL, TEMP_COL)
            )
            need_soil = cell_empty(df.at[idx, SOIL_COL])
            if not need_climate and not need_soil:
                continue
            try:
                looked = lookup_env_for_coords(
                    df.at[idx, COORDS_COL],
                    df.at[idx, country_col],
                    climate_cache,
                    soil_cache,
                    session,
                    need_climate=need_climate,
                    need_soil=need_soil,
                    elev_tif=elev_tif,
                    wc_dir=wc_dir,
                    tile_cache=tile_cache,
                )
            except Exception as exc:
                print(f"  WARN id={df.at[idx, 'id']}: {exc}", file=sys.stderr)
                continue
            for col in missing_cols:
                if col in looked and looked[col]:
                    df.at[idx, col] = looked[col]
                    filled_counts[col] += 1

        disk_cache["climate"] = climate_cache
        disk_cache["soil"] = soil_cache
        save_cache(cache_path, disk_cache)

    sub = df[mask]
    print("\nAfter processing (status_final=yes):")
    for col in (PRECIP_COL, SOIL_COL, ELEV_COL, TEMP_COL):
        n = int((~is_empty(sub[col])).sum())
        print(f"  {col}: {n}/{len(sub)} filled")

    args.output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(args.output, index=False, encoding="utf-8")
    print(f"\nWrote {args.output}")
    print("Filled from APIs:", filled_counts)
    print(f"Climate cache size: {len(climate_cache)}, soil cache: {len(soil_cache)}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
