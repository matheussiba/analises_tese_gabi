#!/usr/bin/env python3
"""Fill biome and ecoregion from coordinates (RESOLVE Ecoregions 2017)."""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

import geopandas as gpd
import pandas as pd
from shapely.geometry import Point


def normalize_lat_lon(a: float, b: float) -> tuple[float, float] | None:
    """Return (lat, lon); swap when values look like lon, lat (e.g. -76, 5.5)."""
    candidates = [(a, b), (b, a)]
    valid = [
        (lat, lon)
        for lat, lon in candidates
        if abs(lat) <= 90 and abs(lon) <= 180
    ]
    if not valid:
        return None
    if len(valid) == 1:
        return valid[0]
    # Both valid: prefer lat,lon when first value looks like longitude (Americas etc.)
    if abs(a) > abs(b) and abs(a) > 35:
        return (b, a)
    return (a, b)


def parse_coords(s: object) -> list[tuple[float, float]]:
    if pd.isna(s) or not str(s).strip():
        return []
    text = str(s).strip()
    if not re.search(r"-?\d", text):
        return []
    pairs: list[tuple[float, float]] = []
    for part in text.split(";"):
        nums = [n for n in re.split(r"[\s,]+", part.strip()) if n]
        if len(nums) < 2:
            continue
        try:
            a, b = float(nums[0]), float(nums[1])
        except ValueError:
            continue
        norm = normalize_lat_lon(a, b)
        if norm is not None:
            pairs.append(norm)
    return pairs


def lookup_point(
    lat: float,
    lon: float,
    ecoregions: gpd.GeoDataFrame,
    max_nearest_deg: float = 0.05,
) -> tuple[str | float, str | float]:
    pt = gpd.GeoDataFrame(geometry=[Point(lon, lat)], crs="EPSG:4326").to_crs(
        ecoregions.crs
    )
    joined = gpd.sjoin(
        pt,
        ecoregions[["BIOME_NAME", "ECO_NAME", "geometry"]],
        how="left",
        predicate="within",
    )
    if len(joined) and pd.notna(joined.iloc[0]["BIOME_NAME"]):
        row = joined.iloc[0]
        biome = str(row["BIOME_NAME"])
        eco = str(row["ECO_NAME"])
        if biome != "N/A" and eco != "Rock and Ice":
            return biome, eco

    eco_proj = ecoregions.to_crs(epsg=3857)
    pt_proj = pt.to_crs(epsg=3857)
    dists = eco_proj.geometry.distance(pt_proj.geometry.iloc[0])
    idx = int(dists.idxmin())
    if float(dists.loc[idx]) > max_nearest_deg * 111_000:
        return float("nan"), float("nan")
    row = ecoregions.loc[idx]
    return str(row["BIOME_NAME"]), str(row["ECO_NAME"])


def join_unique(values: list[str], sep: str = "; ") -> str | float:
    seen: list[str] = []
    for v in values:
        v = str(v).strip()
        if v and v not in seen:
            seen.append(v)
    return sep.join(seen) if seen else float("nan")


def lookup_table(
    coord_strings: pd.Series,
    ecoregions: gpd.GeoDataFrame,
) -> pd.DataFrame:
    out_rows = []
    for row_id, coord_str in coord_strings.items():
        biomes: list[str] = []
        ecoregs: list[str] = []
        for lat, lon in parse_coords(coord_str):
            biome, eco = lookup_point(lat, lon, ecoregions)
            if pd.notna(biome):
                biomes.append(str(biome))
            if pd.notna(eco):
                ecoregs.append(str(eco))
        out_rows.append(
            {
                "row_id": row_id,
                "biome": join_unique(biomes),
                "ecoregion": join_unique(ecoregs),
            }
        )
    return pd.DataFrame(out_rows)


def is_empty(series: pd.Series) -> pd.Series:
    s = series.astype("string")
    return s.isna() | (s.str.strip() == "")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--shp", type=Path, required=True)
    parser.add_argument("--skiprows", type=int, default=0)
    args = parser.parse_args()

    if not args.shp.exists():
        print(f"Shapefile not found: {args.shp}", file=sys.stderr)
        return 1

    print(f"Reading {args.input} ...")
    df = pd.read_csv(args.input, skiprows=args.skiprows, encoding="utf-8", dtype=str)
    df = df.fillna("")

    coords_col = "coordinates (decimal degree)"
    for col in ("status_final", coords_col, "biome", "ecoregion"):
        if col not in df.columns:
            print(f"Missing column: {col}", file=sys.stderr)
            return 1

    is_yes = df["status_final"].str.lower().str.strip() == "yes"
    suspect = is_yes & (df["ecoregion"].str.strip() == "Rock and Ice") & is_empty(df["biome"])
    need = is_yes & (is_empty(df["biome"]) | is_empty(df["ecoregion"]) | suspect)
    need &= ~is_empty(df[coords_col])

    n_need = int(need.sum())
    print(f"Rows status_final=yes: {is_yes.sum()}")
    print(f"Rows to fill (empty biome/ecoregion + coords): {n_need}")

    if n_need == 0:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        df.to_csv(args.output, index=False, encoding="utf-8")
        print(f"Nothing to fill. Wrote {args.output}")
        return 0

    print(f"Loading shapefile {args.shp} ...")
    ecoregions = gpd.read_file(args.shp)

    looked = lookup_table(df.loc[need, coords_col], ecoregions)
    looked = looked.set_index("row_id")

    filled_biome = 0
    filled_eco = 0
    for row_id, row in looked.iterrows():
        was_suspect = bool(suspect.loc[row_id]) if row_id in suspect.index else False
        if (
            is_empty(df.loc[[row_id], "biome"]).iloc[0] or was_suspect
        ) and pd.notna(row["biome"]):
            df.at[row_id, "biome"] = row["biome"]
            filled_biome += 1
        if (
            is_empty(df.loc[[row_id], "ecoregion"]).iloc[0] or was_suspect
        ) and pd.notna(row["ecoregion"]):
            df.at[row_id, "ecoregion"] = row["ecoregion"]
            filled_eco += 1

    yes = df[is_yes]
    still = yes[is_empty(yes["biome"]) | is_empty(yes["ecoregion"])]
    print(f"Filled biome: {filled_biome}, ecoregion: {filled_eco}")
    print(
        f"After — biome: {(~is_empty(yes['biome'])).sum()}/{len(yes)}, "
        f"ecoregion: {(~is_empty(yes['ecoregion'])).sum()}/{len(yes)}"
    )
    print(f"Still empty (yes): {len(still)}")

    args.output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(args.output, index=False, encoding="utf-8")
    print(f"Wrote {args.output}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
