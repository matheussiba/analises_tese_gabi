"""WorldClim 2.1 point sampling (elevation + bioclim from country tiles)."""

from __future__ import annotations

import zipfile
from pathlib import Path
from urllib.request import urlretrieve

import rasterio
from rasterio.windows import Window

ISO_BASE = "https://geodata.ucdavis.edu/climate/worldclim/2_1/tiles/iso"
ELEV_ZIP_URL = "https://geodata.ucdavis.edu/climate/worldclim/2_1/base/wc2.1_30s_elev.zip"

COUNTRY_ISO = {
    "brazil": "BRA",
    "brasil": "BRA",
    "china": "CHN",
    "mexico": "MEX",
    "costa rica": "CRI",
    "india": "IND",
    "thailand": "THA",
    "malaysia": "MYS",
    "puerto rico": "PRI",
    "australia": "AUS",
    "panama": "PAN",
    "indonesia": "IDN",
    "uganda": "UGA",
    "ecuador": "ECU",
    "equador": "ECU",
    "colombia": "COL",
    "peru": "PER",
    "ethiopia": "ETH",
    "kenya": "KEN",
    "south africa": "ZAF",
    "ghana": "GHA",
    "cambodia": "KHM",
    "cambodian": "KHM",
    "sri lanka": "LKA",
    "guyana": "GUY",
    "democratic republic of the congo": "COD",
    "cameroon": "CMR",
    "u.s. virgin islands": "VIR",
    "colombia and venezuela": "COL",
    "venezuela": "VEN",
    "vietnam": "VNM",
    "mozambique": "MOZ",
    "madagascar": "MDG",
    "philippines": "PHL",
}


def country_to_iso(country: str) -> str | None:
    if not country or not str(country).strip():
        return None
    key = str(country).split(";")[0].strip().lower()
    return COUNTRY_ISO.get(key)


def ensure_elevation(data_dir: Path) -> Path:
    data_dir.mkdir(parents=True, exist_ok=True)
    elev_tif = data_dir / "wc2.1_30s_elev.tif"
    if elev_tif.exists() and elev_tif.stat().st_size > 1_000_000:
        return elev_tif
    zip_path = data_dir / "wc2.1_30s_elev.zip"
    if not zip_path.exists():
        print(f"Downloading elevation (~338 MB) ...")
        urlretrieve(ELEV_ZIP_URL, zip_path)
    print("Extracting elevation GeoTIFF ...")
    with zipfile.ZipFile(zip_path, "r") as zf:
        for name in zf.namelist():
            if name.endswith(".tif"):
                zf.extract(name, data_dir)
                extracted = data_dir / name
                if extracted != elev_tif:
                    extracted.replace(elev_tif)
                break
    return elev_tif


def ensure_country_layers(iso: str, data_dir: Path) -> dict[str, Path]:
    data_dir.mkdir(parents=True, exist_ok=True)
    paths: dict[str, Path] = {}
    for kind in ("bio", "prec", "tavg"):
        fname = f"{iso}_wc2.1_30s_{kind}.tif"
        dest = data_dir / fname
        if dest.exists() and dest.stat().st_size > 1000:
            paths[kind] = dest
            continue
        url = f"{ISO_BASE}/{fname}"
        print(f"  Downloading {fname} ...")
        try:
            urlretrieve(url, dest)
        except Exception as exc:
            print(f"    skip {fname}: {exc}")
            continue
        if dest.exists() and dest.stat().st_size > 1000:
            paths[kind] = dest
    return paths


def _read_band(path: Path, lon: float, lat: float, band: int) -> float | None:
    with rasterio.open(path) as src:
        row, col = src.index(lon, lat)
        if not (0 <= row < src.height and 0 <= col < src.width):
            return None
        val = float(src.read(band, window=Window(col, row, 1, 1))[0, 0])
        if src.nodata is not None and val == src.nodata:
            return None
        return val


def _read_stack_mean(path: Path, lon: float, lat: float) -> float | None:
    with rasterio.open(path) as src:
        row, col = src.index(lon, lat)
        if not (0 <= row < src.height and 0 <= col < src.width):
            return None
        vals = []
        for band in range(1, src.count + 1):
            v = float(src.read(band, window=Window(col, row, 1, 1))[0, 0])
            if src.nodata is None or v != src.nodata:
                vals.append(v)
        return sum(vals) / len(vals) if vals else None


def _read_stack_sum(path: Path, lon: float, lat: float) -> float | None:
    with rasterio.open(path) as src:
        row, col = src.index(lon, lat)
        if not (0 <= row < src.height and 0 <= col < src.width):
            return None
        total = 0.0
        n = 0
        for band in range(1, src.count + 1):
            v = float(src.read(band, window=Window(col, row, 1, 1))[0, 0])
            if src.nodata is None or v != src.nodata:
                total += v
                n += 1
        return total if n else None


def sample_climate(
    lat: float,
    lon: float,
    iso: str,
    data_dir: Path,
    elev_tif: Path,
    tile_cache: dict[str, dict[str, Path]],
) -> dict[str, float]:
    elev = _read_band(elev_tif, lon, lat, 1)
    if iso not in tile_cache:
        tile_cache[iso] = ensure_country_layers(iso, data_dir)
    layers = tile_cache[iso]

    temp_c: float | None = None
    precip_mm: float | None = None

    bio = layers.get("bio")
    if bio and bio.stat().st_size > 100_000:
        bio1 = _read_band(bio, lon, lat, 1)
        bio12 = _read_band(bio, lon, lat, 12)
        if bio1 is not None:
            temp_c = bio1 / 10.0
        if bio12 is not None:
            precip_mm = bio12

    if temp_c is None and layers.get("tavg"):
        mean_monthly = _read_stack_mean(layers["tavg"], lon, lat)
        if mean_monthly is not None:
            temp_c = mean_monthly / 10.0 if mean_monthly > 80 else mean_monthly

    if precip_mm is None and layers.get("prec"):
        precip_mm = _read_stack_sum(layers["prec"], lon, lat)

    if temp_c is None or precip_mm is None:
        raise ValueError(f"No climate raster value for {iso} at {lat},{lon}")

    return {
        "precipitation_mm": precip_mm,
        "temperature_c": temp_c,
        "elevation_m": elev if elev is not None else float("nan"),
    }
