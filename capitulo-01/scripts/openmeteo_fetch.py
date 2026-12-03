"""Open-Meteo helpers with batching, retries, and disk cache."""

from __future__ import annotations

import json
import statistics
import time
from pathlib import Path

import requests

CLIMATE_START = "1991-01-01"
CLIMATE_END = "2020-12-31"
CLIMATE_YEARS = 30
BATCH_ELEV = 100
CLIMATE_PAUSE_S = 3.0
RETRY_429_S = 90


def cache_key(lat: float, lon: float) -> str:
    return f"{round(lat, 4)},{round(lon, 4)}"


def load_cache(path: Path) -> dict:
    if path.exists():
        return json.loads(path.read_text(encoding="utf-8"))
    return {"climate": {}, "soil": {}}


def save_cache(path: Path, cache: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(cache, indent=2), encoding="utf-8")


def batch_elevation(
    points: list[tuple[float, float]], session: requests.Session
) -> dict[str, float]:
    out: dict[str, float] = {}
    for i in range(0, len(points), BATCH_ELEV):
        chunk = points[i : i + BATCH_ELEV]
        lats = ",".join(str(p[0]) for p in chunk)
        lons = ",".join(str(p[1]) for p in chunk)
        resp = session.get(
            "https://api.open-meteo.com/v1/elevation",
            params={"latitude": lats, "longitude": lons},
            timeout=60,
        )
        resp.raise_for_status()
        data = resp.json()
        for (lat, lon), elev in zip(chunk, data["elevation"]):
            out[cache_key(lat, lon)] = float(elev)
        time.sleep(1.0)
    return out


def fetch_climate(
    lat: float,
    lon: float,
    session: requests.Session,
    elev_fallback: float | None = None,
) -> dict[str, float]:
    last_err: Exception | None = None
    for attempt in range(6):
        try:
            if attempt:
                time.sleep(RETRY_429_S)
            else:
                time.sleep(CLIMATE_PAUSE_S)
            resp = session.get(
                "https://archive-api.open-meteo.com/v1/archive",
                params={
                    "latitude": lat,
                    "longitude": lon,
                    "start_date": CLIMATE_START,
                    "end_date": CLIMATE_END,
                    "daily": "temperature_2m_mean,precipitation_sum",
                    "timezone": "auto",
                },
                timeout=120,
            )
            if resp.status_code == 429:
                last_err = requests.HTTPError("429", response=resp)
                continue
            resp.raise_for_status()
            data = resp.json()
            daily = data["daily"]
            temps = [t for t in daily["temperature_2m_mean"] if t is not None]
            prec = [p for p in daily["precipitation_sum"] if p is not None]
            if not temps or not prec:
                raise ValueError("Incomplete climate series")
            elev = float(data.get("elevation", elev_fallback or float("nan")))
            return {
                "precipitation_mm": sum(prec) / CLIMATE_YEARS,
                "temperature_c": statistics.mean(temps),
                "elevation_m": elev,
            }
        except Exception as exc:
            last_err = exc
    raise last_err or RuntimeError("Climate fetch failed")
