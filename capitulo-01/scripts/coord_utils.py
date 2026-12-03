"""Coordinate parsing shared across ETL scripts."""

from __future__ import annotations

import re

import pandas as pd


def normalize_lat_lon(a: float, b: float) -> tuple[float, float] | None:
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
