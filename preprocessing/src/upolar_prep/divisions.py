"""Division events -> uPolar's RLS flag (and per-track generation counts).

Two methods:
* lineage: a division happens when a track is born with a parent (from the linker).
* area_peaks: peaks of the summed cell area in the ROI (Ghafari et al., IEEE ICCRD 2022 found this
  far more reliable for yeast RLS than counting lineage branches: R^2 0.65 vs 0.05 against manual).
"""
from __future__ import annotations

import numpy as np
import pandas as pd
from scipy.signal import find_peaks


def mother_track(df: pd.DataFrame) -> int:
    """The persistent cell: longest track, ties broken by larger median area."""
    if df.empty or not (df["track_id"] > 0).any():
        return 0
    g = df[df["track_id"] > 0].groupby("track_id").agg(n=("frame", "size"), a=("Area", "median"))
    return int(g.sort_values(["n", "a"], ascending=False).index[0])


def area_signal(df: pd.DataFrame, T: int, smooth: int = 1) -> np.ndarray:
    s = np.zeros(T)
    tot = df.groupby("frame")["Area"].sum()
    s[tot.index.to_numpy(int)] = tot.to_numpy()
    if smooth > 1:
        s = np.convolve(s, np.ones(smooth) / smooth, mode="same")
    return s


def detect(df: pd.DataFrame, T: int, cfg) -> list[tuple[int, int]]:
    """Return division events as (frame, parent_track)."""
    if cfg.method == "none" or df.empty:
        return []
    mom = mother_track(df)
    if cfg.method == "lineage":
        born = df[df["parent_id"] > 0].groupby("track_id").agg(frame=("frame", "min"), parent=("parent_id", "first"))
        ev = sorted({(int(f), int(p)) for f, p in zip(born["frame"], born["parent"])})  # split: 2 children, 1 event
        if cfg.count == "mother":
            ev = [e for e in ev if e[1] == mom]
        return ev
    if cfg.method == "area_peaks":
        s = area_signal(df, T, cfg.smooth)
        nz = s[s > 0]
        prom = cfg.peak_prominence if cfg.peak_prominence is not None else (0.25 * np.median(nz) if nz.size else 0)
        peaks, _ = find_peaks(s, distance=max(1, cfg.peak_distance), prominence=prom)
        return [(int(f), mom) for f in peaks]
    raise ValueError(cfg.method)


def annotate(df: pd.DataFrame, T: int, cfg) -> tuple[pd.DataFrame, list[tuple[int, int]]]:
    df = df.copy()
    df["RLS"] = 0
    df["generation"] = 0
    mom = mother_track(df)
    df["is_mother"] = (df["track_id"] == mom) & (mom > 0)
    events = detect(df, T, cfg)
    for f, p in events:
        here = df.index[(df["frame"] == f) & (df["track_id"] == p)]
        if len(here) == 0:                                   # split style: parent ended, flag a child
            here = df.index[(df["frame"] == f) & (df["parent_id"] == p)]
        if len(here) == 0:
            here = df.index[df["frame"] == f]
        if len(here):
            df.loc[here[0], "RLS"] = 1
        if p:
            df.loc[(df["track_id"] == p) & (df["frame"] >= f), "generation"] += 1
    return df, events
