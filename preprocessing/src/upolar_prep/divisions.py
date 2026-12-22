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


def debris_tracks(df: pd.DataFrame, area_frac: float, intensity_mult: float) -> set[int]:
    """Tracks that stay small and bright for their whole life (dead-cell specks, debris)."""
    d = df[df["track_id"] > 0]
    if d.empty or "mean_intensity" not in d or d["mean_intensity"].isna().all():
        return set()
    med_area = float(d["Area"].median())
    rel = d["mean_intensity"] / d.groupby("frame")["mean_intensity"].transform("median")
    g = d.assign(rel=rel).groupby("track_id").agg(a=("Area", "median"), i=("rel", "median"))
    return set(g.index[(g["a"] < area_frac * med_area) & (g["i"] > intensity_mult * 1.0)].astype(int))


def check_lineage(df: pd.DataFrame, cfg) -> tuple[pd.DataFrame, dict]:
    """Keep only plausible divisions; children of rejected splits lose their parent (or, with
    cfg.continue_rejected, the child nearest the parent's last position continues the parent's track).
    Drops debris tracks."""
    df = df.copy()
    info = {"splits": 0, "accepted": 0, "rejected_daughters": 0, "rejected_debris_parent": 0,
            "rejected_no_condensation": 0, "rejected_not_bright": 0, "debris_tracks_dropped": 0}
    if df.empty or "parent_id" not in df:
        return df, info
    med_area = float(df.loc[df["track_id"] > 0, "Area"].median()) if (df["track_id"] > 0).any() else 0.0
    rel_int = None
    if cfg.mitosis_brightness is not None and "mean_intensity" in df and df["mean_intensity"].notna().any():
        rel_int = df["mean_intensity"] / df.groupby("frame")["mean_intensity"].transform("median")
    debris = debris_tracks(df, cfg.debris_area, cfg.debris_intensity) if cfg.debris_area is not None else set()
    kids = df[df["parent_id"] > 0].groupby("parent_id")["track_id"].unique()
    keep_kids, rejected = set(), []
    for p, ch in kids.items():
        info["splits"] += 1
        p = int(p)
        ok = True
        if len(ch) < cfg.min_daughters:
            ok = False; info["rejected_daughters"] += 1
        elif p in debris:
            ok = False; info["rejected_debris_parent"] += 1
        elif cfg.mitosis_shrink is not None:
            par = df[df["track_id"] == p]
            last = float(par.loc[par["frame"] == par["frame"].max(), "Area"].sum()) if len(par) else np.inf
            if not last <= cfg.mitosis_shrink * med_area:
                ok = False; info["rejected_no_condensation"] += 1
        if ok and rel_int is not None:
            par = df[df["track_id"] == p]
            b = float(rel_int.loc[par.index[par["frame"] == par["frame"].max()]].max()) if len(par) else 0.0
            if not b >= cfg.mitosis_brightness:
                ok = False; info["rejected_not_bright"] += 1
        if ok:
            info["accepted"] += 1
            keep_kids.update(int(c) for c in ch)
        else:
            rejected.append((p, [int(c) for c in ch]))
    if cfg.continue_rejected and rejected:
        last_frame = df.groupby("track_id")["frame"].max()
        rejected.sort(key=lambda pc: last_frame.get(pc[0], 0))
        alias = {}
        def cur(t):
            while t in alias:
                t = alias[t]
            return t
        for p, ch in rejected:
            p = cur(p)
            par = df[df["track_id"] == p]
            if par.empty:
                df.loc[df["track_id"].isin(ch), "parent_id"] = 0
                continue
            end = par.loc[par["frame"].idxmax()]
            pool = [c for c in ch if c not in debris] or ch
            starts = df[df["track_id"].isin(pool)].sort_values("frame").groupby("track_id").first()
            starts = starts[starts["frame"] > end["frame"]]
            if starts.empty:
                df.loc[df["track_id"].isin(ch), "parent_id"] = 0
                continue
            c = int(np.hypot(starts["X"] - end["X"], starts["Y"] - end["Y"]).idxmin())
            df.loc[df["track_id"].isin(ch), "parent_id"] = 0
            df.loc[df["track_id"] == c, "parent_id"] = int(par["parent_id"].iloc[0])
            df.loc[df["track_id"] == c, "track_id"] = p
            df.loc[df["parent_id"] == c, "parent_id"] = p
            alias[c] = p
            info["continued"] = info.get("continued", 0) + 1
    else:
        for p, ch in rejected:
            df.loc[df["track_id"].isin(ch), "parent_id"] = 0
    if cfg.continue_rejected and rejected and cfg.debris_area is not None:   # tracks changed: re-check
        debris = debris_tracks(df, cfg.debris_area, cfg.debris_intensity)
    drop = debris - keep_kids - set(df.loc[df["parent_id"] > 0, "parent_id"].astype(int))   # never orphan kids
    info["debris_tracks_dropped"] = len(drop)
    if drop:
        df = df[~df["track_id"].isin(drop)].copy()
    return df, info


def annotate(df: pd.DataFrame, T: int, cfg, checked: bool = False) -> tuple[pd.DataFrame, list[tuple[int, int]]]:
    """checked: the lineage checks already ran (the pipeline runs them before gap closing); running them
    again would re-judge debris against a median that the first pass changed."""
    df = df.copy()
    if cfg.method == "lineage" and not checked and (cfg.min_daughters > 1 or cfg.mitosis_shrink is not None
                                    or cfg.mitosis_brightness is not None or cfg.debris_area is not None):
        df, _ = check_lineage(df, cfg)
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
