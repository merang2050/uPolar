"""Per-row quality flags (semicolon-joined in `qc_flag`)."""
from __future__ import annotations

import numpy as np
import pandas as pd


def flag(df: pd.DataFrame, shifts: np.ndarray | None, cfg) -> pd.DataFrame:
    df = df.copy()
    flags = [[] for _ in range(len(df))]
    if df.empty:
        df["qc_flag"] = ""
        return df
    pos = {ix: i for i, ix in enumerate(df.index)}
    counts = df.groupby("frame").size()
    full = counts.reindex(range(int(df["frame"].max()) + 1), fill_value=0)
    jumps = set(full.index[full.diff().abs() >= cfg.count_jump])
    if shifts is not None and len(shifts) > 1:
        step = np.r_[0, np.hypot(*np.diff(shifts, axis=0).T)]
        drift = set(np.nonzero(step > cfg.max_drift_px)[0])
    else:
        drift = set()
    a = df["Area"].to_numpy(float)
    med = np.median(a)
    mad = np.median(np.abs(a - med)) * 1.4826 or 1.0
    z = np.abs(a - med) / mad
    lens = df.groupby("track_id")["frame"].transform("size") if "track_id" in df else None
    for ix, row in df.iterrows():
        i = pos[ix]
        if row["frame"] in jumps:
            flags[i].append("count_jump")
        if row["frame"] in drift:
            flags[i].append("drift")
        if z[i] > cfg.area_z:
            flags[i].append("area_outlier")
        if lens is not None and row["track_id"] > 0 and lens[ix] < cfg.min_track_len:
            flags[i].append("short_track")
    df["qc_flag"] = [";".join(f) for f in flags]
    return df
