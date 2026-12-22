"""Repair lineages after linking, for fast-moving nuclei around mitosis.

close_gaps: a track that ends without dividing is joined to a parentless track that starts 1..n frames
later near where it was heading (velocity-predicted), one-to-one by optimal assignment. Mends mothers
and daughters that the linker loses for a few frames: on 180619DL13 most such breaks are a single frame
in which the segmenter missed a clearly visible nucleus. Works on a tracked table with frame, track_id,
parent_id, X, Y, Area.

(Making a new track that starts beside a bright nucleus into its sister was tried and dropped: on p0001
most such cases were a bright speck or a neighbour arriving, not a division.)
"""
from __future__ import annotations

import numpy as np
import pandas as pd
from scipy.optimize import linear_sum_assignment

BIG = 1e9


def _ends_starts(df: pd.DataFrame):
    d = df[df["track_id"] > 0].sort_values("frame")
    g = d.groupby("track_id")
    first, last = g.first(), g.last()
    dividing = set(d.loc[d["parent_id"] > 0, "parent_id"].astype(int))
    ends = last[(last["frame"] < d["frame"].max()) & ~last.index.isin(dividing)]
    starts = first[(first["parent_id"] == 0) & (first["frame"] > d["frame"].min())]
    return d, ends, starts


def _velocity(d: pd.DataFrame, tid: int, k: int = 3) -> np.ndarray:
    tr = d[d["track_id"] == tid].tail(k + 1)
    if len(tr) < 2:
        return np.zeros(2)
    dt = float(tr["frame"].iloc[-1] - tr["frame"].iloc[0]) or 1.0
    return np.array([tr["X"].iloc[-1] - tr["X"].iloc[0], tr["Y"].iloc[-1] - tr["Y"].iloc[0]]) / dt


def close_gaps(df: pd.DataFrame, max_frames: int = 3, max_distance: float = 50.0,
               area_ratio: float = 3.0) -> tuple[pd.DataFrame, int]:
    """Join broken tracks. Returns the table and the number of joins."""
    if df.empty or (df["track_id"] > 0).sum() == 0:
        return df, 0
    d, ends, starts = _ends_starts(df)
    if ends.empty or starts.empty:
        return df, 0
    E, S = ends.index.to_numpy(), starts.index.to_numpy()
    cost = np.full((len(E), len(S)), BIG)
    sf, sx, sy, sa = (starts[c].to_numpy(float) for c in ("frame", "X", "Y", "Area"))
    for i, e in enumerate(E):
        r = ends.loc[e]
        gap = sf - r["frame"]
        ok = (gap >= 1) & (gap <= max_frames) & (S != e)
        if not ok.any():
            continue
        v = _velocity(d, int(e))
        px, py = r["X"] + v[0] * gap, r["Y"] + v[1] * gap
        dist = np.minimum(np.hypot(sx - px, sy - py), np.hypot(sx - r["X"], sy - r["Y"]))
        allowed = max_distance * (1 + 0.5 * (gap - 1))
        ar = sa / max(float(r["Area"]), 1.0)
        ok &= (dist <= allowed) & (ar <= area_ratio) & (ar >= 1 / area_ratio)
        cost[i, ok] = dist[ok] / allowed[ok] + 0.1 * gap[ok]
    rows, cols = linear_sum_assignment(cost)
    join = {int(S[c]): int(E[r]) for r, c in zip(rows, cols) if cost[r, c] < BIG}
    if not join:
        return df, 0

    def root(t):
        while t in join:
            t = join[t]
        return t

    out = df.copy()
    m = {t: root(t) for t in join}
    out["track_id"] = out["track_id"].map(lambda t: m.get(int(t), int(t)))
    out["parent_id"] = out["parent_id"].map(lambda t: m.get(int(t), int(t)))
    return out, len(join)
