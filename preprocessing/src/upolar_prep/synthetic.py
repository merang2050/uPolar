"""Synthetic time-lapse movies with exact ground truth, for tests and demos.

* yeast_traps: a grid of microfluidic traps (bright U-shaped pillars) each holding a dark mother cell
  that buds on a schedule; buds grow, detach and wash out upward. Optional stage drift.
* mammalian: bright cells random-walking on a dark background that divide (split) at given frames.
"""
from __future__ import annotations

import numpy as np
from scipy import ndimage as ndi


def _disk(img, cy, cx, r, inside, rim=None):
    H, W = img.shape
    y0, y1 = max(0, int(cy - r - 2)), min(H, int(cy + r + 3))
    x0, x1 = max(0, int(cx - r - 2)), min(W, int(cx + r + 3))
    if y0 >= y1 or x0 >= x1:
        return
    yy, xx = np.mgrid[y0:y1, x0:x1]
    d = np.hypot(yy - cy, xx - cx)
    sub = img[y0:y1, x0:x1]
    sub[d < r] = inside
    if rim is not None:
        sub[(d >= r - 1) & (d < r)] = rim


def _trap(img, oy, ox, size, value):
    """Bright U-shaped pillars; the gate (opening) faces up."""
    s = size
    img[oy + int(0.35 * s): oy + int(0.80 * s), ox + int(0.22 * s): ox + int(0.30 * s)] = value
    img[oy + int(0.35 * s): oy + int(0.80 * s), ox + int(0.70 * s): ox + int(0.78 * s)] = value
    img[oy + int(0.72 * s): oy + int(0.80 * s), ox + int(0.22 * s): ox + int(0.78 * s)] = value


def trap_template(size=60, bg=0.6, pillar=0.85):
    img = np.full((size, size), bg, np.float32)
    _trap(img, 0, 0, size, pillar)
    return img


def yeast_traps(T=80, rows=2, cols=2, size=60, period=(8, 12), r_mother=4.5, r_bud=(2.5, 3.5),
                drift_step=0.6, noise=0.02, seed=0):
    """Return (stack, gt). gt = {"divisions": {trap_id: [0-based birth frames]}, "mother": {trap_id: (y, x)},
    "ref_point": (y, x) gate point inside each trap, "drift": (T,2) applied shifts}."""
    rng = np.random.default_rng(seed)
    H, W = rows * size, cols * size
    bg, pillar, cell, rim = 0.6, 0.85, 0.32, 0.15
    base = np.full((H, W), bg, np.float32)
    traps = {}
    for i in range(rows):
        for j in range(cols):
            tid = i * cols + j + 1
            oy, ox = i * size, j * size
            _trap(base, oy, ox, size, pillar)
            my, mx = oy + 0.62 * size, ox + 0.5 * size
            first = int(rng.integers(3, 8))
            births, b = [], first
            while b < T - 7:
                births.append(b)
                b += int(rng.integers(period[0], period[1] + 1))
            traps[tid] = {"mother": (my, mx), "births": births}
    shifts = np.zeros((T, 2))
    for t in range(1, T):
        shifts[t] = shifts[t - 1] + rng.uniform(-drift_step, drift_step, 2)
    stack = np.empty((T, H, W), np.float32)
    for t in range(T):
        img = base.copy()
        for tid, tr in traps.items():
            my, mx = tr["mother"]
            _disk(img, my, mx, r_mother, cell, rim)
            for b in tr["births"]:
                k = t - b
                if 0 <= k <= 2:                                   # growing bud attached at the gate side
                    rb = r_bud[0] + (r_bud[1] - r_bud[0]) * k / 2
                    _disk(img, my - (r_mother + rb + 0.5), mx, rb, cell, rim)
                elif 3 <= k <= 5:                                 # detached daughter washing out
                    rb = r_bud[1]
                    _disk(img, my - (r_mother + rb + 0.5) - 3 * (k - 2), mx + 0.5 * (k - 2), rb, cell, rim)
        img += rng.normal(0, noise, img.shape).astype(np.float32)
        stack[t] = ndi.shift(img, -shifts[t], order=1, mode="nearest")  # stage drift
    gt = {"divisions": {k: v["births"] for k, v in traps.items()},
          "mother": {k: v["mother"] for k, v in traps.items()},
          "ref_point": (0.30 * size, 0.5 * size), "drift": shifts}
    return stack, gt


def mammalian(T=30, size=160, n=6, r=6.0, step=1.2, divisions=((0, 10), (3, 18)), noise=0.03, seed=1):
    """Return (stack, gt). gt = {"tracks": DataFrame-like dict list (track_id, parent_id, start, end),
    "divisions": [(frame, parent_id)]}. Divisions are given as (initial cell index, frame)."""
    rng = np.random.default_rng(seed)
    g = int(np.ceil(np.sqrt(n)))
    pos = [np.array([(k // g + 0.5) * size / g, (k % g + 0.5) * size / g]) for k in range(n)]
    cells = {k + 1: {"p": pos[k], "r": r, "parent": 0, "start": 0, "end": None} for k in range(n)}
    alive = set(cells)
    div_at = {t: k + 1 for k, t in divisions}
    next_id = n + 1
    events = []
    stack = np.empty((T, size, size), np.float32)
    for t in range(T):
        if t in div_at and div_at[t] in alive:
            p = div_at[t]
            alive.discard(p)
            cells[p]["end"] = t - 1
            ang = rng.uniform(0, np.pi)
            off = np.array([np.sin(ang), np.cos(ang)]) * (r * 0.8 + 1)
            for sgn in (1, -1):
                cells[next_id] = {"p": cells[p]["p"] + sgn * off, "r": r * 0.8, "parent": p, "start": t, "end": None}
                alive.add(next_id)
                next_id += 1
            events.append((t, p))
        img = np.full((size, size), 0.1, np.float32)
        for k in sorted(alive):
            c = cells[k]
            if t > c["start"]:
                c["p"] = np.clip(c["p"] + rng.normal(0, step, 2), r + 2, size - r - 3)
            _disk(img, c["p"][0], c["p"][1], c["r"], 1.0)
        stack[t] = ndi.gaussian_filter(img, 1.0) + rng.normal(0, noise, img.shape)
    tracks = [{"track_id": k, "parent_id": c["parent"], "start": c["start"],
               "end": T - 1 if c["end"] is None else c["end"]} for k, c in cells.items()]
    return stack, {"tracks": tracks, "divisions": events}
