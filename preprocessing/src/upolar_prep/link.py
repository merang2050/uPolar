"""Link objects across frames into tracks with lineage (track_id, parent_id).

* HungarianLinker: optimal frame-to-frame assignment of centroids (scipy), with a displacement gate,
  short gap closing, and parent assignment for newborn objects. `division_style="bud"` keeps the
  mother's id through each budding (yeast in traps); `"split"` ends the parent and starts two
  children (Cell Tracking Challenge convention, mammalian mitosis).
* TrackastraLinker: transformer-based linking (Gallusser & Weigert, ECCV 2024), pretrained
  `general_2d`, divisions handled by the model. Always split style.
"""
from __future__ import annotations

import numpy as np
import pandas as pd
from scipy.optimize import linear_sum_assignment

from .features import extract

BIG = 1e9


class HungarianLinker:
    def __init__(self, cfg):
        self.cfg = cfg

    def __call__(self, masks, imgs, feats: pd.DataFrame) -> pd.DataFrame:
        c = self.cfg
        feats = feats.sort_values(["frame", "label"]).reset_index(drop=True).copy()
        tid = np.zeros(len(feats), np.int64)
        parent = np.zeros(len(feats), np.int64)
        active: dict[int, tuple] = {}                           # track -> (last frame, position, row index)
        zs = None
        if "Z" in feats and feats["Z"].notna().any():          # 3D: z planes scaled to lateral pixels
            zs = float(getattr(c, "z_anisotropy", None) or 1.0)
        pos = lambda ri: np.array([feats.at[ri, "X"], feats.at[ri, "Y"]] +
                                  ([feats.at[ri, "Z"] * zs] if zs is not None else []))
        parent_of: dict[int, int] = {}
        next_id = 1
        for t, cur in feats.groupby("frame", sort=True):
            idx = cur.index.to_numpy()
            xy = cur[["X", "Y"]].to_numpy()
            if zs is not None:
                xy = np.c_[xy, cur["Z"].to_numpy() * zs]
            cand = [k for k, v in active.items() if t - v[0] <= c.max_gap]
            assigned = {}                                       # row index -> track id
            if cand:
                pxy = np.array([active[k][1] for k in cand])
                cost = np.sqrt(((pxy[:, None, :] - xy[None, :, :]) ** 2).sum(-1))
                cost[cost > c.max_distance] = BIG
                r, q = linear_sum_assignment(cost)
                for i, j in zip(r, q):
                    if cost[i, j] < BIG:
                        assigned[idx[j]] = cand[i]
            continuing = {k: ri for ri, k in assigned.items()}  # track id -> row at t
            newborn = [ri for ri in idx if ri not in assigned]
            for ri in newborn:
                assigned[ri] = next_id
                parent_of[next_id] = 0
                next_id += 1
            # parent assignment for newborns: nearest track that is present now (bud) or just before (split)
            if c.parent_max_distance:
                for ri in newborn:
                    here = pos(ri)
                    best, bd = 0, c.parent_max_distance
                    for k, (lf, ppos, _) in active.items():
                        if t - lf > c.max_gap:
                            continue
                        q = pos(continuing[k]) if k in continuing else ppos
                        d = float(np.sqrt(((q - here) ** 2).sum()))
                        if d <= bd:
                            best, bd = k, d
                    if not best:
                        continue
                    child = assigned[ri]
                    parent_of[child] = best
                    if c.division_style == "split" and best in continuing:
                        # parent ends at t-1; its continuation becomes the second child
                        cont_row = continuing.pop(best)
                        sib = next_id
                        next_id += 1
                        parent_of[sib] = best
                        assigned[cont_row] = sib
                        active.pop(best, None)
            for ri, k in assigned.items():
                tid[ri] = k
                active[k] = (t, pos(ri), ri)
        feats["track_id"] = tid
        feats["parent_id"] = [parent_of.get(int(k), 0) for k in tid]
        return feats


class TrackastraLinker:
    _model_cache: dict = {}

    def __init__(self, cfg, device="auto"):
        self.cfg = cfg
        if device == "auto":
            import torch
            device = "cuda" if torch.cuda.is_available() else "cpu"
        self.device = device

    def _model(self):
        key = (self.cfg.trackastra_model, self.device)
        if key not in self._model_cache:
            from trackastra.model import Trackastra
            self._model_cache[key] = Trackastra.from_pretrained(self.cfg.trackastra_model, device=self.device)
        return self._model_cache[key]

    def __call__(self, masks, imgs, feats: pd.DataFrame) -> pd.DataFrame:
        from trackastra.tracking.utils import ctc_tracklets
        out = feats.copy()
        if masks.max() == 0 or not len(out):
            out["track_id"], out["parent_id"] = 0, 0
            return out
        s = max(1, int(self.cfg.trackastra_downsample))
        if s > 1:                                          # link on a reduced copy (memory); features stay full-res
            sl = (slice(None),) * (masks.ndim - 2) + (slice(None, None, s), slice(None, None, s))
            masks, imgs = np.ascontiguousarray(masks[sl]), np.ascontiguousarray(imgs[sl])
        graph, _ = self._model().track(imgs, masks, mode=self.cfg.trackastra_mode, progbar_class=_Silent)
        # tracklet ids and parents straight from the graph (same numbering as trackastra's graph_to_ctc),
        # without building relabelled masks
        node_track, key_track, parent_of = {-1: 0}, {}, {}
        for i, tr in enumerate(sorted(ctc_tracklets(graph, frame_attribute="time")), 1):
            for n in tr.nodes:
                key_track[(int(graph.nodes[n]["time"]), int(graph.nodes[n]["label"]))] = i
            node_track[tr.nodes[-1]] = i
            parent_of[i] = tr.parent
        parent_id = {i: node_track.get(p, 0) for i, p in parent_of.items()}
        out["track_id"] = [key_track.get((int(f), int(l)), 0) for f, l in zip(out["frame"], out["label"])]
        lost = out["track_id"] == 0                        # objects the linker did not see (e.g. tiny after downsampling)
        if lost.any():
            start = int(out["track_id"].max()) + 1
            out.loc[lost, "track_id"] = np.arange(start, start + int(lost.sum()))
        out["track_id"] = out["track_id"].astype(np.int64)
        out["parent_id"] = out["track_id"].map(parent_id).fillna(0).astype(np.int64)
        return out


class _Silent:                                                     # tqdm stand-in
    def __init__(self, it=None, *a, **k):
        self.it = it

    def __iter__(self):
        return iter(self.it)

    def __enter__(self):
        return self

    def __exit__(self, *a):
        return False

    def update(self, *a, **k):
        pass

    def close(self):
        pass

    def set_description(self, *a, **k):
        pass


def make_linker(cfg, device="auto"):
    return TrackastraLinker(cfg, device) if cfg.backend == "trackastra" else HungarianLinker(cfg)
