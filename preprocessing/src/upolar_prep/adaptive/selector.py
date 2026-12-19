"""Choose the segmentation model and scale for a movie without ground truth.

Algorithm (validated on 4 Cell Tracking Challenge datasets, see reports/Accuracy_benchmark_CTC.md):
1. Probe frames: `n_probe` frames spread evenly over the movie (and over ROIs). Frames larger than
   `probe_size` are cut to the crop of that size with the most image structure, so the selector costs
   the same on a 2048 px field as on a 768 px one; the chosen model still runs on whole frames.
2. Candidates: a small set of strong generalist models (default Cellpose-SAM, μSAM2 APG, μSAM2 AIS).
   Nucleus specialists (StarDist, InstanSeg) are added only when `include_specialists` is set, because
   they are "consistently wrong" on whole cells and then win on consistency.
3. Scale: a pilot pass measures the median object diameter; if objects are small (< 15 px) upsampled
   variants (x2 and x round(30 / d)) of each candidate are added (models are trained around 30 px).
4. Score: consistency of each candidate's masks under 2 noise perturbations (Talks et al. 2025),
   set to 0 when the output collapses (no objects, or > 90 % foreground). Median over probe frames.
5. Pick the highest score. Every number is returned for the run manifest.
Candidates are loaded one at a time and released, so peak GPU memory is that of the largest model.
"""
from __future__ import annotations

import copy
import time

import numpy as np
from skimage import transform

from ..segment import make_segmenter, normalize
from . import scoring

DEFAULT_CANDIDATES = [
    {"name": "cellpose_cpsam_v2", "backend": "cellpose", "model": "cpsam_v2"},
    {"name": "musam2_apg", "backend": "musam2", "musam2_mode": "apg"},
    {"name": "musam2_ais", "backend": "musam2", "musam2_mode": "ais"},
]
SPECIALISTS = [
    {"name": "stardist_fluo", "backend": "stardist", "model": "2D_versatile_fluo"},
    {"name": "instanseg_cells", "backend": "instanseg", "instanseg_target": "cells"},
]


def _collapsed(lab: np.ndarray) -> bool:
    return lab.max() == 0 or (lab > 0).mean() > 0.9


def _median_diameter(labs) -> float:
    areas = np.concatenate([np.bincount(l.ravel())[1:] for l in labs] or [np.array([])])
    areas = areas[areas > 0]
    return float(2 * np.sqrt(np.median(areas) / np.pi)) if len(areas) else np.nan


def _variant_cfg(base_cfg, cand: dict, upsample: float, frame_shape):
    cfg = copy.copy(base_cfg)
    for k, v in cand.items():
        if k != "name":
            setattr(cfg, k, v)
    cfg.upsample = upsample
    big = max(frame_shape) * upsample > 640
    if cand.get("musam2_mode") == "apg" and big:          # APG needs tiling above ~512 px on a 4 GB GPU
        cfg.tile_shape, cfg.halo = (384, 384), (64, 64)
    return cfg


def _run(cfg, pixel_size_um, imgs):
    """Segment already-normalised frames with one candidate at its scale; labels at input size."""
    seg = make_segmenter(cfg, pixel_size_um)
    try:
        up = cfg.upsample
        x = [transform.rescale(i, up, order=1, preserve_range=True).astype(np.float32) for i in imgs] if up != 1 else imgs
        labs = [np.asarray(l).astype(np.int32) for l in seg.segment_frames(x)]
        if up != 1:
            labs = [transform.resize(l, i.shape, order=0, preserve_range=True, anti_aliasing=False).astype(np.int32)
                    for l, i in zip(labs, imgs)]
        return labs
    finally:
        seg.close()


def _textured_crop(f: np.ndarray, size: int | None) -> np.ndarray:
    """The size x size window (on a half-overlapping grid) with the largest intensity spread."""
    if not size or max(f.shape) <= size:
        return f
    sy, sx = min(size, f.shape[0]), min(size, f.shape[1])
    best, key = (0, 0), -1.0
    for y in range(0, f.shape[0] - sy + 1, max(1, sy // 2)):
        for x in range(0, f.shape[1] - sx + 1, max(1, sx // 2)):
            w = f[y:y + sy, x:x + sx]
            k = float(np.percentile(w, 99) - np.percentile(w, 1))
            if k > key:
                best, key = (y, x), k
    y, x = best
    return f[y:y + sy, x:x + sx]


def probe_frames(crops: list[np.ndarray], n_probe: int) -> list[np.ndarray]:
    """crops: list of (T, Y, X) stacks (one per ROI). Returns up to n_probe 2D frames spread over time and ROIs."""
    T = crops[0].shape[0]
    times = np.unique(np.linspace(0, T - 1, n_probe).round().astype(int))
    out = []
    for i, t in enumerate(times):
        out.append(crops[i % len(crops)][t])
    return out[:n_probe]


def select(crops: list[np.ndarray], base_cfg, pixel_size_um=None, n_probe: int = 8, n_perturb: int = 2,
           include_specialists: bool = False, candidates: list[dict] | None = None, seed: int = 0, log=print,
           probe_size: int | None = 768):
    """Return (chosen segment config, report dict)."""
    cands = list(candidates or DEFAULT_CANDIDATES) + (SPECIALISTS if include_specialists else [])
    full_shape = crops[0].shape[1:]
    probes = [_textured_crop(normalize(f), probe_size) for f in probe_frames(crops, n_probe)]
    shape = probes[0].shape
    rng = np.random.default_rng(seed)
    batch = []
    for p in probes:
        batch.append(p)
        batch += [scoring.perturb(p, rng) for _ in range(n_perturb)]
    k = 1 + n_perturb

    # pilot pass for object scale with the first candidate at scale 1
    pilot = _run(_variant_cfg(base_cfg, cands[0], 1.0, shape), pixel_size_um, probes)
    d = _median_diameter(pilot)
    scales = [1.0]
    if np.isfinite(d) and d < 15:
        scales += sorted({2.0, float(min(6, max(2, round(30 / d))))})
    log(f"selector: {len(probes)} probe frames, median object diameter {d:.1f} px -> scales {scales}")

    results = []
    for cand in cands:
        for up in scales:
            name = cand["name"] + (f"_x{up:g}" if up != 1 else "")
            cfg = _variant_cfg(base_cfg, cand, up, shape)
            t0 = time.time()
            try:
                labs = _run(cfg, pixel_size_um, batch)
            except Exception as e:                           # OOM, missing env, ... -> drop candidate
                log(f"  {name}: failed ({type(e).__name__}: {str(e)[:120]})")
                results.append({"name": name, "score": None, "error": f"{type(e).__name__}: {str(e)[:200]}"})
                continue
            per_frame = []
            for i in range(len(probes)):
                base, perts = labs[i * k], labs[i * k + 1:(i + 1) * k]
                c = 0.0 if _collapsed(base) else float(np.mean([scoring.ars_fg(base, q) for q in perts]))
                per_frame.append(c)
            score = float(np.median(per_frame))
            sec = (time.time() - t0) / len(batch)
            results.append({"name": name, "cfg": {k_: v for k_, v in cand.items() if k_ != "name"} | {"upsample": up},
                            "score": round(score, 4), "per_frame": [round(x, 4) for x in per_frame],
                            "n_objects_median": float(np.median([b.max() for b in labs[::k]])),
                            "sec_per_image": round(sec, 3)})
            log(f"  {name}: consistency {score:.3f} ({sec:.2f} s/img)")
    ok = [r for r in results if r.get("score") is not None]
    if not ok:
        raise RuntimeError("no segmentation candidate ran successfully")
    best = max(ok, key=lambda r: r["score"])
    chosen = _variant_cfg(base_cfg, {"name": best["name"], **best["cfg"]}, best["cfg"]["upsample"], full_shape)
    log(f"selector: chose {best['name']} (consistency {best['score']:.3f})")
    report = {"probe_frames": len(probes), "probe_shape": list(shape), "perturbations": n_perturb, "median_diameter_px": d,
              "scales": scales, "candidates": results, "chosen": best["name"]}
    return chosen, report
