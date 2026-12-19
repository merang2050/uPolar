"""Accuracy of each segmentation backend on Cell Tracking Challenge training data, plus the
ground-truth-free selector score, to check (1) which model is truly best per dataset and (2) whether the
perturbation-consistency selector would have picked it.

Usage: python accuracy_ctc.py CTC_ROOT OUT.jsonl [--max-frames N] [--candidates a,b,...]

Metrics per frame:
  SEG  - official CTC SEG: mean Jaccard of each gold-truth (01_GT/SEG) object with the predicted object
         covering > 50 % of it (0 if none). Robust to partially annotated frames.
  F1   - detection F1 at IoU >= 0.5 against the complete silver truth (01_ST/SEG).
  cons - consistency under 2 noise perturbations (foreground adapted Rand), no ground truth used.
  stats- count / foreground / median-area statistics for the plausibility guard.
"""
import argparse, glob, json, re, sys, time, types
from pathlib import Path

import numpy as np
import tifffile

from upolar_prep.adaptive import scoring
from upolar_prep.segment import make_segmenter, normalize

PIXEL_UM = {"Fluo-N2DH-GOWT1": 0.240, "Fluo-N2DL-HeLa": 0.645, "PhC-C2DH-U373": 0.65, "DIC-C2DH-HeLa": 0.19}

CANDIDATES = {
    "musam2_ais": dict(backend="musam2", musam2_mode="ais"),
    "musam2_apg": dict(backend="musam2", musam2_mode="apg", tile_shape=(384, 384), halo=(64, 64)),
    "cpsam_v2": dict(backend="cellpose", model="cpsam_v2"),
    "instanseg_cells": dict(backend="instanseg", instanseg_target="cells"),
    "instanseg_nuclei": dict(backend="instanseg", instanseg_target="nuclei"),
    "stardist_fluo": dict(backend="stardist", model="2D_versatile_fluo"),
}


def seg_cfg(**kw):
    base = dict(backend="musam2", model=None, musam2_mode="ais", device="auto", upsample=1.0, tile_shape=None,
                halo=None, batch_size=4, min_area=0, max_area=None, instanseg_target="cells", stardist_python=None)
    base.update(kw)
    return types.SimpleNamespace(**base)


def ctc_seg(gt, pred):
    js = []
    for g in np.unique(gt)[1:]:
        gm = gt == g
        lab, cnt = np.unique(pred[gm], return_counts=True)
        j = 0.0
        for l, c in zip(lab, cnt):
            if l and c > 0.5 * gm.sum():
                pm = pred == l
                j = (gm & pm).sum() / (gm | pm).sum()
        js.append(j)
    return float(np.mean(js)) if js else np.nan, len(js)


def f1_at(gt, pred, thr=0.5):
    m = [x for x in scoring.matched_iou(gt, pred) if x[2] >= thr]
    ng, npred = len(np.unique(gt)) - 1, len(np.unique(pred)) - 1
    tp = len(m)
    return 2 * tp / (ng + npred) if ng + npred else np.nan


def frames(root, ds, max_frames):
    out = []
    for seq in ("01", "02"):
        gts = sorted(glob.glob(f"{root}/{ds}/{seq}_GT/SEG/man_seg*.tif"))
        if max_frames:
            idx = np.linspace(0, len(gts) - 1, min(max_frames, len(gts))).round().astype(int)
            gts = [gts[i] for i in sorted(set(idx))]
        for g in gts:
            t = re.search(r"man_seg(\d+)", g).group(1)
            raw = f"{root}/{ds}/{seq}/t{t}.tif"
            st = f"{root}/{ds}/{seq}_ST/SEG/man_seg{t}.tif"
            if Path(raw).exists():
                out.append((seq, t, raw, g, st if Path(st).exists() else None))
    return out


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("root"); ap.add_argument("out")
    ap.add_argument("--max-frames", type=int, default=6, help="GT frames per sequence")
    ap.add_argument("--candidates", default=",".join(CANDIDATES))
    ap.add_argument("--datasets", default=",".join(PIXEL_UM))
    a = ap.parse_args()
    rng_seed = 0
    with open(a.out, "a") as fh:
        for ds in a.datasets.split(","):
            fr = frames(a.root, ds, a.max_frames)
            imgs = [normalize(tifffile.imread(r).astype(np.float32)) for _, _, r, _, _ in fr]
            gts = [tifffile.imread(g) for _, _, _, g, _ in fr]
            sts = [tifffile.imread(s) if s else None for *_, s in fr]
            # inputs: each frame + 2 perturbed copies (same seeds for every model)
            rng = np.random.default_rng(rng_seed)
            batch = []
            for im in imgs:
                batch += [im, scoring.perturb(im, rng), scoring.perturb(im, rng)]
            for name in a.candidates.split(","):
                t0 = time.time()
                try:
                    seg = make_segmenter(seg_cfg(**CANDIDATES[name]), PIXEL_UM[ds])
                    labs = [np.asarray(l).astype(np.int32) for l in seg.segment_frames(batch)]
                    seg.close()
                except Exception as e:
                    print(json.dumps({"dataset": ds, "model": name, "error": f"{type(e).__name__}: {e}"[:300]}),
                          file=fh, flush=True)
                    continue
                dt = (time.time() - t0) / len(batch)
                for i, (seq, t, *_r) in enumerate(fr):
                    L0, L1, L2 = labs[3 * i: 3 * i + 3]
                    seg_score, n_gt = ctc_seg(gts[i], L0)
                    rec = {"dataset": ds, "seq": seq, "t": t, "model": name, "SEG": seg_score, "n_gt": n_gt,
                           "F1_ST": f1_at(sts[i], L0) if sts[i] is not None else None,
                           "cons": float(np.mean([scoring.ars_fg(L0, L1), scoring.ars_fg(L0, L2)])),
                           "stats": scoring.stats(L0).round(4).tolist(), "n_pred": int(len(np.unique(L0)) - 1),
                           "sec_per_img": round(dt, 3)}
                    print(json.dumps(rec), file=fh, flush=True)
                print(f"{ds} {name}: {len(fr)} frames, {dt:.2f} s/img", file=sys.stderr, flush=True)


if __name__ == "__main__":
    main()
