"""Phase 0: peak VRAM and speed of candidate segmenters on this machine.

Usage: python vram_bench.py <backend> <device>   (prints one JSON line per image)
backend: cpsam_v2 | cpsam | cpdino | musam2_ais | musam2_apg | musam2_track
device: cuda | cpu
"""
import json, sys, time, warnings
import numpy as np
import torch
from skimage import data, transform

warnings.filterwarnings("ignore")
backend, device = sys.argv[1], sys.argv[2]
rng = np.random.default_rng(0)


def test_images():
    nuc = data.human_mitosis().astype(np.float32)               # 512x512 fluorescence nuclei
    big = np.tile(nuc, (2, 2))                                   # 1024x1024
    # 16 synthetic 60x60 brightfield-like trap crops with ~8 px cells, upsampled x4 -> 960x960 mosaic
    tiles = []
    yy, xx = np.mgrid[:60, :60]
    for _ in range(16):
        t = np.full((60, 60), 0.6, np.float32) + rng.normal(0, 0.03, (60, 60))
        for _ in range(rng.integers(1, 4)):
            cy, cx, r = rng.uniform(20, 45), rng.uniform(15, 45), rng.uniform(3.5, 5)
            d = np.hypot(yy - cy, xx - cx)
            t[d < r] = 0.45
            t[(d >= r) & (d < r + 1)] = 0.2                      # dark rim
        tiles.append(transform.rescale(t, 4, order=1))
    mosaic = np.block([[tiles[i * 4 + j] for j in range(4)] for i in range(4)]).astype(np.float32)
    return {"nuclei_512": nuc, "nuclei_1024": big, "trap_mosaic_960": mosaic}


def timeseries(n=10):
    nuc = data.human_mitosis().astype(np.float32)
    return np.stack([np.roll(nuc, (i * 2, i), axis=(0, 1)) for i in range(n)])


def peak():
    if device != "cuda":
        return None, None
    return (round(torch.cuda.max_memory_allocated() / 2**20),
            round(torch.cuda.max_memory_reserved() / 2**20))


def run(name, fn, img):
    if device == "cuda":
        torch.cuda.synchronize(); torch.cuda.reset_peak_memory_stats()
    fn(img)                                                      # warm-up (also loads weights)
    if device == "cuda":
        torch.cuda.synchronize(); torch.cuda.reset_peak_memory_stats()
    t0 = time.perf_counter()
    labels = fn(img)
    if device == "cuda":
        torch.cuda.synchronize()
    dt = time.perf_counter() - t0
    alloc, reserved = peak()
    n = int(len(np.unique(labels)) - 1) if labels is not None else None
    print(json.dumps({"backend": backend, "device": device, "image": name, "shape": list(img.shape),
                      "sec": round(dt, 2), "peak_alloc_MiB": alloc, "peak_reserved_MiB": reserved,
                      "n_objects": n}), flush=True)


try:
    if backend.startswith("cp"):
        from cellpose import models
        m = models.CellposeModel(gpu=device == "cuda", pretrained_model=backend)
        fn = lambda im: m.eval(im, batch_size=1)[0]
        for k, im in [kv for kv in test_images().items() if device == "cuda" or kv[0] != "nuclei_1024"]:
            run(k, fn, im)
    elif backend == "musam2_apg_tiled":
        from micro_sam.v2.automatic_segmentation import get_predictor_and_segmenter, automatic_instance_segmentation
        pred, seg = get_predictor_and_segmenter("hvit_t_cells", device=device, segmentation_mode="apg", is_tiled=True)
        fn = lambda im: automatic_instance_segmentation(pred, seg, im, ndim=2, verbose=False, device=device,
                                                        tile_shape=(384, 384), halo=(64, 64))
        for k, im in [kv for kv in test_images().items() if device == "cuda" or kv[0] != "nuclei_1024"]:
            run(k, fn, im)
    elif backend in ("musam2_ais", "musam2_apg"):
        from micro_sam.v2.automatic_segmentation import get_predictor_and_segmenter, automatic_instance_segmentation
        mode = backend.split("_")[1]
        pred, seg = get_predictor_and_segmenter("hvit_t_cells", device=device, segmentation_mode=mode)
        fn = lambda im: automatic_instance_segmentation(pred, seg, im, ndim=2, verbose=False, device=device)
        for k, im in [kv for kv in test_images().items() if device == "cuda" or kv[0] != "nuclei_1024"]:
            run(k, fn, im)
    elif backend == "musam2_track":
        from micro_sam.v2.automatic_segmentation import get_predictor_and_segmenter, automatic_tracking
        pred, seg = get_predictor_and_segmenter("hvit_t_cells", device=device, segmentation_mode="ais")
        def fn(ts):
            out = automatic_tracking(pred, seg, ts, verbose=False, device=device)
            return out[0] if isinstance(out, tuple) else out
        run("timeseries_10x512", fn, timeseries())
    else:
        raise SystemExit(f"unknown backend {backend}")
except torch.cuda.OutOfMemoryError as e:
    print(json.dumps({"backend": backend, "device": device, "error": "CUDA OOM", "detail": str(e)[:200]}))
except Exception as e:
    print(json.dumps({"backend": backend, "device": device, "error": type(e).__name__, "detail": str(e)[:300]}))
