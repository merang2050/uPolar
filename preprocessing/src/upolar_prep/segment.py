"""Pluggable deep-learning instance segmentation backends.

* musam2    - μSAM2 (micro_sam v2, SAM 2.1 Hiera), AIS (fast) or APG (accurate). Default.
* cellpose  - Cellpose 4 / Cellpose-SAM (`cpsam_v2`).
* instanseg - InstanSeg (Goldsborough et al. 2024), `fluorescence_nuclei_and_cells` or `brightfield_nuclei`.
* stardist  - StarDist 2D (Schmidt 2018 / Weigert 2020); runs in its own TensorFlow environment via a
              subprocess (see `stardist_worker.py`), so it never shares a process with PyTorch models.

All backends take a (T, Y, X) stack and return a (T, Y, X) int32 label stack (0 = background) at the
input resolution. Every frame is percentile-normalised to [0, 1] first, so all models see the same input.
Deep-learning packages are imported lazily.

3D: a (T, Z, Y, X) stack gives (T, Z, Y, X) labels. Each z plane is segmented in 2D and the planes are joined
into 3D objects by overlap (IoU >= `stitch_threshold`), the approach of Cellpose's `stitch_threshold`
(Stringer et al. 2021); it works with every backend and needs only 2D memory. Cellpose can instead run its
native 3D mode (`cellpose_3d: true`), which averages flows from XY, XZ and YZ views and is more accurate for
isotropic data but needs far more GPU memory.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
from pathlib import Path

import numpy as np
from scipy import ndimage
from skimage import segmentation, transform


def _device(pref: str) -> str:
    if pref != "auto":
        return pref
    try:
        import torch
        return "cuda" if torch.cuda.is_available() else "cpu"
    except ImportError:
        return "cpu"


def normalize(img: np.ndarray, lo: float = 1.0, hi: float = 99.8) -> np.ndarray:
    """Percentile normalisation to [0, 1] (the convention of StarDist/Cellpose/CSBDeep)."""
    a, b = np.percentile(img, (lo, hi))
    return np.clip((img.astype(np.float32) - a) / max(b - a, 1e-6), 0, 1)


def _filter_sizes(lab: np.ndarray, min_area: int, max_area) -> np.ndarray:
    if not min_area and not max_area:
        return lab
    areas = np.bincount(lab.ravel())
    bad = areas < min_area
    if max_area:
        bad |= areas > max_area
    bad[0] = False
    lab = lab.copy()
    lab[bad[lab]] = 0
    return segmentation.relabel_sequential(lab)[0]   # keep instance boundaries (touching cells stay separate)


def _overlap_iou(a: np.ndarray, b: np.ndarray):
    """IoU matrix between labels of a and b (sparse labels allowed). Returns (labels_a, labels_b, iou)."""
    la, ia = np.unique(a, return_inverse=True)
    lb, ib = np.unique(b, return_inverse=True)
    ia, ib = ia.ravel(), ib.ravel()
    inter = np.zeros((len(la), len(lb)), np.int64)
    np.add.at(inter, (ia, ib), 1)
    area_a, area_b = inter.sum(1), inter.sum(0)
    iou = inter / np.maximum(area_a[:, None] + area_b[None, :] - inter, 1)
    return la, lb, iou


def stitch_planes(planes: list[np.ndarray], threshold: float = 0.25) -> np.ndarray:
    """Join per-plane 2D labels into 3D objects: a label continues the object above when their IoU is the
    best match and >= threshold; otherwise it starts a new object."""
    out = np.zeros((len(planes),) + planes[0].shape, np.int32)
    next_id = 1
    for z, lab in enumerate(planes):
        lab = np.asarray(lab, np.int32)
        ids = np.unique(lab)[1:]
        if not len(ids):
            continue
        mapping = {}
        if z > 0 and out[z - 1].any():
            la, lb, iou = _overlap_iou(out[z - 1], lab)
            iou[0, :], iou[:, 0] = 0, 0                        # ignore background
            for j, cur in enumerate(lb):
                if cur == 0:
                    continue
                i = int(np.argmax(iou[:, j]))
                if iou[i, j] >= threshold and iou[i, j] == iou[i].max():   # mutual best match
                    mapping[int(cur)] = int(la[i])
        lut = np.zeros(int(lab.max()) + 1, np.int32)
        for cur in ids:
            if int(cur) in mapping:
                lut[cur] = mapping[int(cur)]
            else:
                lut[cur] = next_id
                next_id += 1
        out[z] = lut[lab]
    return out


def rescue_missing(out: np.ndarray, cands, distance: float, area_ratio: float) -> int:
    """Paint rejected masks back into `out` (T, Y, X) in place where a nucleus is missing.

    A candidate at frame t is kept when an accepted object in t-1 or t+1 lies within `distance` px of it with
    an area ratio inside 1/area_ratio..area_ratio, and that object has no accepted counterpart in frame t
    (nothing within `distance`): the nucleus is there before or after but absent here. Only background
    pixels are painted. Returns the number of masks put back."""
    from skimage.measure import regionprops_table
    T = len(out)
    props = {}
    def objs(t):
        if t not in props:
            p = regionprops_table(out[t], properties=("centroid", "area"))
            props[t] = np.c_[p["centroid-1"], p["centroid-0"], p["area"]] if len(p["area"]) else np.zeros((0, 3))
        return props[t]
    n = 0
    for t, sl, m in cands:
        yy, xx = np.nonzero(m)
        cx, cy, a = xx.mean() + sl[1].start, yy.mean() + sl[0].start, float(m.sum())
        here = objs(t)
        ok = False
        for u in (t - 1, t + 1):
            if not 0 <= u < T:
                continue
            nb = objs(u)
            if not len(nb):
                continue
            dist = np.hypot(nb[:, 0] - cx, nb[:, 1] - cy)
            j = int(dist.argmin())
            if dist[j] > distance or not (1 / area_ratio <= a / nb[j, 2] <= area_ratio):
                continue
            if len(here) and np.hypot(here[:, 0] - nb[j, 0], here[:, 1] - nb[j, 1]).min() <= distance:
                continue                                       # that nucleus is already found in this frame
            ok = True
            break
        if ok:
            region = out[t][sl]
            paint = m & (region == 0)
            if paint.sum() >= 0.8 * m.sum():
                region[paint] = int(out[t].max()) + 1
                props.pop(t, None)
                n += 1
    return n


class Segmenter:
    name = "base"

    def __init__(self, cfg, pixel_size_um=None):
        self.cfg = cfg
        self.pixel_size_um = pixel_size_um

    def segment_frame(self, img: np.ndarray) -> np.ndarray:
        raise NotImplementedError

    def segment_frames(self, imgs: list[np.ndarray]) -> list[np.ndarray]:
        return [self.segment_frame(im) for im in imgs]

    def segment_frames_with_rejected(self, imgs: list[np.ndarray]):
        """(accepted labels, labels the back-end's own quality check rejected) per frame. Default: none rejected."""
        labs = self.segment_frames(imgs)
        return labs, [np.zeros_like(np.asarray(l)) for l in labs]

    def segment_volume(self, vol: np.ndarray) -> np.ndarray:
        """(Z, Y, X) normalised volume -> (Z, Y, X) labels. Default: 2D per plane + overlap stitching."""
        labs = self.segment_frames(list(vol))
        return stitch_planes([np.asarray(l).astype(np.int32) for l in labs],
                             getattr(self.cfg, "stitch_threshold", 0.25))

    def _segment_stack_3d(self, stack: np.ndarray) -> np.ndarray:
        up = self.cfg.upsample
        out = np.zeros(stack.shape, np.int32)
        for t, vol in enumerate(stack):
            v = normalize(vol)                                 # one normalisation per volume, not per plane
            if up != 1:
                v = np.stack([transform.rescale(p, up, order=1, preserve_range=True).astype(np.float32) for p in v])
            lab = np.asarray(self.segment_volume(v)).astype(np.int32)
            if up != 1:
                lab = transform.resize(lab, vol.shape, order=0, preserve_range=True, anti_aliasing=False).astype(np.int32)
            out[t] = _filter_sizes(lab, self.cfg.min_area, self.cfg.max_area)
        return out

    def segment_stack(self, stack: np.ndarray) -> np.ndarray:
        if stack.ndim == 4:
            return self._segment_stack_3d(stack)
        up = self.cfg.upsample
        shape = stack.shape[1:]
        out = np.zeros(stack.shape, np.int32)
        rescue = bool(getattr(self.cfg, "flow_rescue", False)) and len(stack) > 1
        cands = []                                             # rejected masks kept compactly: (t, slices, mask)
        chunk = 32                                             # bounded memory: long movies are not copied whole
        for s0 in range(0, len(stack), chunk):
            imgs = [normalize(f) for f in stack[s0:s0 + chunk]]
            if up != 1:
                imgs = [transform.rescale(f, up, order=1, preserve_range=True).astype(np.float32) for f in imgs]
            if rescue:
                labs, rejected = self.segment_frames_with_rejected(imgs)
            else:
                labs, rejected = self.segment_frames(imgs), None
            for k, lab in enumerate(labs):
                lab = np.asarray(lab).astype(np.int32)
                if up != 1:
                    lab = transform.resize(lab, shape, order=0, preserve_range=True, anti_aliasing=False).astype(np.int32)
                out[s0 + k] = _filter_sizes(lab, self.cfg.min_area, self.cfg.max_area)
                if rejected is not None:
                    rj = np.asarray(rejected[k]).astype(np.int32)
                    if up != 1:
                        rj = transform.resize(rj, shape, order=0, preserve_range=True, anti_aliasing=False).astype(np.int32)
                    rj = _filter_sizes(rj, self.cfg.min_area, self.cfg.max_area)
                    for i, sl in enumerate(ndimage.find_objects(rj), 1):
                        if sl is not None:
                            cands.append((s0 + k, sl, ndimage.binary_fill_holes(rj[sl] == i)))
        if rescue and cands:
            self.n_rescued = rescue_missing(out, cands, self.cfg.flow_rescue_distance, self.cfg.flow_rescue_area_ratio)
        return out

    def close(self):
        """Free GPU memory (only one model should be resident on a 4 GB card)."""
        for k in list(vars(self)):
            if k not in ("cfg", "pixel_size_um"):
                setattr(self, k, None)
        try:
            import gc, torch
            gc.collect()
            torch.cuda.empty_cache()
        except ImportError:
            pass


class MicroSAM2Segmenter(Segmenter):
    """μSAM2 (micro_sam v2, SAM 2.1 Hiera backbone) automatic instance segmentation."""
    name = "musam2"

    def __init__(self, cfg, pixel_size_um=None):
        super().__init__(cfg, pixel_size_um)
        from micro_sam.v2.automatic_segmentation import get_predictor_and_segmenter
        self.device = _device(cfg.device)
        self.model = cfg.model or "hvit_t_cells"
        self.predictor, self.segmenter = get_predictor_and_segmenter(
            self.model, device=self.device, segmentation_mode=cfg.musam2_mode,
            is_tiled=cfg.tile_shape is not None)

    def segment_frame(self, img):
        from micro_sam.v2.automatic_segmentation import automatic_instance_segmentation
        kw = {}
        if self.cfg.tile_shape:
            kw = dict(tile_shape=tuple(self.cfg.tile_shape), halo=tuple(self.cfg.halo or (64, 64)))
        return automatic_instance_segmentation(self.predictor, self.segmenter, img, ndim=2,
                                               verbose=False, device=self.device, **kw)


class CellposeSegmenter(Segmenter):
    """Cellpose 4 (Cellpose-SAM `cpsam_v2` by default)."""
    name = "cellpose"

    def __init__(self, cfg, pixel_size_um=None):
        super().__init__(cfg, pixel_size_um)
        from cellpose import models
        self.model = models.CellposeModel(gpu=_device(cfg.device) == "cuda",
                                          pretrained_model=cfg.model or "cpsam_v2")

    def segment_frames(self, imgs):
        masks, *_ = self.model.eval(list(imgs), batch_size=self.cfg.batch_size, normalize=False,
                                    flow_threshold=self.cfg.flow_threshold)
        return masks

    def segment_frames_with_rejected(self, imgs):
        """One network pass with cellpose's flow check off, then the check applied here. The 'rejected' output is
        not the dropped masks themselves (a nucleus with broken flows comes out as many small fragments) but the
        connected regions of positive cell probability that no accepted mask covers."""
        import fastremap
        from cellpose import dynamics
        masks, flows, _ = self.model.eval(list(imgs), batch_size=self.cfg.batch_size, normalize=False,
                                          flow_threshold=0)
        good, bad = [], []
        for m, f in zip(masks, flows):
            m = np.asarray(m).astype(np.int32)
            if m.max() == 0:
                good.append(m); bad.append(np.zeros_like(m)); continue
            err, _ = dynamics.flow_error(m, np.asarray(f[1]), device=self.model.device)
            badi = 1 + np.nonzero(err > self.cfg.flow_threshold)[0]
            g = np.where(np.isin(m, badi), 0, m)
            b, _ = ndimage.label((np.asarray(f[2]) > 0) & (g == 0))
            good.append(fastremap.renumber(g)[0].astype(np.int32)); bad.append(b.astype(np.int32))
        return good, bad

    def segment_frame(self, img):
        return self.segment_frames([img])[0]

    def segment_volume(self, vol):
        if not getattr(self.cfg, "cellpose_3d", False):
            return super().segment_volume(vol)
        masks, *_ = self.model.eval(vol, do_3D=True, z_axis=0, normalize=False, batch_size=self.cfg.batch_size,
                                    anisotropy=getattr(self.cfg, "anisotropy", None))
        return masks


class InstanSegSegmenter(Segmenter):
    """InstanSeg. `instanseg_target` picks the nuclei or the cell output of the two-output model."""
    name = "instanseg"

    def __init__(self, cfg, pixel_size_um=None):
        super().__init__(cfg, pixel_size_um)
        from instanseg import InstanSeg
        self.model = InstanSeg(cfg.model or "fluorescence_nuclei_and_cells", device=_device(cfg.device),
                               verbosity=0)

    def segment_frame(self, img):
        # pixel size is divided by the upsampling factor because the image was rescaled before this call
        px = self.pixel_size_um / self.cfg.upsample if self.pixel_size_um else None
        out = self.model.eval_small_image(np.ascontiguousarray(img, np.float32), pixel_size=px,
                                          return_image_tensor=False)
        lab = out[0] if isinstance(out, (tuple, list)) else out
        lab = np.asarray(lab.squeeze(0).cpu().numpy() if hasattr(lab, "cpu") else lab)
        if lab.ndim == 3:                                   # (outputs, Y, X): nuclei, cells
            idx = 1 if (self.cfg.instanseg_target == "cells" and lab.shape[0] > 1) else 0
            lab = lab[idx]
        return lab.astype(np.int32)


class StarDistSegmenter(Segmenter):
    """StarDist 2D in a separate TensorFlow environment (`cfg.stardist_python`)."""
    name = "stardist"

    def segment_frames(self, imgs):
        py = self.cfg.stardist_python or os.environ.get("UPOLAR_STARDIST_PYTHON") or \
            str(Path.home() / "anaconda3/envs/stardist/bin/python")
        worker = Path(__file__).with_name("stardist_worker.py")
        with tempfile.TemporaryDirectory() as td:
            src, dst = Path(td) / "in.npy", Path(td) / "out.npy"
            np.save(src, np.stack(imgs).astype(np.float32))
            cmd = [py, "-I", str(worker), str(src), str(dst), self.cfg.model or "2D_versatile_fluo"]
            r = subprocess.run(cmd, capture_output=True, text=True)
            if r.returncode != 0:
                raise RuntimeError(f"StarDist worker failed: {r.stderr[-800:]}")
            return list(np.load(dst))

    def segment_frame(self, img):
        return self.segment_frames([img])[0]


BACKENDS = {"musam2": MicroSAM2Segmenter, "cellpose": CellposeSegmenter,
            "instanseg": InstanSegSegmenter, "stardist": StarDistSegmenter}


def make_segmenter(cfg, pixel_size_um=None) -> Segmenter:
    return BACKENDS[cfg.backend](cfg, pixel_size_um)
