"""Regions of interest: whole field, grid, manual boxes, or traps found by template matching."""
from __future__ import annotations

from dataclasses import dataclass
from typing import Optional

import numpy as np
from skimage.feature import match_template, peak_local_max


@dataclass
class ROI:
    id: int
    y0: int
    x0: int
    y1: int
    x1: int
    ref_point: Optional[tuple[float, float]] = None   # (y, x) inside the ROI
    score: Optional[float] = None
    tpl_offset: Optional[tuple[int, int]] = None      # (y, x) of the template's top-left corner inside the ROI

    @property
    def slices(self):
        return slice(self.y0, self.y1), slice(self.x0, self.x1)

    @property
    def shape(self):
        return self.y1 - self.y0, self.x1 - self.x0


def full_field(shape) -> list[ROI]:
    return [ROI(1, 0, 0, shape[0], shape[1])]


def grid(shape, rows: int, cols: int) -> list[ROI]:
    H, W = shape
    ys = np.linspace(0, H, rows + 1).astype(int)
    xs = np.linspace(0, W, cols + 1).astype(int)
    return [ROI(r * cols + c + 1, ys[r], xs[c], ys[r + 1], xs[c + 1])
            for r in range(rows) for c in range(cols)]


def find_traps(frame: np.ndarray, template: np.ndarray, threshold: float = 0.6,
               min_distance: Optional[int] = None, margin: int = 0) -> list[ROI]:
    """Locate every copy of `template` (one empty trap) in `frame` by normalised cross-correlation.

    ROIs are numbered row by row (top-to-bottom, then left-to-right), which keeps trap numbers stable
    between experiments imaged on the same chip layout.
    """
    th, tw = template.shape
    ncc = match_template(frame.astype(np.float32), template.astype(np.float32), pad_input=False)
    md = min_distance or max(1, min(th, tw) // 2)
    peaks = peak_local_max(ncc, min_distance=md, threshold_abs=threshold, exclude_border=False)
    H, W = frame.shape
    rois = []
    for y, x in peaks:
        y0, x0 = max(0, y - margin), max(0, x - margin)
        y1, x1 = min(H, y + th + margin), min(W, x + tw + margin)
        rois.append(ROI(0, int(y0), int(x0), int(y1), int(x1), score=float(ncc[y, x]),
                        tpl_offset=(int(y - y0), int(x - x0))))
    row_h = th / 2                                              # group into rows, then sort by x
    rois.sort(key=lambda r: (round(r.y0 / row_h), r.x0))
    for i, r in enumerate(rois, 1):
        r.id = i
    return rois


def load_template(path) -> np.ndarray:
    import imageio.v3 as iio
    tpl = np.asarray(iio.imread(path), np.float32)
    return tpl.mean(-1) if tpl.ndim == 3 else tpl


def structure_mask(tpl_labels: np.ndarray, r: ROI, dilate: int = 2) -> np.ndarray:
    """Mask, in ROI coordinates, of what the segmenter finds in the empty template (trap pillars)."""
    from scipy import ndimage as ndi
    m = np.zeros(r.shape, bool)
    oy, ox = r.tpl_offset or (0, 0)
    th, tw = tpl_labels.shape
    ys, xs = slice(max(0, oy), min(r.shape[0], oy + th)), slice(max(0, ox), min(r.shape[1], ox + tw))
    m[ys, xs] = tpl_labels[ys.start - oy:ys.stop - oy, xs.start - ox:xs.stop - ox] > 0
    return ndi.binary_dilation(m, iterations=dilate) if dilate and m.any() else m


def drop_structure(masks: np.ndarray, structure: np.ndarray, max_overlap: float = 0.5) -> np.ndarray:
    """Remove labels whose pixels lie mostly (> max_overlap) on the static trap structure."""
    if not structure.any():
        return masks
    out = masks.copy()
    for t in range(out.shape[0]):
        lab = out[t]
        n = int(lab.max())
        if n == 0:
            continue
        tot = np.bincount(lab.ravel(), minlength=n + 1)
        on = np.bincount(lab[structure].ravel(), minlength=n + 1)
        bad = np.flatnonzero((tot > 0) & (on > max_overlap * tot))
        bad = bad[bad > 0]
        if bad.size:
            lab[np.isin(lab, bad)] = 0
    return out


def keep_in_trap(masks: np.ndarray, tpl_labels: np.ndarray, r: ROI, margin: float) -> np.ndarray:
    """Keep only labels whose centroid lies within `margin` px of the trap structure's bounding box.

    Removes pieces of neighbouring traps and debris at the edges of each trap crop.
    """
    from scipy import ndimage as ndi
    ys, xs = np.nonzero(tpl_labels)
    if ys.size == 0:
        return masks
    oy, ox = r.tpl_offset or (0, 0)
    y0, y1 = oy + ys.min() - margin, oy + ys.max() + margin
    x0, x1 = ox + xs.min() - margin, ox + xs.max() + margin
    out = masks.copy()
    for t in range(out.shape[0]):
        lab = out[t]
        ids = np.unique(lab)
        ids = ids[ids > 0]
        if ids.size == 0:
            continue
        c = np.asarray(ndi.center_of_mass(np.ones_like(lab), lab, ids)).reshape(-1, 2)
        bad = ids[(c[:, 0] < y0) | (c[:, 0] > y1) | (c[:, 1] < x0) | (c[:, 1] > x1)]
        if bad.size:
            lab[np.isin(lab, bad)] = 0
    return out


def make_rois(frame: np.ndarray, cfg) -> list[ROI]:
    if cfg.mode == "full":
        rois = full_field(frame.shape)
    elif cfg.mode == "grid":
        if not cfg.grid_shape:
            raise ValueError("roi.grid_shape is required for mode=grid")
        rois = grid(frame.shape, *cfg.grid_shape)
    elif cfg.mode == "manual":
        rois = [ROI(i, *b) for i, b in enumerate(cfg.rois, 1)]
    elif cfg.mode == "template":
        if not cfg.template_path:
            raise ValueError("roi.template_path is required for mode=template")
        tpl = load_template(cfg.template_path)
        rois = find_traps(frame, tpl, cfg.match_threshold, cfg.min_distance, cfg.margin)
    else:
        raise ValueError(cfg.mode)
    for r in rois:
        r.ref_point = tuple(cfg.ref_point) if cfg.ref_point else None
    return rois
