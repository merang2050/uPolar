"""Ground-truth-free quality scores for instance segmentations.

* consistency: agreement of a model's output with its output on noise-perturbed copies of the same image
  (consistency under perturbation, Talks et al., arXiv 2503.00450: Spearman 0.83 with true mAP over 8 cell
  models). Agreement is the foreground-restricted adapted Rand score.
* temporal: matched-IoU agreement of consecutive frames.
* guard: penalises outputs whose count / foreground / size are implausible relative to the other candidates
  (empty or all-foreground outputs are trivially "consistent").
"""
from __future__ import annotations

import numpy as np
from scipy.optimize import linear_sum_assignment
from skimage.metrics import adapted_rand_error
from skimage.restoration import estimate_sigma


def ars_fg(a: np.ndarray, b: np.ndarray) -> float:
    """Adapted Rand score (1 - adapted Rand error) on the union of both foregrounds."""
    fg = (a > 0) | (b > 0)
    if not fg.any():
        return 0.0
    err, _, _ = adapted_rand_error(a[fg].astype(np.int64), b[fg].astype(np.int64))
    return float(1.0 - err)


def perturb(img: np.ndarray, rng: np.random.Generator, strength: float = 1.0) -> np.ndarray:
    """Add noise scaled to the image's own noise level (wavelet MAD estimate), with a floor of 1% range."""
    sigma = max(float(estimate_sigma(img)), 0.01 * float(np.ptp(img) or 1.0))
    return (img + rng.normal(0, strength * sigma, img.shape)).astype(np.float32)


def consistency(segment, img: np.ndarray, n: int = 2, seed: int = 0, base=None) -> tuple[float, np.ndarray]:
    """Mean agreement between segment(img) and segment(perturbed img); returns (score, base labels)."""
    rng = np.random.default_rng(seed)
    base = segment(img) if base is None else base
    scores = [ars_fg(base, segment(perturb(img, rng))) for _ in range(n)]
    return float(np.mean(scores)), base


def matched_iou(a: np.ndarray, b: np.ndarray) -> list[tuple[int, int, float]]:
    """Optimal one-to-one matching of instances by IoU; returns (label_a, label_b, iou) with iou > 0."""
    la, lb = np.unique(a)[1:], np.unique(b)[1:]
    if not len(la) or not len(lb):
        return []
    ia, ib = {v: i for i, v in enumerate(la)}, {v: i for i, v in enumerate(lb)}
    both = (a > 0) & (b > 0)
    if not both.any():
        return []
    inter = np.zeros((len(la), len(lb)))
    pa, pb = a[both], b[both]
    np.add.at(inter, (np.vectorize(ia.get)(pa), np.vectorize(ib.get)(pb)), 1)
    area_a = np.bincount(np.vectorize(ia.get)(a[a > 0]), minlength=len(la))
    area_b = np.bincount(np.vectorize(ib.get)(b[b > 0]), minlength=len(lb))
    iou = inter / (area_a[:, None] + area_b[None, :] - inter)
    r, c = linear_sum_assignment(-iou)
    return [(int(la[i]), int(lb[j]), float(iou[i, j])) for i, j in zip(r, c) if iou[i, j] > 0]


def temporal(a: np.ndarray, b: np.ndarray) -> float:
    """2 * sum(matched IoU) / (n_a + n_b) between consecutive frames' label images."""
    na, nb = len(np.unique(a)) - 1, len(np.unique(b)) - 1
    if na + nb == 0:
        return 0.0
    return 2.0 * sum(m[2] for m in matched_iou(a, b)) / (na + nb)


def stats(lab: np.ndarray) -> np.ndarray:
    """[log count, logit foreground fraction, median log area] for the plausibility guard."""
    n = len(np.unique(lab)) - 1
    fg = np.clip((lab > 0).mean(), 1e-4, 1 - 1e-4)
    areas = np.bincount(lab.ravel())[1:]
    areas = areas[areas > 0]
    return np.array([np.log1p(n), np.log(fg / (1 - fg)), np.log(np.median(areas)) if len(areas) else 0.0])


def guard(stat_rows: np.ndarray, spread: np.ndarray | None = None) -> np.ndarray:
    """Soft plausibility weight per candidate from robust z-scores against the other candidates.

    stat_rows: (n_candidates, 3) stats for one frame. spread: natural per-statistic spread (e.g. across
    frames) used as a floor for the MAD, so a unanimous field of candidates is not over-penalised.
    """
    med = np.median(stat_rows, axis=0)
    mad = 1.4826 * np.median(np.abs(stat_rows - med), axis=0)
    floor = spread if spread is not None else np.full(stat_rows.shape[1], 0.25)
    z = (stat_rows - med) / np.maximum(mad, np.maximum(floor, 1e-3))
    g = np.exp(-0.5 * np.max(z ** 2, axis=1))
    g[np.exp(stat_rows[:, 0]) - 1 < 1] = 0.0            # empty output collapses
    return g
