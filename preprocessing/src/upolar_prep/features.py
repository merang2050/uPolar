"""Per-object features from label stacks."""
from __future__ import annotations

import numpy as np
import pandas as pd
from skimage.measure import regionprops_table

COLUMNS = ["frame", "label", "X", "Y", "Z", "Area", "mean_intensity"]


def extract(masks: np.ndarray, imgs: np.ndarray | None = None) -> pd.DataFrame:
    """One row per object per frame. `frame` is 0-based; X = column, Y = row (ROI pixel coordinates).
    For (T, Z, Y, X) labels, Z is the plane index of the centroid and Area is the voxel count."""
    three_d = masks.ndim == 4
    rows = []
    for t in range(masks.shape[0]):
        if masks[t].max() == 0:
            continue
        props = ["label", "centroid", "area"] + (["intensity_mean"] if imgs is not None else [])
        d = regionprops_table(masks[t], intensity_image=None if imgs is None else imgs[t], properties=props)
        if three_d:
            xyz = {"X": d["centroid-2"], "Y": d["centroid-1"], "Z": d["centroid-0"]}
        else:
            xyz = {"X": d["centroid-1"], "Y": d["centroid-0"], "Z": np.full(len(d["label"]), np.nan)}
        df = pd.DataFrame({
            "frame": t, "label": d["label"], **xyz, "Area": d["area"],
            "mean_intensity": d.get("intensity_mean", np.full(len(d["label"]), np.nan)),
        })
        rows.append(df)
    if not rows:
        return pd.DataFrame(columns=COLUMNS)
    return pd.concat(rows, ignore_index=True)
