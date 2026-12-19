"""Write uPolar-ready CSVs.

uPolar (R) requirements this exporter guarantees:
* `Time` is 1-based and every frame 1..T is present — uPolar spaces angles by the number of unique
  times, so a missing frame would compress the time axis.
* Frames with no cells get one sentinel row X = 0, Y = 0, Area = 0 (uPolar draws these on the
  reference line).
* `RLS` is a 0/1 per-row flag; any 1 in a frame draws one red star at that frame.
Extra columns are ignored by uPolar.
"""
from __future__ import annotations

import numpy as np
import pandas as pd

UPOLAR_COLUMNS = ["Time", "X", "Y", "Area", "RLS", "trap_num", "track_id", "parent_id", "generation",
                  "is_mother", "obj_num", "total_objs", "ref_dist", "time_min", "X_um", "Y_um", "Area_um2",
                  "mean_intensity", "qc_flag"]


def to_upolar(df: pd.DataFrame, T: int, roi, pixel_size_um=None, frame_interval_min=None) -> pd.DataFrame:
    df = df.copy()
    if df.empty:
        df = pd.DataFrame(columns=["frame", "X", "Y", "Area", "RLS", "track_id", "parent_id", "generation",
                                   "is_mother", "mean_intensity", "qc_flag"])
    missing = sorted(set(range(T)) - set(df["frame"].astype(int)))
    if missing:
        sent = pd.DataFrame({"frame": missing, "X": 0.0, "Y": 0.0, "Area": 0.0, "RLS": 0, "track_id": pd.NA,
                             "parent_id": pd.NA, "generation": pd.NA, "is_mother": False,
                             "mean_intensity": np.nan, "qc_flag": "empty_frame"})
        df = pd.concat([df, sent], ignore_index=True) if len(df) else sent
    df = df.sort_values(["frame", "Y", "X"]).reset_index(drop=True)
    df["Time"] = df["frame"].astype(int) + 1
    df["trap_num"] = roi.id
    real = df["Area"] > 0
    df["obj_num"] = df.groupby("frame").cumcount() + 1
    df["total_objs"] = df.groupby("frame")["Area"].transform(lambda a: int((a > 0).sum()))
    if roi.ref_point is not None:
        ry, rx = roi.ref_point
        df["ref_dist"] = np.where(real, np.hypot(df["X"] - rx, df["Y"] - ry), np.nan)
    else:
        df["ref_dist"] = np.nan
    df["time_min"] = (df["Time"] - 1) * frame_interval_min if frame_interval_min else np.nan
    if pixel_size_um:
        df["X_um"], df["Y_um"] = df["X"] * pixel_size_um, df["Y"] * pixel_size_um
        df["Area_um2"] = df["Area"] * pixel_size_um ** 2
    else:
        df["X_um"] = df["Y_um"] = df["Area_um2"] = np.nan
    for c in ("X", "Y", "Area", "ref_dist", "X_um", "Y_um", "Area_um2", "mean_intensity"):
        df[c] = pd.to_numeric(df[c], errors="coerce").round(3)
    for c in ("track_id", "parent_id", "generation"):
        df[c] = pd.array(df[c], dtype="Int64")
    df["RLS"] = df["RLS"].fillna(0).astype(int)
    df["is_mother"] = df["is_mother"].fillna(False).astype(bool)
    return df[UPOLAR_COLUMNS]


def to_legacy_utc(up: pd.DataFrame) -> pd.DataFrame:
    """Layout of the earlier UTC YOLO detector output (as in data/BC8_tp51.csv), for old scripts.

    gateDist / edgeDist / region are not written: their definitions are not published.
    """
    real = up[up["Area"] > 0]
    return pd.DataFrame({
        "trap_num": real["trap_num"], "time_num": real["Time"], "total_objs": real["total_objs"],
        "obj_num": real["obj_num"], "obj_X": real["X"], "obj_Y": real["Y"], "area": real["Area"],
        "track_id": real["track_id"], "parent_id": real["parent_id"],
    })
