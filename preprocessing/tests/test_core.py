"""Fast CPU tests for the parts of upolar_prep that need no segmentation model.

Run:  pytest -q preprocessing/tests
"""
from __future__ import annotations

import numpy as np
import pandas as pd
import pytest
from scipy import ndimage as ndi

from upolar_prep import divisions, export, register
from upolar_prep.adaptive import scoring
from upolar_prep.config import DivisionConfig, LinkConfig, PipelineConfig, load_config
from upolar_prep.io import read_movie
from upolar_prep.link import HungarianLinker
from upolar_prep.roi import ROI


# ---------------------------------------------------------------- export (uPolar contract)
def _feats(rows):
    return pd.DataFrame(rows, columns=["frame", "X", "Y", "Area", "RLS", "track_id", "parent_id", "generation",
                                       "is_mother", "mean_intensity", "qc_flag"])


def test_export_time_is_one_based_and_complete_with_sentinels():
    df = _feats([[0, 5, 5, 30, 0, 1, 0, 0, True, 1.0, ""],
                 [2, 6, 5, 32, 1, 1, 0, 0, True, 1.0, ""]])          # frame 1 empty
    up = export.to_upolar(df, T=4, roi=ROI(1, 0, 0, 10, 10, ref_point=(5, 5)), pixel_size_um=0.5,
                          frame_interval_min=10)
    assert list(up.columns) == export.UPOLAR_COLUMNS
    assert sorted(up["Time"].unique()) == [1, 2, 3, 4]
    empty = up[up["Time"].isin([2, 4])]
    assert (empty[["X", "Y", "Area"]] == 0).all().all()
    assert up["RLS"].dtype.kind == "i" and up["RLS"].sum() == 1
    assert up.loc[up["Time"] == 3, "time_min"].iloc[0] == 20
    assert up.loc[up["Time"] == 1, "Area_um2"].iloc[0] == pytest.approx(7.5)


def test_export_all_empty_movie():
    up = export.to_upolar(_feats([]), T=3, roi=ROI(1, 0, 0, 10, 10))
    assert len(up) == 3 and (up["Area"] == 0).all()


# ---------------------------------------------------------------- drift correction
def test_drift_recovers_known_shifts():
    rng = np.random.default_rng(0)
    base = ndi.gaussian_filter(rng.random((128, 128)), 2).astype(np.float32)
    true = np.array([[0, 0], [1.5, -2.25], [3.0, 1.0], [-2.5, 4.0]])
    stack = np.stack([ndi.shift(base, s, order=3, mode="reflect") for s in true])
    est = register.estimate_drift(stack, reference="first", upsample=20, max_shift_px=20)
    assert np.abs(est + true).max() < 0.3                     # returned shift moves each frame back onto frame 0
    fixed = register.apply_drift(stack, est)
    c = slice(10, -10)
    assert np.abs(fixed[3][c, c] - base[c, c]).mean() < 0.1 * np.abs(stack[3][c, c] - base[c, c]).mean()


# ---------------------------------------------------------------- linking
def _two_cells_one_split(T=8, split_at=4):
    rows = []
    for t in range(T):
        rows.append(dict(frame=t, label=1, X=20 + t, Y=20.0, Area=100))             # steady cell
        if t < split_at:
            rows.append(dict(frame=t, label=2, X=60.0, Y=60 + t, Area=120))
        else:                                                                       # splits into two
            rows.append(dict(frame=t, label=2, X=55.0, Y=60 + t, Area=60))
            rows.append(dict(frame=t, label=3, X=65.0, Y=60 + t, Area=60))
    return pd.DataFrame(rows)


def test_hungarian_split_division():
    cfg = LinkConfig(max_distance=10, max_gap=1, division_style="split", parent_max_distance=15)
    out = HungarianLinker(cfg)(None, None, _two_cells_one_split())
    steady = out[out["label"] == 1]["track_id"].unique()
    assert len(steady) == 1                                    # one unbroken track
    kids = out[(out["frame"] >= 4) & (out["label"] != 1)]
    assert kids["track_id"].nunique() == 2                     # two daughters
    parent = out[(out["frame"] == 3) & (out["label"] == 2)]["track_id"].iloc[0]
    assert set(kids["parent_id"]) == {parent}                  # both point to the parent
    assert out[out["track_id"] == parent]["frame"].max() == 3  # parent ends before the split


def test_lineage_division_flag_lands_on_split_frame():
    link = HungarianLinker(LinkConfig(max_distance=10, division_style="split", parent_max_distance=15))
    df = link(None, None, _two_cells_one_split())
    df, ev = divisions.annotate(df, 8, DivisionConfig(method="lineage"))
    assert [f for f, _ in ev] == [4]
    assert df.groupby("frame")["RLS"].max().to_dict()[4] == 1
    assert df["RLS"].sum() >= 1


# ---------------------------------------------------------------- scoring used by the model selector
def test_scoring_basics():
    a = np.zeros((40, 40), int); a[5:15, 5:15] = 1; a[20:30, 20:30] = 2
    assert scoring.ars_fg(a, a) == pytest.approx(1.0)
    assert scoring.matched_iou(a, np.zeros_like(a)) == []
    m = scoring.matched_iou(a, np.where(a == 2, 7, 0))
    assert m == [(2, 7, 1.0)]
    img = np.random.default_rng(0).random((32, 32)).astype(np.float32)
    assert scoring.perturb(img, np.random.default_rng(1)).shape == img.shape


# ---------------------------------------------------------------- I/O and config
def test_folder_pattern_selects_one_channel(tmp_path):
    import imageio.v3 as iio
    for t in range(3):
        for w, v in ((0, 100), (1, 900)):
            iio.imwrite(tmp_path / f"x_t{t:05d}_w0{w}.png", np.full((8, 8), v + t, np.uint16))
    mv = read_movie(str(tmp_path), pattern="*_w00.png")
    assert mv.data.shape == (3, 8, 8)
    assert mv.data[:, 0, 0].tolist() == [100, 101, 102]
    with pytest.raises(FileNotFoundError):
        read_movie(str(tmp_path), pattern="*_w05.png")


def test_tiff_stack_and_max_frames(tmp_path):
    import tifffile
    tifffile.imwrite(tmp_path / "m.tif", np.arange(5 * 16 * 16, dtype=np.uint16).reshape(5, 16, 16))
    mv = read_movie(str(tmp_path / "m.tif"), max_frames=2)
    assert mv.data.shape == (2, 16, 16)
    assert mv.pixel_size_um is None                            # no unit in the file: not guessed


def test_presets_load_and_register_alias(tmp_path):
    from importlib.resources import files
    for name in ("mammalian.yaml", "yeast_traps.yaml"):
        text = (files("upolar_prep") / "presets" / name).read_text().replace("CHANGE_ME", str(tmp_path / "x"))
        p = tmp_path / name
        p.write_text(text)
        cfg = load_config(p)
        assert isinstance(cfg, PipelineConfig)
    cfg = PipelineConfig.model_validate({"io": {"path": "x"}, "register": {"enabled": False}})
    assert cfg.registration.enabled is False


# ---------------------------------------------------------------- trap structure exclusion
def test_drop_structure_removes_pillars_keeps_cell():
    from upolar_prep.roi import drop_structure, structure_mask
    tpl = np.zeros((20, 30), np.int32)
    tpl[5:15, 2:8] = 1                                          # left pillar
    tpl[5:15, 22:28] = 2                                        # right pillar
    r = ROI(1, 0, 0, 24, 34, tpl_offset=(2, 2))                 # ROI has a 2 px margin around the template
    m = structure_mask(tpl, r, dilate=1)
    assert m[7, 4] and not m[12, 17]
    lab = np.zeros((1, 24, 34), np.int32)
    lab[0, 7:17, 4:10] = 1                                      # pillar found as an object
    lab[0, 9:15, 14:20] = 2                                     # cell in the gate
    lab[0, 7:12, 10:14] = 3                                     # cell touching a pillar, mostly off it
    out = drop_structure(lab, m, 0.5)
    assert set(np.unique(out)) == {0, 2, 3}


def test_keep_in_trap_drops_edge_objects():
    from upolar_prep.roi import keep_in_trap
    tpl = np.zeros((20, 30), np.int32)
    tpl[5:15, 5:25] = 1                                         # structure box: y 5-14, x 5-24 in template
    r = ROI(1, 0, 0, 30, 40, tpl_offset=(5, 5))                 # -> y 10-19, x 10-29 in the ROI
    lab = np.zeros((1, 30, 40), np.int32)
    lab[0, 12:16, 15:19] = 1                                    # inside the trap
    lab[0, 5:8, 20:23] = 2                                      # centre y 6: within a 5 px margin
    lab[0, 26:29, 35:39] = 3                                    # crop corner: outside
    out = keep_in_trap(lab, tpl, r, margin=5)
    assert set(np.unique(out)) == {0, 1, 2}


def test_imagej_slices_read_as_time(tmp_path):
    import tifffile
    a = (np.arange(5)[:, None, None] * np.ones((5, 8, 9))).astype(np.uint8)
    p = tmp_path / "movie.tif"
    tifffile.imwrite(p, a, imagej=True, metadata={"axes": "ZYX"})   # saved as slices, as ImageJ often does
    with pytest.warns(UserWarning, match="z_mode: time"):
        assert read_movie(str(p)).data.shape == (1, 8, 9)
    mv = read_movie(str(p), z_mode="time")
    assert mv.data.shape == (5, 8, 9) and mv.data[3].max() == 3


def test_lineage_checks_keep_mitosis_drop_debris_and_noncondensed():
    from upolar_prep.divisions import check_lineage
    rows = []
    def tr(tid, frames, area, inten, parent=0):
        rows.extend(dict(frame=f, track_id=tid, parent_id=parent, Area=a, mean_intensity=i, X=0.0, Y=0.0)
                    for f, a, i in zip(frames, area, inten))
    n = [100] * 10
    tr(1, range(10), [100] * 9 + [50], n)                       # condenses (50 = 0.5 median) then splits
    tr(2, range(10, 20), [60] * 10, n, parent=1); tr(3, range(10, 20), [60] * 10, n, parent=1)
    tr(4, range(10), [100] * 10, n)                              # no condensation: split rejected
    tr(5, range(10, 20), [100] * 10, n, parent=4); tr(6, range(10, 20), [100] * 10, n, parent=4)
    tr(7, range(10), [100] * 10, n)                              # one "daughter" only: rejected
    tr(8, range(10, 20), [100] * 10, n, parent=7)
    tr(9, range(20), [20] * 20, [300] * 20)                      # small bright speck all its life: debris
    for f in range(20):                                          # background objects set the frame median
        rows.append(dict(frame=f, track_id=100 + f, parent_id=0, Area=100, mean_intensity=100, X=0.0, Y=0.0))
    df = pd.DataFrame(rows)
    cfg = DivisionConfig(method="lineage", min_daughters=2, mitosis_shrink=0.75, debris_area=0.4)
    out, info = check_lineage(df, cfg)
    assert info["accepted"] == 1 and info["rejected_no_condensation"] == 1 and info["rejected_daughters"] == 1
    assert set(out.loc[out.parent_id > 0, "parent_id"]) == {1}
    assert 9 not in set(out.track_id) and info["debris_tracks_dropped"] == 1


def test_lineage_brightness_check():
    from upolar_prep.divisions import check_lineage
    rows = []
    def tr(tid, frames, inten, parent=0):
        rows.extend(dict(frame=f, track_id=tid, parent_id=parent, Area=100, mean_intensity=i, X=0.0, Y=0.0)
                    for f, i in zip(frames, inten))
    tr(1, range(10), [100] * 9 + [200])                          # brightens before splitting: kept
    tr(2, range(10, 15), [150] * 5, parent=1); tr(3, range(10, 15), [150] * 5, parent=1)
    tr(4, range(10), [100] * 10)                                 # stays dim: rejected
    tr(5, range(10, 15), [100] * 5, parent=4); tr(6, range(10, 15), [100] * 5, parent=4)
    for f in range(15):
        rows.extend(dict(frame=f, track_id=100 + 20 * j + f, parent_id=0, Area=100, mean_intensity=100, X=0.0, Y=0.0)
                    for j in range(3))
    out, info = check_lineage(pd.DataFrame(rows), DivisionConfig(method="lineage", min_daughters=2, mitosis_brightness=1.4))
    assert info["accepted"] == 1 and info["rejected_not_bright"] == 1
    assert set(out.loc[out.parent_id > 0, "parent_id"]) == {1}


def _tracks(rows):
    return pd.DataFrame([dict(frame=f, track_id=t, parent_id=p, X=x, Y=y, Area=a, mean_intensity=i)
                         for f, t, p, x, y, a, i in rows])


def test_close_gaps_joins_moving_track_and_keeps_far_one_apart():
    from upolar_prep.lineage_fix import close_gaps
    rows = [(f, 1, 0, 10.0 * f, 0.0, 100, 100) for f in range(5)]            # moves +10 px/frame, lost at 5-6
    rows += [(f, 2, 0, 10.0 * f + 2, 1.0, 100, 100) for f in range(7, 12)]   # reappears where predicted
    rows += [(f, 3, 0, 500.0, 500.0, 100, 100) for f in range(0, 4)]         # ends ...
    rows += [(f, 4, 0, 900.0, 900.0, 100, 100) for f in range(6, 12)]        # ... and an unrelated start far away
    out, n = close_gaps(_tracks(rows), max_frames=3, max_distance=20)
    assert n == 1
    assert set(out.loc[out.frame >= 7, "track_id"]) == {1, 4}
    assert out.loc[out.track_id == 1, "frame"].tolist() == [0, 1, 2, 3, 4, 7, 8, 9, 10, 11]


def test_rejected_split_continues_parent_track():
    from upolar_prep.divisions import check_lineage
    rows = [(f, 1, 0, 100.0, 100.0, 100, 100) for f in range(5)]                 # dim parent: split rejected
    rows += [(f, 2, 1, 102.0, 100.0, 100, 100) for f in range(5, 10)]            # continues right there
    rows += [(f, 3, 1, 150.0, 100.0, 100, 100) for f in range(5, 10)]            # the other "daughter"
    rows += [(f, 4, 2, 102.0, 100.0, 100, 300 if f == 12 else 100) for f in range(10, 13)]  # 2's own child
    rows += [(f, 50 + j, 0, 600.0 + j, 600.0, 100, 100) for f in range(13) for j in range(3)]
    df = _tracks(rows)
    cfg = DivisionConfig(method="lineage", min_daughters=2, mitosis_brightness=1.4, continue_rejected=True)
    out, info = check_lineage(df, cfg)
    assert info["continued"] == 2
    t1 = out[out.track_id == 1]
    assert t1.frame.tolist() == list(range(13)) and (t1.parent_id == 0).all()
    assert out.loc[out.track_id == 3, "parent_id"].eq(0).all()


def test_rescue_missing_fills_one_frame_gap_only():
    from upolar_prep.segment import rescue_missing
    out = np.zeros((3, 60, 60), np.int32)
    out[0, 10:20, 10:20] = 1; out[2, 10:20, 12:22] = 1                   # nucleus missing in frame 1
    out[:, 40:50, 40:50] = 2                                             # nucleus found in every frame
    nuc = np.ones((10, 10), bool)
    cands = [(1, (slice(10, 20), slice(11, 21)), nuc),                   # the missing nucleus: put back
             (1, (slice(40, 50), slice(30, 40)), nuc),                   # beside a nucleus already found: no
             (1, (slice(0, 5), slice(50, 55)), np.ones((5, 5), bool))]   # nothing before or after: no
    assert rescue_missing(out, cands, distance=15, area_ratio=2) == 1
    assert out[1, 15, 15] > 0 and out[1, 45, 35] == 0 and out[1, 2, 52] == 0


# ---------------------------------------------------------------- cell families
def test_families_split_lineages_and_keep_upolar_contract():
    from upolar_prep import families
    rows = []
    for t in range(1, 41):                                      # founder 1, divides after frame 40
        rows.append([t, 50 + t, 50, 300, 0, 1, 0])
    for t in range(41, 121):                                    # daughters 2 and 3; 3 runs into the edge
        rows.append([t, 90, 50, 150, int(t == 41), 2, 1])
        if t <= 100:
            rows.append([t, 90 + t - 40, 60, 150, int(t == 41), 3, 1])
    for t in range(1, 21):                                      # short family, dropped
        rows.append([t, 10, 10, 200, 0, 9, 0])
    up = pd.DataFrame(rows, columns=["Time", "X", "Y", "Area", "RLS", "track_id", "parent_id"])
    up = pd.concat([up, pd.DataFrame({"Time": [130], "X": [0.0], "Y": [0.0], "Area": [0.0], "RLS": [0],
                                      "track_id": [pd.NA], "parent_id": [pd.NA]})], ignore_index=True)
    fams = families.split(up, min_span=50, edge_px=10, shape=(200, 160))   # track 3 ends 9 px from the right
    assert len(fams) == 1
    f = fams[0]
    assert (f["start"], f["end"], f["cells"], f["divisions"], f["max_cells"]) == (1, 120, 3, 1, 2)
    assert f["ref"] == (51.0, 50.0) and f["edge_exits"] == [100]
    assert f["table"]["Time"].drop_duplicates().tolist() == list(range(1, 121))   # own frames only
    whole = families.split(up, min_span=50, whole_movie=True)[0]["table"]
    assert whole["Time"].drop_duplicates().tolist() == list(range(1, 131))
    assert (whole.loc[whole["Time"] > 120, "Area"] == 0).all()
