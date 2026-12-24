"""End-to-end run: read -> register -> ROIs -> segment -> features -> link -> divisions -> QC -> export."""
from __future__ import annotations

import json
import platform
import time
from importlib import metadata
from pathlib import Path

import numpy as np
import pandas as pd

from . import divisions, export, families, features, lineage_fix, qc, register, roi
from .io import read_movie
from .link import make_linker
from .segment import make_segmenter


def _versions():
    out = {"python": platform.python_version()}
    for p in ("upolar-prep", "numpy", "scikit-image", "scipy", "pandas", "torch", "micro_sam", "cellpose",
              "trackastra", "tifffile"):
        try:
            out[p] = metadata.version(p)
        except metadata.PackageNotFoundError:
            pass
    return out


def run(cfg, log=print) -> dict:
    t0 = time.time()
    out = Path(cfg.export.out_dir)
    out.mkdir(parents=True, exist_ok=True)

    mv = read_movie(cfg.io.path, cfg.io.channel, cfg.io.pixel_size_um, cfg.io.frame_interval_min, cfg.io.max_frames,
                    scene=cfg.io.scene, z_mode=cfg.io.z_mode, z_plane=cfg.io.z_plane, pattern=cfg.io.pattern)
    stack = mv.data
    T = stack.shape[0]
    log(f"read {mv.source}: {stack.shape} (T, Y, X), pixel {mv.pixel_size_um} µm, interval {mv.frame_interval_min} min")

    shifts = None
    rc = cfg.registration
    if rc.enabled and T > 1:
        shifts = register.estimate_drift(stack, rc.reference, rc.upsample, rc.max_shift_px, tuple(rc.bandpass))
        stack = register.apply_drift(stack, shifts)
        log(f"registered: max cumulative drift {np.abs(shifts).max():.2f} px")

    rois = roi.make_rois(stack[min(cfg.roi.ref_frame, T - 1)], cfg.roi)
    log(f"{len(rois)} ROI(s) ({cfg.roi.mode})")

    selection = None
    if cfg.segment.backend == "auto":
        from .adaptive.selector import select
        crops = [stack[:, r.slices[0], r.slices[1]] for r in rois]
        seg_cfg, selection = select(crops, cfg.segment, mv.pixel_size_um, cfg.segment.auto_probe_frames,
                                    cfg.segment.auto_perturbations, cfg.segment.auto_include_specialists,
                                    cfg.segment.auto_candidates, log=log, probe_size=cfg.segment.auto_probe_size)
    else:
        seg_cfg = cfg.segment
    seg = make_segmenter(seg_cfg, mv.pixel_size_um)
    linker = make_linker(cfg.link, cfg.segment.device)
    tpl_labels = None
    if cfg.roi.mode == "template" and (cfg.roi.exclude_structure is not None or cfg.roi.trap_margin is not None):
        tpl_labels = seg.segment_stack(roi.load_template(cfg.roi.template_path)[None])[0]
        log(f"trap structure: {int(len(np.unique(tpl_labels)) - 1)} object(s) in the empty template are excluded")
    combined, summary = [], []
    for r in rois:
        crop = stack[:, r.slices[0], r.slices[1]]
        name = f"{cfg.export.prefix}_roi{r.id:03d}"
        if cfg.segment.masks_from:                       # reuse an earlier run's masks (same ROIs and prefix)
            import tifffile
            masks = tifffile.imread(Path(cfg.segment.masks_from) / f"{name}_masks.tif").astype(np.int32)
            if masks.shape != crop.shape:
                raise ValueError(f"{name}: saved masks {masks.shape} do not match the crop {crop.shape}")
        else:
            masks = seg.segment_stack(crop)
            if getattr(seg, "n_rescued", None):
                log(f"  {name}: {seg.n_rescued} nucleus mask(s) put back where cellpose had dropped them")
        if tpl_labels is not None and cfg.roi.exclude_structure is not None:
            masks = roi.drop_structure(masks, roi.structure_mask(tpl_labels, r), cfg.roi.exclude_structure)
        if tpl_labels is not None and cfg.roi.trap_margin is not None:
            masks = roi.keep_in_trap(masks, tpl_labels, r, cfg.roi.trap_margin)
        if cfg.export.write_masks and not cfg.segment.masks_from:   # save before tracking, so a failed
            import tifffile                                          # link step can resume via masks_from
            tifffile.imwrite(out / f"{name}_masks.tif", masks, compression="zlib")
        feats = features.extract(masks, crop)
        tracked = linker(masks, crop, feats) if len(feats) else feats.assign(track_id=[], parent_id=[])
        checked = cfg.divisions.method == "lineage" and cfg.divisions.continue_rejected and len(tracked) > 0
        if checked:
            tracked, info = divisions.check_lineage(tracked, cfg.divisions)   # mend rejected splits first,
            log(f"  {name}: {info.get('continued', 0)} rejected split(s) continued as one track")  # then close gaps
        if cfg.link.gap_closing and len(tracked):
            tracked, n_join = lineage_fix.close_gaps(tracked, cfg.link.gap_max_frames, cfg.link.gap_max_distance,
                                                     cfg.link.gap_area_ratio)
            log(f"  {name}: gap closing joined {n_join} broken track(s)")
        annotated, events = divisions.annotate(tracked, T, cfg.divisions, checked=checked)
        flagged = qc.flag(annotated, shifts, cfg.qc)
        up = export.to_upolar(flagged, T, r, mv.pixel_size_um, mv.frame_interval_min)
        up.to_csv(out / f"{name}.csv", index=False)
        if cfg.export.legacy_utc:
            export.to_legacy_utc(up).to_csv(out / f"{name}_legacy.csv", index=False)
        n_fam = None
        if cfg.export.families:
            fams = families.split(up, cfg.export.family_min_span, cfg.export.family_edge_px,
                                  (r.y1 - r.y0, r.x1 - r.x0), cfg.export.family_whole_movie)
            families.write(fams, out / f"{name}_families")
            n_fam = len(fams)
            log(f"  {name}: {n_fam} cell famil{'y' if n_fam == 1 else 'ies'} tracked over "
                f">= {cfg.export.family_min_span} frames, {sum(d['divisions'] > 0 for d in fams)} with a division")
        if cfg.export.write_masks and cfg.segment.masks_from:      # filtered masks of a resumed run
            import tifffile
            tifffile.imwrite(out / f"{name}_masks.tif", masks, compression="zlib")
        combined.append(up)
        n_tracks = int(up["track_id"].dropna().nunique())
        summary.append({"roi": r.id, "box_yxyx": [r.y0, r.x0, r.y1, r.x1], "ref_point": r.ref_point,
                        "match_score": r.score, "n_detections": int((up["Area"] > 0).sum()),
                        "n_tracks": n_tracks, "n_divisions": len(events),
                        "division_frames": [f + 1 for f, _ in events],
                        "empty_frames": int((up["Area"] == 0).sum()), "n_families": n_fam})
        log(f"  ROI {r.id}: {summary[-1]['n_detections']} detections, {n_tracks} tracks, {len(events)} divisions")

    all_df = pd.concat(combined, ignore_index=True) if combined else pd.DataFrame()
    all_df.to_csv(out / f"{cfg.export.prefix}_all.csv", index=False)
    manifest = {"config": cfg.model_dump(by_alias=True), "versions": _versions(), "input_shape": list(mv.data.shape),
                "pixel_size_um": mv.pixel_size_um, "frame_interval_min": mv.frame_interval_min,
                "drift_px": None if shifts is None else shifts.round(3).tolist(), "rois": summary,
                "segmentation_selection": selection,
                "runtime_s": round(time.time() - t0, 2)}
    (out / f"{cfg.export.prefix}_manifest.json").write_text(json.dumps(manifest, indent=1, default=str))
    log(f"done in {manifest['runtime_s']} s -> {out}")
    return manifest
