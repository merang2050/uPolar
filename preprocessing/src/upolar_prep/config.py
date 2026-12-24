"""Run configuration (YAML -> pydantic)."""
from __future__ import annotations

from pathlib import Path
from typing import Literal, Optional

import yaml
from pydantic import BaseModel, ConfigDict, Field


class IOConfig(BaseModel):
    path: str                                   # TIFF stack, folder of images, .nd2, or anything bioio reads
    channel: Optional[int] = None               # channel index for multi-channel data
    pixel_size_um: Optional[float] = None       # µm per pixel (overrides metadata)
    frame_interval_min: Optional[float] = None  # minutes between frames
    max_frames: Optional[int] = None            # read only the first N frames (quick tests)
    scene: Optional[int] = None                 # position / series index in multi-position files (.lif, .czi)
    z_mode: Literal["max", "plane", "3d", "time"] = "max"   # z-stacks: maximum projection, one plane (z_plane),
                                                # full 3D, or time: the slices are time points (ImageJ movies
                                                # saved as 'slices' instead of 'frames')
    z_step_um: Optional[float] = None           # z spacing (overrides metadata; 3D)
    z_plane: Optional[int] = None
    pattern: Optional[str] = None               # folders: glob that selects the frames, e.g. "*_w00.png"


class RegisterConfig(BaseModel):
    enabled: bool = True
    reference: Literal["previous", "first"] = "first"     # first: every frame to frame 0 (most accurate);
                                                          # previous: chained, for scenes that change a lot
    upsample: int = 20                          # sub-pixel precision 1/upsample
    bandpass: tuple[float, float] = (1.0, 8.0)  # difference-of-Gaussians sigmas (px) applied before correlation
    max_shift_px: float = 50.0                  # larger single-step shifts are treated as failures (set to 0)


class ROIConfig(BaseModel):
    mode: Literal["full", "grid", "manual", "template"] = "full"
    grid_shape: Optional[tuple[int, int]] = None        # (rows, cols) for mode=grid
    rois: list[tuple[int, int, int, int]] = Field(default_factory=list)  # (y0, x0, y1, x1) for mode=manual
    template_path: Optional[str] = None                 # image of one empty trap for mode=template
    match_threshold: float = 0.6                        # normalised cross-correlation threshold
    min_distance: Optional[int] = None                  # min spacing between traps (px); default = template size / 2
    ref_frame: int = 0                                   # frame used to find traps (after registration)
    ref_point: Optional[tuple[float, float]] = None      # (y, x) reference point inside each ROI, e.g. trap gate
    margin: int = 0                                      # extra pixels around each detected trap
    exclude_structure: Optional[float] = 0.5             # template mode: drop objects lying more than this fraction
                                                         # on what the segmenter finds in the empty template
                                                         # (the trap pillars); null keeps them
    trap_margin: Optional[float] = None                  # template mode: keep only objects whose centre lies within
                                                         # this many px of the trap structure (drops neighbours and
                                                         # debris at the crop edges); null keeps all


class SegmentConfig(BaseModel):
    backend: Literal["auto", "cellpose", "musam2", "instanseg", "stardist"] = "cellpose"   # Cellpose-SAM (most accurate on CTC); auto: choose per movie
    model: Optional[str] = None                 # musam2: hvit_t_cells | cellpose: cpsam_v2 |
                                                # instanseg: fluorescence_nuclei_and_cells | stardist: 2D_versatile_fluo
    instanseg_target: Literal["nuclei", "cells"] = "cells"
    # backend: auto (adaptive selection, see adaptive/selector.py)
    auto_probe_frames: int = 8
    auto_perturbations: int = 2
    auto_probe_size: Optional[int] = 768        # larger frames are probed on their most textured crop of this size
    auto_include_specialists: bool = False      # also try StarDist / InstanSeg (fluorescent nuclei channels)
    auto_candidates: Optional[list[dict]] = None  # override the default candidate list
    stardist_python: Optional[str] = None       # python of the separate StarDist/TensorFlow env
    musam2_mode: Literal["ais", "apg"] = "ais"
    device: Literal["auto", "cuda", "cpu"] = "auto"
    upsample: float = 1.0                       # rescale crops before segmentation (small yeast cells: 3-4)
    tile_shape: Optional[tuple[int, int]] = None
    masks_from: Optional[str] = None            # folder of an earlier run's *_masks.tif: skip segmentation and redo
                                                # the filtering, tracking, divisions and export
    halo: Optional[tuple[int, int]] = None
    batch_size: int = 8                         # cellpose batch
    min_area: int = 0                           # drop objects smaller than this (original px)
    max_area: Optional[int] = None              # drop objects larger than this (debris / clumps)
    flow_threshold: float = 0.4                 # cellpose: masks whose flows disagree with the network more than
                                                # this are dropped (cellpose's own quality check)
    flow_rescue: bool = False                   # cellpose, 2D movies: when a nucleus is missing in a frame but present
                                                # in the frame before or after, take the cell-probability region there
                                                # (cellpose's check had dropped or shattered its mask)
    flow_rescue_distance: float = 40.0          # px: that neighbour-frame object is this close ...
    flow_rescue_area_ratio: float = 2.0         # ... and within this area ratio
    # 3D (io.z_mode: 3d): min_area / max_area count voxels
    stitch_threshold: float = 0.25              # IoU that joins 2D objects of neighbouring planes into one 3D object
    cellpose_3d: bool = False                   # Cellpose native 3D (XY+XZ+YZ flows); needs much more GPU memory
    anisotropy: Optional[float] = None          # z step / pixel size for cellpose_3d (default: from metadata)


class LinkConfig(BaseModel):
    backend: Literal["hungarian", "trackastra"] = "hungarian"
    max_distance: float = 15.0                  # px; max centroid displacement between frames (hungarian)
    max_gap: int = 1                            # frames a track may be missing and still be continued
    division_style: Literal["bud", "split"] = "bud"   # bud: mother keeps her id (yeast); split: parent ends, 2 children (CTC)
    parent_max_distance: Optional[float] = None # newborn within this distance of a live track gets it as parent
    trackastra_model: str = "general_2d"
    trackastra_mode: Literal["greedy", "greedy_nodiv", "ilp"] = "greedy"
    trackastra_downsample: int = 1              # link on every n-th pixel (2 = a quarter of the memory); the
                                                # measurements still come from the full-resolution masks
    gap_closing: bool = False                   # after linking, join a track that ends to one starting near where
    gap_max_frames: int = 3                     # it was heading, up to this many frames later ...
    gap_max_distance: float = 50.0              # ... within this many px of the predicted position (grows by half
                                                # per extra frame of gap) ...
    gap_area_ratio: float = 3.0                 # ... and at most this area ratio between the two ends


class DivisionConfig(BaseModel):
    method: Literal["lineage", "area_peaks", "none"] = "lineage"
    count: Literal["all", "mother"] = "all"     # mother: only divisions of the persistent mother (yeast RLS)
    peak_distance: int = 5                      # area_peaks: min frames between divisions
    peak_prominence: Optional[float] = None     # area_peaks: default 0.25 * median non-zero total area
    smooth: int = 1                             # area_peaks: moving-average window (frames)
    # lineage only (nuclei time-lapses). Fractions are of the median object area in the ROI.
    min_daughters: int = 1                      # a split needs this many child tracks to count as a division
    mitosis_shrink: Optional[float] = None      # count a split only if the parent's area in its last frame is at
                                                # most this fraction (a nucleus condenses before mitosis); null = off
    mitosis_brightness: Optional[float] = None  # count a split only if the parent's brightness in its last frame is at
                                                # least this multiple of the frame median (condensed chromatin is
                                                # bright); on hand-marked nuclei this beat mitosis_shrink. null = off
    continue_rejected: bool = False             # a rejected split is a track that went on: its nearest child keeps
                                                # the parent's id instead of every child starting a new track
    debris_area: Optional[float] = None         # drop tracks whose median area is below this fraction ...
    debris_intensity: float = 1.3               # ... and whose median brightness is above this multiple of the
                                                # frame median (small bright specks); daughters of accepted
                                                # divisions are kept. null debris_area = off


class QCConfig(BaseModel):
    max_drift_px: float = 20.0
    count_jump: int = 3
    area_z: float = 4.0
    min_track_len: int = 3


class ExportConfig(BaseModel):
    out_dir: str = "upolar_out"
    prefix: str = "run"
    legacy_utc: bool = False                    # also write the old UTC detector layout (time_num, obj_X, ...)
    write_masks: bool = False                   # save label stacks per ROI as TIFF
    families: bool = False                      # also split each ROI into cell families (a cell and all its
                                                # descendants), one uPolar CSV each: <prefix>_roiNNN_families/
    family_min_span: int = 100                  # keep families tracked over at least this many frames
    family_edge_px: float = 40.0                # a track ending this close to the ROI border = left the field
    family_whole_movie: bool = False            # family CSVs cover frames 1..T (shared clock) instead of
                                                # only the family's own frames


class PipelineConfig(BaseModel):
    model_config = ConfigDict(populate_by_name=True)
    io: IOConfig
    registration: RegisterConfig = Field(default_factory=RegisterConfig, alias="register")  # YAML key: register
    roi: ROIConfig = ROIConfig()
    segment: SegmentConfig = SegmentConfig()
    link: LinkConfig = LinkConfig()
    divisions: DivisionConfig = DivisionConfig()
    qc: QCConfig = QCConfig()
    export: ExportConfig = ExportConfig()


def load_config(path: str | Path) -> PipelineConfig:
    with open(path) as fh:
        raw = yaml.safe_load(fh) or {}
    cfg = PipelineConfig.model_validate(raw)
    base = Path(path).resolve().parent                      # relative paths are relative to the config file
    if not Path(cfg.io.path).is_absolute():
        cfg.io.path = str(base / cfg.io.path)
    if cfg.roi.template_path and not Path(cfg.roi.template_path).is_absolute():
        cfg.roi.template_path = str(base / cfg.roi.template_path)
    if not Path(cfg.export.out_dir).is_absolute():
        cfg.export.out_dir = str(base / cfg.export.out_dir)
    return cfg
