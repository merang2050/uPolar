"""Read time-lapse data as a (T, Y, X) float32 array (or (T, Z, Y, X) with z_mode="3d") plus calibration."""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Optional

import numpy as np

IMAGE_EXT = {".tif", ".tiff", ".png", ".jpg", ".jpeg", ".bmp"}


@dataclass
class Movie:
    data: np.ndarray                    # (T, Y, X) float32, or (T, Z, Y, X) when read with z_mode="3d"
    pixel_size_um: Optional[float] = None
    frame_interval_min: Optional[float] = None
    source: str = ""
    z_step_um: Optional[float] = None   # spacing of z planes (3D only)

    @property
    def is_3d(self) -> bool:
        return self.data.ndim == 4


def _to_tyx(arr: np.ndarray, channel: Optional[int]) -> np.ndarray:
    """Squeeze to (T, Y, X). Accepts (Y,X), (T,Y,X), (T,C,Y,X), (T,Y,X,C)."""
    arr = np.asarray(arr)
    if arr.ndim == 2:
        return arr[None]
    if arr.ndim == 3:
        if arr.shape[-1] in (3, 4) and arr.shape[0] > 4:      # (T,Y,X,C) RGB(A) frames
            return arr[..., channel or 0] if channel is not None else arr[..., :3].mean(-1)
        return arr
    if arr.ndim == 4:
        if arr.shape[1] <= 8:                                  # (T,C,Y,X)
            return arr[:, channel or 0]
        return arr[..., channel or 0]                          # (T,Y,X,C)
    raise ValueError(f"cannot interpret array of shape {arr.shape} as a 2D time-lapse")


def _reduce_z(tzyx: np.ndarray, z_mode: str, z_plane: Optional[int]) -> np.ndarray:
    if z_mode == "3d":
        return tzyx                                            # keep the volume
    if z_mode == "time":                                       # slices are really time points (ImageJ often
        if tzyx.shape[0] != 1:                                 # saves a movie as 'slices' instead of 'frames')
            raise ValueError(f"z_mode='time' needs a file without its own time axis (got {tzyx.shape[0]} frames)")
        return tzyx[0]
    if tzyx.shape[1] == 1:
        return tzyx[:, 0]
    if z_mode == "plane":
        return tzyx[:, tzyx.shape[1] // 2 if z_plane is None else z_plane]
    return tzyx.max(axis=1)                                    # maximum-intensity projection


def _axes_to_tzyx(arr: np.ndarray, axes: str, channel: Optional[int]) -> np.ndarray:
    """Reorder a tifffile series (axes like 'TZCYX', 'ZYX', 'QZYX') to (T, Z, Y, X)."""
    axes = axes.replace("Q", "T").replace("I", "T")
    if "C" in axes:
        arr = np.take(arr, channel or 0, axis=axes.index("C"))
        axes = axes.replace("C", "")
    if "S" in axes:                                            # RGB samples: average
        arr = arr.mean(axis=axes.index("S"))
        axes = axes.replace("S", "")
    if "T" not in axes:
        arr, axes = arr[None], "T" + axes
    keep = [axes.index(a) for a in "TZYX"]
    return np.transpose(arr, keep)


def read_movie(path: str, channel: Optional[int] = None, pixel_size_um: Optional[float] = None,
               frame_interval_min: Optional[float] = None, max_frames: Optional[int] = None,
               scene: Optional[int] = None, z_mode: str = "max", z_plane: Optional[int] = None,
               pattern: Optional[str] = None, z_step_um: Optional[float] = None) -> Movie:
    p = Path(path)
    px, dt, dz = None, None, None
    if p.is_dir():                                             # folder of single frames, sorted by name
        import imageio.v3 as iio
        found = p.glob(pattern) if pattern else p.iterdir()   # pattern picks one channel, e.g. "*_w00.png"
        files = sorted(f for f in found if f.suffix.lower() in IMAGE_EXT)
        if not files:
            raise FileNotFoundError(f"no images in {p}" + (f" matching {pattern!r}" if pattern else ""))
        files = files[:max_frames] if max_frames else files
        frames = [_to_tyx(iio.imread(f), channel)[0] for f in files]
        arr = np.stack(frames)
    elif p.suffix.lower() in (".tif", ".tiff") and not p.name.lower().endswith((".ome.tif", ".ome.tiff")):
        import tifffile
        with tifffile.TiffFile(p) as tf:
            arr = tf.asarray()
            axes = tf.series[0].axes if tf.series else ""
            try:                                               # ImageJ / OME pixel size if present
                page = tf.pages[0]
                tag = page.tags.get("XResolution")
                unit = page.tags.get("ResolutionUnit")
                ij_unit = (tf.imagej_metadata or {}).get("unit", "")
                per = {2: 25400.0, 3: 10000.0}.get(int(unit.value) if unit else 1)   # µm per inch / cm
                if tag and tag.value[0]:
                    ppu = tag.value[0] / tag.value[1]               # pixels per unit
                    if ij_unit in ("micron", "um", "µm", "\\u00B5m"):
                        px = 1.0 / ppu
                    elif per and ppu != 1:
                        px = per / ppu
                if tf.imagej_metadata and tf.imagej_metadata.get("finterval"):
                    dt = float(tf.imagej_metadata["finterval"]) / 60.0
                if tf.imagej_metadata and tf.imagej_metadata.get("spacing"):
                    dz = float(tf.imagej_metadata["spacing"])
            except Exception:
                pass
        if "Z" in axes and len(axes) == arr.ndim:              # z-stack: reorder to TZYX, then reduce or keep
            if "T" not in axes and "Q" not in axes and "I" not in axes and z_mode not in ("time", "3d"):
                import warnings
                warnings.warn(f"{p.name}: {arr.shape[axes.index('Z')]} z-slices and no time axis; they are merged "
                              f"by z_mode={z_mode!r}. If the slices are time points (common for movies saved by "
                              f"ImageJ), set io.z_mode: time", stacklevel=2)
            arr = _axes_to_tzyx(arr, axes, channel)
            arr = _reduce_z(arr, z_mode, z_plane)
        else:
            arr = _to_tyx(arr, channel)
    elif p.suffix.lower() == ".nd2":
        import nd2                                             # optional dependency: pip install nd2
        with nd2.ND2File(p) as f:
            arr = f.asarray()
            px = f.voxel_size().x
        arr = _to_tyx(arr, channel)
    else:                                                      # .czi, .lif, .ome.tif, ... via bioio plugins
        from bioio import BioImage
        img = BioImage(p)
        if scene is not None:
            img.set_scene(scene)
        arr = img.get_image_data("TZYX", C=channel or 0)
        arr = _reduce_z(arr, z_mode, z_plane)
        px = img.physical_pixel_sizes.X
        dz = img.physical_pixel_sizes.Z
        try:
            dt = dt or (img.time_interval.total_seconds() / 60.0 if img.time_interval else None)
        except Exception:
            pass
    if max_frames:
        arr = arr[:max_frames]
    if z_mode == "3d" and arr.ndim != 4:
        raise ValueError(f"z_mode='3d' but {p.name} has no z axis (read shape {arr.shape})")
    return Movie(arr.astype(np.float32), pixel_size_um or px, frame_interval_min or dt, str(p), z_step_um or dz)
