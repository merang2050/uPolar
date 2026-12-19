# Phase 0 benchmark: segmentation on the RTX 3050 Laptop (4 GB)

Run 2026-12-16. Environment: conda `upolar-prep`, Python 3.12, torch 2.11.0+cu128 (driver 595.112, CUDA 13.2),
cellpose 4.2.1.1, micro_sam 2.0.2 (sam2 1.1.0), trackastra 0.5.6. Script and raw results: `preprocessing/bench/`.

Test images: `skimage.data.human_mitosis` (512², fluorescent nuclei), the same tiled to 1024², and a synthetic
960² mosaic of 16 trap-sized 60×60 brightfield-like crops upsampled ×4, containing 33 drawn cells (~8 px across before upsampling).
Times are per image after a warm-up run; memory is PyTorch peak (allocated / reserved).

| Backend | Device | 512² nuclei | 1024² nuclei | 960² trap mosaic (33 cells) | Peak VRAM (reserved) |
|---|---|---|---|---|---|
| Cellpose-SAM `cpsam_v2` | GPU | 1.09 s, 333 obj | 3.03 s, 1330 obj | 2.98 s, 33 obj | 1.88 GB |
| Cellpose-SAM `cpsam` | GPU | 1.04 s, 330 obj | 3.05 s, 1321 obj | 2.92 s, 32 obj | 1.88 GB |
| μSAM2 `hvit_t_cells` AIS | GPU | **0.20 s**, 315 obj | **1.24 s**, 1182 obj | **1.21 s**, 30 obj | **1.51 GB** |
| μSAM2 `hvit_t_cells` APG | GPU | 2.67 s, 322 obj | out of memory | — | 2.77 GB |
| μSAM2 APG, tiled 384² + 64 halo | GPU | 4.95 s, 323 obj | 17.3 s, 1279 obj | 2.27 s, 32 obj | 3.24 GB |
| μSAM2 AIS + Trackastra (10 frames, 512²) | GPU | 4.12 s total | — | — | 1.55 GB |
| Cellpose-SAM `cpsam_v2` | CPU | 405 s | not run | not run | — |
| μSAM2 `hvit_t_cells` AIS | CPU | 3.07 s, 314 obj | not run | 15.0 s, 30 obj | — |

`cpdino` failed to load (needs the DINOv3 dependency, not installed).

## Findings
- **Both default candidates fit in 4 GB.** The report's main unverified risk is resolved: Cellpose-SAM peaks at ~1.9 GB, μSAM2 AIS at ~1.5 GB.
- **μSAM2 AIS is 2.5–5× faster on GPU and ~130× faster on CPU** than Cellpose-SAM. A 391-frame experiment: ~8 min (μSAM2 GPU) vs ~20 min (Cellpose-SAM GPU); on CPU ~20 min vs ~44 h.
- **μSAM2 APG** (its most accurate mode) needs tiling above ~512² and peaks at ~3.2 GB, so it is opt-in only on this GPU.
- **Object counts:** Cellpose-SAM finds a few more objects (333 vs 315 nuclei; 33 vs 30 synthetic trap cells). These test images have no ground-truth masks, so this does not say which is more accurate; accuracy must be measured on annotated data (Phase 2–3) and the user's own images.
- μSAM2 automatic tracking (segmentation + Trackastra) runs end to end on this GPU.

## Decision
Use **μSAM2 `hvit_t_cells` AIS as the provisional default segmenter** (the user's preference, fits with the most headroom, fastest, and usable on CPU), with **Cellpose-SAM `cpsam_v2` as the built-in alternative** and the accuracy tie-breaker on annotated data. μSAM2 APG stays opt-in with tiling. Revisit once accuracy is measured: switch the default to Cellpose-SAM if μSAM2 scores more than about 0.02 lower.
