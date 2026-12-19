# Segmentation accuracy on mouse and human cells (Cell Tracking Challenge)

Run 2026-12-18 on the RTX 3050 (4 GB). Script: `preprocessing/bench/accuracy_ctc.py`; per-frame results:
`preprocessing/bench/accuracy_ctc_clean.jsonl`. Data: CTC training sets (not redistributed; kept in
`~/datasets/ctc`). 12 gold-annotated frames per dataset (6 per sequence, evenly spaced), 48 frames total.

Datasets: Fluo-N2DH-GOWT1 (mouse embryonic stem cells, fluorescent nuclei), Fluo-N2DL-HeLa (human HeLa,
fluorescent nuclei), PhC-C2DH-U373 (human glioblastoma U373, phase contrast, whole cells),
DIC-C2DH-HeLa (human HeLa, DIC, whole cells).

Metrics: **SEG** = official CTC segmentation score against gold truth (mean Jaccard per annotated object).
**F1** = detection F1 at IoU ≥ 0.5 against the complete silver truth. All models received the same
percentile-normalised frames and ran with default settings, no fine-tuning.

## SEG (higher is better)

| Model | DIC HeLa | GOWT1 (mouse) | Fluo HeLa | PhC U373 | Mean |
|---|---|---|---|---|---|
| **Cellpose-SAM `cpsam_v2`** | **0.764** | 0.760 | **0.793** | **0.914** | **0.808** |
| μSAM2 APG (accurate) | 0.677 | **0.821** | 0.767 | 0.636 | 0.725 |
| μSAM2 AIS (fast) | 0.626 | 0.715 | 0.732 | 0.802 | 0.719 |
| InstanSeg (cells output) | 0.314 | 0.701 | 0.732 | 0.027 | 0.443 |
| StarDist `2D_versatile_fluo` | 0.097 | 0.681 | 0.722 | 0.115 | 0.404 |
| InstanSeg (nuclei output) | 0.080 | 0.273 | 0.202 | 0.000 | 0.139 |

## Detection F1 at IoU 0.5 (silver truth)

| Model | DIC HeLa | GOWT1 | Fluo HeLa | PhC U373 | Mean |
|---|---|---|---|---|---|
| **Cellpose-SAM** | **0.897** | **0.937** | **0.926** | **0.936** | **0.924** |
| μSAM2 AIS | 0.645 | 0.919 | 0.916 | 0.594 | 0.768 |
| μSAM2 APG | 0.683 | 0.934 | 0.924 | 0.433 | 0.743 |
| InstanSeg cells | 0.403 | 0.934 | 0.903 | 0.012 | 0.563 |
| StarDist | 0.108 | 0.873 | 0.915 | 0.081 | 0.494 |
| InstanSeg nuclei | 0.130 | 0.849 | 0.268 | 0.000 | 0.312 |

Speed per image on the RTX 3050 (GPU): Cellpose-SAM 1.4–2.9 s, μSAM2 AIS 0.2–1.5 s, μSAM2 APG 1.0–3.8 s,
InstanSeg 0.1–0.5 s, StarDist 0.3–0.6 s.

## Findings
- **Cellpose-SAM is the most accurate model overall** (mean SEG 0.808, F1 0.924), best on 3 of 4 datasets
  and best F1 on all 4. It is the best choice even on the two fluorescent-nucleus datasets, where StarDist
  and InstanSeg are specialists (SEG 0.793 vs StarDist 0.722 on human HeLa nuclei; 0.760 vs 0.681 on mouse).
- μSAM2 APG was best on mouse GOWT1 nuclei (0.821) but much worse on phase contrast (0.636).
- StarDist and InstanSeg are competitive only on fluorescent nuclei and fail on label-free whole cells
  (DIC, phase), as expected from their training data.

## Ground-truth-free selector check
Choosing per dataset by perturbation consistency alone picked a model within 0.07 SEG of the best
(exact on 2/4; lost 0.061 on GOWT1, 0.071 on Fluo HeLa by picking StarDist). Multiplying by the
plausibility guard as designed (robust z-scores against the median of all candidates) made it worse
(up to −0.278 on U373): when most candidates solve the wrong task (nucleus models on whole cells),
their consensus becomes the "plausible" reference and penalises the correct model.
**Always using Cellpose-SAM scored higher on average (0.808) than either selector rule.**

## Decision
- Default segmenter: **Cellpose-SAM `cpsam_v2`** (changed from the provisional μSAM2 default).
- μSAM2 AIS stays as the fast option and for CPU-only machines; μSAM2 APG and StarDist/InstanSeg stay as
  candidates (StarDist/InstanSeg only for nuclear channels).
- The selector must not use the all-candidate consensus guard; it should compare a small set of strong
  candidates (Cellpose-SAM, μSAM2 APG/AIS, scale variants) and keep the guard only for collapse
  (empty / all-foreground). It must be re-checked on the user's own brain/spleen data, which these
  datasets do not represent (no microglia, no in vivo two-photon).
