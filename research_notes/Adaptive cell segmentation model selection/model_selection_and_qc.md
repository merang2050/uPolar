# Automatic model selection, ensembling and ground-truth-free quality estimation for cell instance segmentation

Scope: pick the model and settings for each image or movie in the uPolar pipeline (μSAM2 hvit_t_cells AIS/APG, Cellpose-SAM cpsam, optionally cyto3/Omnipose/StarDist, Trackastra tracking, RTX 3050 4 GB) without fixed thresholds and without ground truth. Notes compiled 2026-12-18. About 15 searches and fetches were run. Items marked [UNVERIFIED] come from background knowledge and were not checked against a primary source in this session.

## Q1. Which segmentation quality estimators work without ground truth, and how well do they correlate with true accuracy?

### Takeaway
The best-supported label-free signal for ranking instance-segmentation models on microscopy is consistency of each model's output under small perturbations (CMR, Talks et al. 2025/26). Its Spearman correlation with mAP was about 0.83 for cells and nuclei, compared with about 0.16 for an ensemble pseudo-ground-truth baseline. Reverse classification accuracy (RCA) and learned QC networks correlate at r ≈ 0.75–0.97 with Dice in medical imaging, but they need a labelled reference set and have not been validated on cells. Inter-model agreement, the model's own confidence (SAM IoU, Cellpose flow error) and temporal consistency are useful but weaker or unquantified for cells. Ranking candidates within one image is more reliable than predicting absolute accuracy.

### Cited Findings
**Perturbation consistency (CMR): the strongest direct evidence for cell model ranking**
- Talks, Marchesini, Lumetti, Bolelli, Kreshuk, "Unsupervised Source-Free Ranking of Biomedical Segmentation Models Under Distribution Shift", arXiv:2503.00450 (v4, 8 Apr 2026, CC BY 4.0). The method ranks models by how stable their predictions are under perturbation. It needs only the predictions, so it works with black-box models — [arXiv](https://arxiv.org/html/2503.00450)
- Perturbations are additive Gaussian noise (gamma, brightness and contrast gave similar results) or test-time dropout. For instance segmentation the score is CMR-ARS, a foreground-restricted Adapted Rand Score between perturbed and unperturbed predictions. The per-image score is averaged over N perturbations, and the median is taken over images. The authors report that only about 2 inference passes per test image are needed — [arXiv](https://arxiv.org/html/2503.00450)
- Correlation with mAP for instance segmentation, cells (8 models): CMR-ARS (Gauss) Kendall τ 0.69, Spearman ρ 0.83, Pearson 0.90. CMR-ARS (dropout) gave 0.69 / 0.83 / 0.91. On nuclei (5 models): 0.72/0.83/0.79 (Gauss) and 0.80/0.85/0.84 (dropout). The SEG ensemble-consensus baseline scored only 0.12/0.16/0.31 on cells and 0.48/0.53/0.13 on nuclei — [arXiv](https://arxiv.org/html/2503.00450)
- On Covid-IF, CMR reproduced the true mSA ranking of μSAM ViT-T/B/L, Cellpose-SAM and a BioImage Model Zoo U-Net ("powerful-chipmunk"). No number is given for this case — [arXiv](https://arxiv.org/html/2503.00450)
- Stated limitations: "mode collapse" (all-foreground or all-background output) gives falsely high consistency. Generalist models (μSAM, Cellpose-SAM) may not match the target task exactly. The score fits pixel metrics (F1/mAP) better than boundary metrics. No top-1 accuracy is reported — [arXiv](https://arxiv.org/html/2503.00450)

**Ensemble or inter-model agreement (pseudo-ground truth)**
- SEG (Sims, Strgar, …, Chang; bioRxiv 2023, doi:10.1101/2023.02.23.529809). Majority vote over dilated centroids from U-Net, StarDist, Cellpose, Mesmer, UnMICST and Mask R-CNN, with leave-one-out softmax weights. On 5 annotated TMA cores its ranking (Mesmer > Cellpose > StarDist > UnMICST) matched the ground-truth ranking, but no correlation coefficient is reported. Code: github.com/lstrgar/seg-eval — [PMC9980141](https://pmc.ncbi.nlm.nih.gov/articles/PMC9980141/)
- A search summary reports that an equal-weight ensemble pseudo-ground truth reached Dice > 0.8 against annotations — [PMC9980141](https://pmc.ncbi.nlm.nih.gov/articles/PMC9980141/)
- In CMR's benchmark, SEG-style consensus correlated poorly with true mAP across 8 cell models (ρ 0.16) — [arXiv 2503.00450](https://arxiv.org/html/2503.00450)
- A search summary reports that, in UNet-ensemble uncertainty work, mean pairwise Dice between ensemble members correlated best with quality among the uncertainty measures tested (exact numbers not retrieved) — [ResearchGate, "An Exploration of Uncertainty Information for Segmentation Quality Assessment"](https://www.researchgate.net/publication/338763704_An_Exploration_of_Uncertainty_Information_for_Segmentation_Quality_Assessment)

**Reverse classification accuracy (RCA)**
- Valindria et al., "Reverse Classification Accuracy: Predicting Segmentation Performance in the Absence of Ground Truth", IEEE TMI 2017 (arXiv:1702.03407). A classifier is trained on the test image using its own prediction as pseudo-ground truth, then evaluated on a labelled reference database. The best reference-set score is the quality estimate — [arXiv](https://ar5iv.labs.arxiv.org/html/1702.03407)
- Correlation of predicted vs real DSC (multi-organ MRI, 35 subjects, 525 structures). Single-atlas RCA: r = 0.955 (RF segmentations), 0.973 (CNN), 0.962 (multi-atlas), MAE 0.05–0.07. Atlas Forests: r 0.83–0.88. Constrained CNN: r 0.72–0.77. Overlap metrics were predicted well (Jaccard r 0.899). Distance metrics were not (HD r 0.189, ASD r 0.022) — [arXiv](https://ar5iv.labs.arxiv.org/html/1702.03407)
- Robinson et al., J Cardiovasc Magn Reson 2019;21:18 (doi:10.1186/s12968-019-0523-x) applied RCA to UK Biobank CMR. The abstract reports 95% accuracy separating low- from high-quality segmentations on 4,800 scans, and 99% on a 400-scan subset. Abstract versions differ on these numbers — [PMC6416857](https://pmc.ncbi.nlm.nih.gov/articles/PMC6416857); [arXiv 1901.09351](https://arxiv.org/pdf/1901.09351.pdf)
- RCA has a high computational cost per case and cannot produce error maps — [arXiv 1907.12244](https://arxiv.org/pdf/1907.12244)

**Learned QC or Dice-regression networks**
- EvanySeg (arXiv:2409.14874) predicts Dice from an image–mask pair. It reports strong Pearson and Spearman correlation with true Dice, with ViT backbones better than ResNet. Evaluation was on medical images, not cells — [arXiv](https://arxiv.org/html/2409.14874v2)
- Bayesian QuickNAT (MC-dropout structure-wise uncertainty, brain MRI) reports correlations of 0.71–0.91 between uncertainty metrics and Dice — [arXiv 1811.09800](https://arxiv.org/pdf/1811.09800)
- Jungo et al., "Uncertainty-driven Sanity Check" (arXiv:1806.03106, 2018). On 30 postoperative brain tumour cases (mean Dice 0.792 ± 0.154), the uncertainty-based check flagged the worst case and 3 of 4 outliers. No correlation coefficient is given, and the venue is not confirmed (the user's "MICCAI 2019" could not be verified) — [arXiv](https://arxiv.org/abs/1806.03106)
- Machine Learning for Microscopy Hackathon 3, challenge 1.8 (segmentation QA without ground truth). A feature-based learned ranker reached Spearman 0.41 with Dice on cryo-ET, which was worse than a plain geometric mean of the same features (0.67). It reached about −0.12 on placenta data. The authors warn that scores are not Dice estimates and are not comparable across volumes. Evaluation used within-image ranking (Spearman, top-1 hit rate) — [GitHub Blue0318/mlm3-1.8](https://github.com/Blue0318/mlm3-1.8); [GitHub CalamandMaxence](https://github.com/CalamandMaxence/Hackathon_for_Microscopy_3)

**Test-time augmentation (TTA)**
- Moshkov et al., "Test-time augmentation for deep learning-based cell segmentation on microscopy images" (Sci Rep 2020; bioRxiv 814962). TTA improved accuracy on Data Science Bowl data, mainly at object borders and on uncertain objects. It was used to improve accuracy, not to predict errors — [PMC7081314](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7081314/)
- Wang et al. (Neurocomputing 2019) introduced TTA-based aleatoric uncertainty for medical segmentation. It gave better uncertainty estimates than dropout alone and reduced overconfident errors — [PMC6783308](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6783308/)
- No microscopy study was found that reports a correlation coefficient between TTA (flip/rotate) consistency and per-object error. CMR's Gaussian-noise consistency is the closest validated analogue — [arXiv 2503.00450](https://arxiv.org/html/2503.00450)

**Model-internal confidence**
- Cellpose `flow_threshold` is "the maximum allowed error of the flows for each mask" (default 0.4). `cellprob_threshold` defaults to 0.0. These are per-mask filters, not image-level quality estimators — [Cellpose docs](https://cellpose.readthedocs.io/en/latest/settings.html)
- Cellpose-SAM "does NOT calculate a style vector" in `CellposeModel.eval()` and returns zeros, so style-based routing needs Cellpose 3 (cyto3) — [Cellpose docs](https://cellpose.readthedocs.io/en/latest/settings.html)
- μSAM APG ranks and deduplicates masks by SAM's predicted IoU using NMS (t_nms = 0.9). The paper does not mention stability-score filtering — [Archit & Pape, arXiv 2603.17845](https://arxiv.org/html/2603.17845)
- No study was found that reports how well mean SAM predicted IoU or Cellpose flow error correlates with image-level AP on microscopy.

**Temporal consistency (time-lapse)**
- A detector-independent quality score for 3D live fluorescence cell segmentation (IEEE ISBI 2023; HAL hal-03923509) needs no ground truth or appearance priors. It learns each cell's dynamic parameters and flags inconsistent local displacements caused by segmentation errors — [HAL](https://hal.archives-ouvertes.fr/hal-03923509v1); [IEEE](https://ieeexplore.ieee.org/document/10123011/)
- MorphoNet 2.0 (eLife 2025) scores segmentations without ground truth from spatial priors (contour smoothness, shape regularity, volume) and temporal priors (stability, smooth evolution, object lifetime). Its authors note that a few residual errors over hundreds of frames disrupt long-term tracking — [eLife 106227](https://elifesciences.org/reviewed-preprints/106227v2)
- Ultrack (bioRxiv 2024) evaluates candidate segmentations and tracks jointly, using temporal consistency to select the most accurate segments — [bioRxiv](https://www.biorxiv.org/content/10.1101/2024.09.02.610652.full.pdf)

### Inferences
- For uPolar, the primary estimator should be CMR-style self-consistency, which is validated on cells. Inter-model agreement should not be the primary signal: in the only direct comparison found (CMR vs SEG), consensus ranked cell models poorly. A likely reason is that models that make the same errors agree with each other.
- Consistency must be paired with a mode-collapse guard, such as a plausible object count and foreground fraction, because empty or all-foreground outputs are trivially consistent.
- In time-lapse data, temporal consistency is a third, independent signal that costs almost nothing once masks exist. Examples are the IoU of linked objects between frames t and t+1, the count change rate, and the fraction of Trackastra tracks that are not short-lived. It has not been benchmarked against AP for 2D cells.
- RCA and learned QC networks are not practical here. RCA needs a labelled reference set of the same modality and is slow. Learned QC networks need training data and have not been validated on microscopy.

### Gaps
- No published correlation between μSAM predicted-IoU or stability statistics, or Cellpose flow error and cellprob, and image-level AP on microscopy.
- No microscopy benchmark of flip/rotate TTA consistency as a predictor of quality.
- Robinson 2019 is RCA-based. The "Fournel" QC network mentioned in the brief could not be identified.
- No validation of any of these signals on ~8 px yeast in traps.
- Exact EvanySeg correlation numbers were not retrieved.

## Q2. How have others chosen or ranked pretrained models for new unlabelled bioimage data?

### Takeaway
Three approaches have evidence behind them. Style-vector routing (Cellpose 2.0) adds a small gain of about 0.01–0.06 AP. A modality classifier routing to specialist models (NeurIPS 2022 team T2) worked but did not beat a single strong generalist. Consistency ranking (CMR) is the one validated label-free ranking method. Current benchmarks put Cellpose-SAM and μSAM APG consistently in the top three across modalities. The routing decision is therefore mostly about settings and failure cases, not about swapping in weaker models.

### Cited Findings
- **Cellpose 2.0 (Pachitariu & Stringer, Nat Methods 2022, doi:10.1038/s41592-022-01663-4).** Each image gets a 256-D style vector from global average pooling of the smallest convolutional maps. Style vectors were embedded with t-SNE and clustered with Leiden (100 neighbours, resolution 0.45) into 9 clusters (CP, TN1–3, LC1–4, CPx). New images are assigned by 5-nearest-neighbour Euclidean distance. The routed ensemble beat the generalist by about 0.01–0.06 AP, with the largest gains at high IoU thresholds and on the mixed class. There was no gain for nuclei, and none when the style was not broadcast — [PMC9718665](https://pmc.ncbi.nlm.nih.gov/articles/PMC9718665)
- Cellpose 2.0 concludes that the generalist transfers across image types but not across segmentation styles. Different zoo models give "different but valid" segmentations. The GUI has a "suggestion mode" that picks the model whose style matches the image. For new image types it recommends human-in-the-loop fine-tuning with about 100–200 ROIs (1–2 h) — [PMC9718665](https://pmc.ncbi.nlm.nih.gov/articles/PMC9718665)
- Cellpose-SAM returns zero style vectors, so style routing must use cyto3 as a featurizer — [Cellpose docs](https://cellpose.readthedocs.io/en/latest/settings.html)
- **NeurIPS 2022 Cell Segmentation Challenge (Ma et al., Nat Methods 2024, doi:10.1038/s41592-024-02233-6; arXiv 2308.05864):**
  - T1-osilab/MEDIAR, median F1 89.7%. SegFormer + MA-Net with Cellpose-style flows. It oversampled minor modalities found by unsupervised clustering of latent embeddings. It was the only top team to list TTA. Runtime about 2 s per 1000×1000 image.
  - T2-sribdmed, median F1 84.5%. The only team with explicit routing: a ResNet18 classifier sends images to 4 groups (using channel count, HSV saturation/value and cell area), with ConvNeXt-StarDist for round cells and ConvNeXt-HoVer for others.
  - T3-cells, median F1 84.4%. Contour Proposal Network with a boundary-uncertainty head and uncertainty-aware NMS.
  - Source: [arXiv](https://arxiv.org/html/2308.05864v2)
- In the same challenge, DIC was the hardest modality (T1 86.8%, T2 75.0%, T3 80.3%), and routed T2 dropped most there. On unseen yeast and bacteria, T1 scored 95.0%, T3 93.3% and T2 88.7%. Median peak GPU memory was about 3.1 GB on a 2080Ti. No top-3 team used a model ensemble — [arXiv](https://arxiv.org/html/2308.05864v2)
- The "KIDS-HE" team named in the brief does not appear in the paper text that was retrieved — [arXiv](https://arxiv.org/html/2308.05864v2)
- **Archit & Pape, "Revisiting foundation models for cell instance segmentation", MIDL 2026 (arXiv 2603.17845).** Mean segmentation accuracy (mSA) by modality:

  | Method | Label-free cells | Fluorescence cells | Fluorescence nuclei |
  |---|---|---|---|
  | CellPoseSAM | 0.544 | 0.363 | 0.483 |
  | μSAM APG | 0.541 | 0.344 | 0.518 |
  | μSAM AIS | 0.480 | 0.347 | 0.513 |
  | CellSAM | 0.380 | 0.272 | 0.386 |

  CellPoseSAM and APG are consistently in the top three. SAM2 automatic mask generation segmented nothing on several datasets, and SAM3 was not competitive — [arXiv](https://arxiv.org/html/2603.17845)
- APG defaults: t_fg = t_b = t_c = 0.5, minimum size s = 25 px, t_nms = 0.9. One point prompt per connected component, then SAM decoding — [arXiv](https://arxiv.org/html/2603.17845)
- **micro-sam docs.** `hvit_t_cells` is the default and fastest model, and larger hvit models are more accurate for automatic segmentation. AIS is the fastest mode. APG "gave the best overall results" but needs a GPU for timeseries and volumes. Images larger than 768 px are tiled by default (512 tiles, 128 halo, and the halo should exceed half the maximum object radius). SAM2 models without a decoder cannot run AIS or APG — [micro-sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)
- Cellpose-SAM was trained on ROI diameters of 7.5–120 px (mean 30). The diameter setting is optional and is mainly used to downsample large cells. ~8 px yeast sit at the very bottom of this range — [Cellpose docs](https://cellpose.readthedocs.io/en/latest/settings.html)
- Supervised transferability metrics (LEEP, LogME-type) mostly performed poorly for segmentation ranking in CMR's comparison, with LEEP the exception in semantic segmentation. Transfer Score, Nuclear Norm and Dispersion correlated weakly — [arXiv 2503.00450](https://arxiv.org/html/2503.00450)

### Inferences
- Use CMR, not a hand-written rule tree, as the label-free selector among {Cellpose-SAM, μSAM APG, μSAM AIS} and, optionally, among settings such as diameter rescale factors. Routing on image features (modality classifier or cyto3 style kNN) is then only a prior that decides which candidates to try first. This follows the Cellpose 2 and T2 designs.
- For ~8 px yeast, the evidence suggests upsampling by about 2–4× before both models, so objects land in the trained 7.5–120 px range (Cellpose-SAM mean 30). Which upsampling factor works best should be chosen by CMR consistency across factors, not fixed.

### Gaps
- No published head-to-head of style-kNN routing vs consistency ranking.
- No validated label-free selection method specific to time-lapse data.
- The CMR code repository and venue were not confirmed in this session.
- MEDIAR's own paper (Lee et al. 2022/23) was not fetched.

## Q3. How can instance segmentations from several models be combined, and what does this cost on a 4 GB GPU?

### Takeaway
Ensembling instance masks is less well evidenced than model selection. No top NeurIPS 2022 team ensembled models, CellSAM-style detector→SAM prompting underperforms, and APG is itself the effective "prompt SAM from a dense predictor" design. A practical, low-cost fusion is to use Cellpose-SAM masks (or their centroids) as prompts for μSAM2, or to pick per region, and to keep the best-scoring candidate per image rather than averaging masks.

### Cited Findings
- CellSAM (Israel et al., Van Valen lab, bioRxiv 2023; arXiv 2311.11004) prompts SAM with boxes from a CellFinder detector that shares the ViT backbone. It scored lowest of the four methods in the Archit & Pape benchmark (mSA 0.27–0.39) — [arXiv 2311.11004](https://arxiv.org/pdf/2311.11004v1.pdf); [arXiv 2603.17845](https://arxiv.org/html/2603.17845)
- Cellpose-SAM (Pachitariu, Rariden, Stringer, bioRxiv 2025, doi:10.1101/2025.04.28.651001) uses the SAM image encoder but discards the SAM decoder and uses Cellpose flows. It argues that a consensus annotation would roughly halve the error rate and that Cellpose-SAM approaches that bound — [bioRxiv](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf)
- APG = decoder-derived point prompts → SAM masks → size filter → NMS on predicted IoU. Several prompts per object are allowed because NMS removes duplicates — [arXiv 2603.17845](https://arxiv.org/html/2603.17845)
- SEG fusion: majority vote over dilated centroids with leave-one-out weights. Refined weights improved Dice in 4 of 5 cores — [PMC9980141](https://pmc.ncbi.nlm.nih.gov/articles/PMC9980141/)
- A 2025 kidney-nuclei preprint (arXiv 2510.01287) evaluates fusion ensembles and model agreement including Cellpose-SAM and CellViT++. Details were not verified — [arXiv](https://arxiv.org/html/2510.01287v1)
- MEDIAR used TTA plus sliding-window importance maps. The challenge discouraged large ensembles such as the 32-model DSB 2018 winner on efficiency grounds — [arXiv 2308.05864](https://arxiv.org/html/2308.05864v2)
- Median peak GPU memory of challenge submissions was about 3.1 GB, so single-model inference near a 4 GB budget is typical — [arXiv 2308.05864](https://arxiv.org/html/2308.05864v2)
- Trackastra (Gallusser & Weigert, ECCV 2024) is a transformer linker that takes masks as input [UNVERIFIED venue and details; not fetched this session].

### Inferences
- On 4 GB, run models one after another (load → infer → `del` → `torch.cuda.empty_cache()`), never in parallel. Use `hvit_t_cells` and tiling for μSAM, and fp16/bf16 where supported.
- CMR roughly doubles inference per candidate (one clean pass plus one perturbed pass). A budget of 2 models × 2 passes on a few sampled frames per movie is affordable. Running it on every frame is not needed if the choice is fixed per movie or position. Re-check when image statistics drift, for example on focus or illumination change.
- Instance-level fusion recipe (if used): match instances across models by Hungarian matching on IoU. Keep matched pairs and take the mask from the model with the higher per-image CMR score. Treat unmatched instances as candidates whose acceptance depends on per-object stability across perturbations, not on a fixed IoU cut-off. Per-object stability can be measured as the IoU of the object with its match in the perturbed prediction.

### Gaps
- No published benchmark of Cellpose-SAM + μSAM2 fusion.
- No measured VRAM for hvit_t_cells APG or cpsam on a 4 GB card.
- No evidence was found that weighted mask fusion (WBF-style) helps cell instance segmentation.

## Q4. What concrete decision rules and score formulas should the pipeline use?

### Takeaway
Replace fixed-threshold routing with a sample → candidate → score → select loop. Score each candidate by perturbation consistency (CMR-ARS), multiplied by a plausibility guard and combined with temporal consistency for movies. Select per movie or position with argmax, and re-select on drift. All weights are relative ranks within the candidate set, not absolute thresholds.

### Cited Findings
- Base signal and aggregation: CMR-ARS with Gaussian noise or dropout, mean over N perturbations, median over images. Spearman ρ ≈ 0.83 with mAP on cells — [arXiv 2503.00450](https://arxiv.org/html/2503.00450)
- Failure mode to guard against: mode collapse gives inflated consistency — [arXiv 2503.00450](https://arxiv.org/html/2503.00450)
- Temporal and shape priors as label-free QC (stability, lifetime, shape regularity) — [MorphoNet 2.0, eLife](https://elifesciences.org/reviewed-preprints/106227v2); [Ultrack](https://www.biorxiv.org/content/10.1101/2024.09.02.610652.full.pdf)
- RCA evidence that overlap metrics are estimable but distance metrics are not, so QC should target overlap-type quality — [Valindria 2017](https://ar5iv.labs.arxiv.org/html/1702.03407)

### Inferences (proposed design; not validated as a whole)
1. **Candidates per movie or position:**
   - C1 = Cellpose-SAM, auto diameter.
   - C2 = μSAM2 hvit_t_cells APG.
   - C3 = μSAM2 AIS (fast).
   - For small objects, add rescale variants of C1/C2 at ×2 and ×3. The variants are candidates, not rules.
   - The prior order comes from a cheap image descriptor (cyto3 256-D style plus a kNN over previously scored movies, or a modality tag). The descriptor only orders candidates and prunes to the top k = 2–3 under the time budget.
2. **Sampling:** pick K ≈ 5–8 frames spread across the movie, for example by k-means on per-frame intensity and sharpness statistics so that different conditions are covered.
3. **Per-frame consistency:** S_cons(m, f) = mean over n = 1..N (N = 2–4) of ARS_fg(M_m(I_f), M_m(I_f + ε_n)). Set ε's σ relative to each image's own robust noise estimate (for example MAD of a high-pass residual), so it adapts to image quality. Optionally add a flip-TTA pass, which is cheap but not validated.
4. **Plausibility guard (no hard thresholds):** G(m, f) = Φ(object count, foreground fraction, median area) as the robust z-score of each candidate's statistic against the median across all candidates for that frame. The guard down-weights outliers and catches empty or all-foreground collapse. Use a soft weight such as G = exp(−max|z|²/2).
5. **Temporal score (movies only):** S_temp(m) = median over t of the mean matched IoU between masks at t and t+1, Hungarian-matched (or 1 − fraction of Trackastra tracks shorter than 3 frames), times 1 − CV(count_t).
6. **Combined rank score:** R(m) = rank(median_f S_cons·G) + λ·rank(S_temp), with λ = 0.5 by default. Choose argmax_m R. Using ranks rather than raw values avoids calibrating across models, in line with the hackathon finding that within-image ranking works better than absolute estimates.
7. **Re-selection:** re-run scoring when the frame descriptor drifts by more than q95 of within-movie variability (a data-derived quantile, not a fixed constant), or every M frames.
8. **Object-level QC after selection:** flag objects with low per-object perturbation IoU, low temporal-match IoU, or shape-statistic outliers relative to the movie's own distribution, again using quantiles. Send flagged objects to review or to an APG re-prompt instead of deleting them.

**Failure modes:**
- Consistent but wrong models: systematic errors such as merging touching yeast are stable under noise. The temporal score partly catches this through count jumps.
- Generalist-task mismatch, for example a model segmenting traps or debris as cells. The guard helps only if most candidates are correct.
- Small objects near model limits.
- Compute cost: about (k candidates × (N+1) passes × K frames) extra inference per movie.

### Gaps
- None of the composite formula is published or validated. It must be checked on a small annotated uPolar subset by measuring Spearman of R against true AP per movie, which is also the minimum validation the CMR authors' methodology implies.
- Licences not verified this session: cellpose (BSD-3-Clause), micro-sam (MIT), StarDist (BSD-3), Omnipose (BSD-3) and Trackastra (BSD-3) [all UNVERIFIED]. CellSAM licence unknown.
