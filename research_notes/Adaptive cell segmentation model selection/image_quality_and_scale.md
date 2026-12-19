# Automatic image quality and object-scale assessment to drive adaptive cell-segmentation model selection

Scope: published methods and tools for measuring modality, focus/blur, noise/SNR, illumination/contrast/saturation, object scale and density, and time-lapse quality drift, and how each could set model, upsampling, tiling and restoration choices for a μSAM2 (micro_sam) / Cellpose-SAM (cpsam_v2) pipeline. Research date: 2026-12-18. Items marked **[UNVERIFIED]** come from background knowledge and were not confirmed against a primary source in this session.

## Q1. Modality detection (fluorescence vs brightfield vs phase vs DIC)

### Takeaway
No standard, published, pretrained "microscopy modality classifier" was found. The top NeurIPS 2022 challenge solutions grouped images by **unsupervised clustering or classification on low-level image features** and used the groups to route or rebalance training. MEDIAR (1st place) used K-means into 40 latent "modalities". The 2nd-place team classified images on low-level characteristics and trained one segmentation model per category. For uPolar, a lightweight feature-based classifier (polarity, halo, histogram and spectrum statistics), or clustering on foundation-model embeddings, is the defensible, literature-backed approach.

### Cited Findings
- The NeurIPS 2022 Cell Segmentation Challenge benchmark (Ma et al., *Nature Methods* 2024, DOI 10.1038/s41592-024-02233-6) has >1,500 labelled images from >50 biological experiments and evaluated 28 algorithms. Its motivation is that existing methods "are often tailored to specific modalities or require manual interventions to specify hyper-parameters". The top solution was Transformer-based and applied "without manual parameter adjustments". — [arXiv 2308.05864](https://arxiv.org/abs/2308.05864v2); [Nature Methods](https://www.nature.com/articles/s41592-024-02233-6)
- **MEDIAR** (Lee et al., PMLR vol. 212, 2023; 1st place in NeurIPS 2022) "discovers the latent modality and amplifies lacking modality samples". The repo says it uses K-means clustering to discover 40 modalities, then over-samples minor clusters in training. Validation F1 was 0.9067. Code and weights: github.com/Lee-Gihun/MEDIAR. — [arXiv 2212.03465](https://arxiv.org/abs/2212.03465v1); [PMLR](https://proceedings.mlr.press/v212/lee23a.html); [GitHub](https://github.com/lee-gihun/mediar)
- **Lou et al.** "Multi-stream Cell Segmentation with Low-level Cues for Multi-modality Images" (arXiv 2310.14226, 2023; 2nd place NeurIPS 2022):
  - It builds "an automatic cell classification pipeline to label the microscopy images based on their low-level image characteristics" and trains a classifier on those labels.
  - It then trains a separate segmentation model per category, with different model types for roundish and irregular cells.
  - The abstract does not give the exact features or classifier. — [arXiv 2310.14226](https://arxiv.org/abs/2310.14226)
- μSAM (Archit et al., *Nature Methods* 22:579–591, 2025, DOI 10.1038/s41592-024-02580-4) concluded that "a single model that consistently improves across microscopy modalities is not feasible" with the current SAM architecture. It therefore ships separate LM and EM models, which supports explicit routing by domain. — [PMC11903314](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903314)
- Cellpose-SAM (Pachitariu, Rariden, Stringer, bioRxiv 10.1101/2025.04.28.651001) was made robust to "channel order, cell size, shot noise, downsampling, and isotropic and anisotropic blur". It is a single generalist model, so modality routing matters less for cpsam than for μSAM. — [bioRxiv](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf); [Janelia](https://www.janelia.org/publication/cellpose-sam-superhuman-generalization-for-cellular-segmentation)

### Inferences
- Simple, interpretable features separate the modalities without thresholds if they feed a classifier (logistic regression, random forest or k-NN) trained on a few labelled movies per modality:
  - **Fluorescence**: dark background with bright sparse objects, so histogram skew is strongly positive and the mode sits near the low percentiles.
  - **Brightfield and phase**: mid-grey background. Phase shows bright halos around dark cells, giving bimodal local contrast at edges.
  - **DIC**: directional, shadow-cast relief, i.e. anisotropic gradient orientation and an asymmetric power spectrum.
- Alternative (MEDIAR-style): cluster embeddings from the segmentation encoder, which μSAM already computes. Assign each new movie to its nearest labelled cluster.
- Modality is usually known from file metadata (OME-XML or vendor channel names). Metadata should be the primary source, with image-based classification as a check.

### Gaps
- I found no pretrained, packaged, published modality classifier (fluorescence/BF/phase/DIC) with code.
- I could not access the full text of Ma et al. 2024 (paywall redirect), so how teams 2–5 routed by modality is unconfirmed beyond the abstracts.

## Q2. Focus and blur assessment

### Takeaway
There are two robust, CPU-friendly options:
- **Google Microscope Image Focus Quality** (Yang et al. 2018): a pretrained CNN that gives absolute defocus level 0–10 per 84×84 patch, with a certainty score. It was validated on fluorescence only.
- **Classical metrics**, as in CellProfiler MeasureImageQuality:
  - Normalized variance (FocusScore): best for brightfield, phase and DIC (Sun 2004).
  - Correlation (Vollath): fluorescence.
  - PowerLogLogSlope (PLLS): general blur, as relative scores.

Classical metrics are relative, so they work best within a movie (frame-to-frame) rather than as absolute cutoffs.

### Cited Findings
- **Yang et al. 2018**, "Assessing microscope image focus quality with deep learning", *BMC Bioinformatics* 19:77, DOI 10.1186/s12859-018-2087-4. — [PMC5853029](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029); [Google Research](https://research.google/pubs/assessing-microscope-image-focus-quality-with-deep-learning/)
  - **Model**: CNN on 84×84 patches with 11 ordered defocus levels (≈3 px blur step, up to ≈30 px blur diameter). Per-patch certainty comes from normalized entropy.
  - **Training**: 384 in-focus Hoechst U2OS images, synthetically defocused with Poisson noise and random gain/offset. No manual labels.
  - **Accuracy**: 95% of images within one defocus level. In/out-of-focus F-score was 0.89 on Hoechst vs 0.84 for PLLS (Bray et al.), and 0.86 vs 0.83 on Phalloidin (an unseen stain).
  - **Not covered**: brightfield was not evaluated; it is listed as future work.
  - **Speed**: 1.1 s per 2048×2048 image single-threaded on CPU, vs 0.9 s for PLLS; scales linearly with pixel count.
  - **Code**: github.com/google/microscopeimagequality, Apache-2.0, TensorFlow ≥1.0. Fiji plugin "Microscope Focus Quality" and CellProfiler module "Measure Image Focus".
- **CellProfiler MeasureImageQuality** blur metrics. The manual advises running it on raw, not illumination-corrected, images. — [CellProfiler manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)
  - **FocusScore**: intensity variance normalized by mean. "Best-ranking algorithm for brightfield, phase contrast, and DIC images" (Sun et al. 2004). Suited to autofocus; less suited to comparing different fields of view.
  - **LocalFocusScore**: tile-wise normalized variance. Better for comparing across fields of view.
  - **Correlation**: spatial intensity correlation at a chosen scale (Vollath 1987), "optimal performance for fluorescence microscopy applications". Choose a scale "no bigger than the feature of interest".
  - **PowerLogLogSlope**: slope of the log-log power spectrum; "recommended for blur detection in most cases" (Field 1997).
- **Bray et al. 2012**, "Workflow and metrics for image quality control in large-scale high-content screens", *J Biomol Screen* 17:266–274. It covers out-of-focus images, debris, overexposure, saturation and uneven illumination, and found PLLS best on human-rated single-plane images. — [PMC3593271](https://pmc.ncbi.nlm.nih.gov/articles/PMC3593271); [Broad PDF](https://carpenter-singh-lab.broadinstitute.org/files/anne/files/56-Bray_JBiomolScreen_2011.pdf); [Yang 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029)
- PLLS limitation: separating in-focus from out-of-focus images "requires a user-selected threshold, making it difficult to interpret the absolute value of the metric on any given image". This motivated the absolute CNN measure. — [Yang 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029)
- Bray et al. also published ML-based QC in CellProfiler/CellProfiler Analyst (*Methods Mol Biol* 2016/2018): a classifier trained on many QC features flags bad images instead of per-metric thresholds. — [Broad](https://pubs.broadinstitute.org/bray_methodsmolbiol_2016); [Bray MiMB 2018 PDF](https://carpenter-singh-lab.broadinstitute.org/files/anne/files/111_Bray_MiMB_2018.pdf)
- **[UNVERIFIED]** Other classical focus measures: variance of Laplacian, Brenner gradient, Tenengrad, and wavelet energy ratios. Comparative evaluations include Sun et al. 2004 (*Microsc. Res. Tech.*) and Pertuz et al. 2013 (*Pattern Recognition*, "Analysis of focus measure operators for shape-from-focus"). Not re-checked this session.

### Inferences
- **Fluorescence movies**: run the Google focus model per 84 px patch. Its per-patch defocus map lets you mark out-of-focus ROIs or frames instead of whole movies, and its certainty output lets the system skip decisions it is unsure about. It is CPU-friendly but needs a legacy TF1 port, or ONNX conversion **[UNVERIFIED feasibility]**.
- **Brightfield, phase and DIC**: use normalized variance plus PLLS, expressed as **z-scores relative to the movie's own median**. This avoids hand-set absolute thresholds and detects defocus drift.
- **Decision mapping**:
  - High blur: enable a deblur/one-click restoration model (Cellpose3), or prefer cpsam, which was trained with blur augmentation, over μSAM AIS.
  - Severely blurred frames: flag them and propagate masks from neighbouring frames instead of segmenting.
- **8 px yeast**: the 84×84 patch is larger than a 60×60 trap crop, so compute focus at the full-frame level, not per trap.

### Gaps
- No published validation of the Google focus model on brightfield, phase or DIC was found; it is explicitly future work in the paper.
- I found no head-to-head benchmark (2020–2026) of focus metrics specifically for phase or DIC live-cell time-lapse.

## Q3. Noise/SNR, illumination, contrast/saturation and no-reference IQA

### Takeaway
- **Noise**: the Poisson-Gaussian model (Foi et al. 2008) is the physically correct noise model for microscopy. It estimates signal-dependent noise from a single image; a single σ (e.g. skimage `estimate_sigma`) is a weaker proxy.
- **Saturation and uneven illumination**: covered by CellProfiler/Bray QC metrics (PercentMaximal/Minimal, intensity statistics).
- **Microscopy-specific no-reference IQA**: µDeepIQA (Corbetta & Bocklitz, arXiv 2510.04859, 2025) predicts global and patch-wise quality maps. It is recent and not yet validated broadly.

### Cited Findings
- **Foi, Trimeche, Katkovnik, Egiazarian 2008**, "Practical Poissonian-Gaussian Noise Modeling and Fitting for Single-Image Raw-Data", *IEEE TIP* 17(10):1737–1754, DOI 10.1109/TIP.2008.2001399. — [dblp](https://dblp.org/rec/journals/tip/FoiTKE08); [PoGaIN paper](https://ar5iv.labs.arxiv.org/html/2210.12142)
  - Noise σ is modelled as a function of expected pixel value: a Poisson (shot) term plus a stationary Gaussian term.
  - The parameters are estimated automatically from one image, using level sets of pixels assumed to share the same underlying value.
- **CellProfiler saturation metrics**: PercentMaximal (high means saturation) and PercentMinimal (rises when there are no objects), plus mean/median/std/MAD intensity. — [CellProfiler manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)
- Bray 2012 QC targets include image overexposure, fluorophore saturation and uneven field illumination. — [PMC3593271](https://pmc.ncbi.nlm.nih.gov/articles/PMC3593271)
- **µDeepIQA** (Corbetta & Bocklitz, arXiv 2510.04859, Oct 2025, revised Dec 2025). — [arXiv](https://arxiv.org/abs/2510.04859); [alphaxiv](https://alphaxiv.org/abs/2510.04859v1)
  - Retrains a natural-image IQA CNN (WaDIQaM) for optical microscopy.
  - Outputs a global quality score, individual quality metrics and patch-wise quality maps; described as "fast".
  - Code: git.photonicdata.science/elena.corbetta/udeepiqa. Code licence not stated; paper is CC BY 4.0.
  - Same authors, 2024: "Machine Learning-Based Estimation of Experimental Artifacts and Image Quality in Fluorescence Microscopy".
- A 2025 bioRxiv preprint (10.1101/2025.08.05.668508) argues that image quality metrics "fail to accurately represent biological information in fluorescence microscopy". Generic IQA scores may therefore not predict segmentation quality. — [bioRxiv](https://www.biorxiv.org/content/10.1101/2025.08.05.668508.full.pdf)
- **QUAL-IF-AI** (bioRxiv 2024.01.26.577391): CNN-based artifact QC for immunofluorescence, with active learning. — [bioRxiv](https://www.biorxiv.org/content/10.1101/2024.01.26.577391.full.pdf)
- **Cellpose3** (Stringer & Pachitariu, *Nature Methods* 2025, DOI 10.1038/s41592-025-02595-5). — [PMC11903308](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC11903308/); [Cellpose docs: restore](https://cellpose.readthedocs.io/en/latest/restore.html); [MouseLand blog](https://mouseland.github.io/research/posts/cellpose3.html)
  - Restoration models for denoising, deblurring, upsampling and "one-click" (all degradations).
  - Trained to produce outputs "well segmented by a generalist segmentation model", not to reproduce pixel values.
  - Upsampling models target fixed diameters: `upsample_cyto3` to 30 px, `upsample_nuclei` to 17 px.
- **[UNVERIFIED]** Other noise and IQA tools:
  - `skimage.restoration.estimate_sigma`: wavelet-based robust MAD (Donoho) estimate of Gaussian σ, CPU-fast.
  - BRISQUE/NIQE: natural-image no-reference IQA (Mittal et al. 2012/2013), available in OpenCV-contrib/pyiqa. Not designed for microscopy.
  - Noise2Void (Krull et al., CVPR 2019): self-supervised denoising, not an estimator.

### Inferences
- **Per-movie SNR proxy**:
  - Fit Foi-style Poisson-Gaussian parameters (a, b).
  - Compute a per-object SNR, using the median object intensity over a background estimate, against the fitted σ at that intensity.
  - Low SNR → apply Cellpose3 denoise/one-click restoration before μSAM, or rely on cpsam, which was trained with shot-noise augmentation.
- **Illumination unevenness**: estimate via a large-scale smooth background, e.g. BaSiC **[UNVERIFIED]** or a low-order polynomial or very-large-σ Gaussian. Report the coefficient of variation of the background field. High unevenness favours flat-field correction before segmentation.
- **Saturation**: PercentMaximal > 0 on fluorescence suggests clipping. Lower its weight as a feature; do not use it as a gate.
- **Avoid hand thresholds**: feed all QC features (focus, SNR, saturation, unevenness, scale, density) into a small learned model, i.e. the Bray/CellProfiler-Analyst ML-QC approach. Train it on uPolar's own movies, labelled with which model/settings gave the best segmentation.

### Gaps
- I did not verify cellpose 4.x / cpsam_v2 compatibility with the Cellpose3 restoration models; the cellpose 4 docs still have a Restoration page.
- Runtime and licence of µDeepIQA are unknown.
- I found no microscopy-validated BRISQUE/NIQE study.

## Q4. Object scale (diameter) and density, including tiny (~8 px) yeast

### Takeaway
- **Cellpose-SAM** was trained on diameters of 7.5–120 px (mean 30 px) and is described as size-invariant. Diameter is optional and mainly controls resampling.
- **~8 px yeast** sits at the bottom edge of the cpsam range. One community model card reports degraded performance below about 7 px.
- **Earlier Cellpose versions** (1–3) estimated diameter with a SizeModel: linear regression on the 64-D style vector, followed by a second pass taking the median mask diameter. This is a ready-made, published way to estimate scale.
- **Recommendation**: upsample tiny-object crops so median diameter is about 20–30 px before cpsam or μSAM.

### Cited Findings
- **Cellpose docs on the SAM models**. — [Cellpose models docs](https://cellpose.readthedocs.io/en/latest/models.html)
  - Trained "on images with a range of diameters from 7.5 to 120 pixels, with a mean size of 30 pixels".
  - `diameter=60` downsamples by a factor of 2 (relative to 30 px).
  - SAM-based models use fixed 256×256 tiles; "this cannot be changed".
  - cpsam_v2, released June 2026 on a SAM-ViT-L backbone, "includes a fix in the training for low contrast regions".
- The Cellpose-SAM overview calls the model size-invariant, with diameter optional and mainly for speed. A community model card says cells outside roughly 7–100 px "segment worse; rescale the image first". That model card is third-party, not primary. — [Cellpose docs source](https://cellpose.readthedocs.io/en/latest/_sources/models.rst.txt); [HF fastforks/cellpose-sam](https://huggingface.co/fastforks/cellpose-sam)
- **Cellpose 1–3 SizeModel**. — [Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html); [v1 settings](https://cellpose.readthedocs.io/en/v1.0.2/settings.html); [v3 models source](https://cellpose.readthedocs.io/en/v3.1.1.1/_modules/cellpose/models.html)
  - The 64-D style vector feeds a linear regression to give a first size estimate.
  - The image is resized and re-segmented; the final estimate is the median mask diameter.
  - Models were trained at 30 px (cyto) and 17 px (nuclei). `diameter=None/0` triggers estimation.
- Cellpose-SAM robustness augmentation covers cell size, downsampling, shot noise and blur. — [bioRxiv 2025.04.28.651001](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf)
- **Cellpose3 upsampling models** restore images to 30 px (cyto3) or 17 px (nuclei) diameters, a published learned-upsampling route for small objects. — [Cellpose restore docs](https://cellpose.readthedocs.io/en/latest/restore.html)
- μSAM (Nature Methods 2025) fine-tuned SAM on >17,000 LM/EM images with >2 million annotated objects. No small-object or upsampling guidance appeared in the abstract or press material I retrieved. — [PMC11903314](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903314); [EurekAlert](https://www.eurekalert.org/news-releases/1074934)
- **Yeast in microfluidic traps**:
  - **BABY** (Pietsch et al., *eLife* 12:e79812, 2023; published in eLife, not Communications Biology): a CNN for budding yeast in ALCATRAS traps that separates overlapping cells by size class and assigns buds via bud necks. — [eLife](https://elifesciences.org/articles/79812)
  - Related: multiclass yeast segmentation in microstructures, arXiv 2011.08062. — [arXiv](https://ar5iv.labs.arxiv.org/html/2011.08062)
  - Yeast-in-microstructures instance dataset, arXiv 2304.07597. — [arXiv](https://arxiv.org/pdf/2304.07597)
- **[UNVERIFIED]** Scale-estimation alternatives:
  - Lindeberg scale-space blob detection with automatic scale selection (*IJCV* 1998): the scale-normalized LoG maximum gives σ ≈ r/√2 (`skimage.feature.blob_log`).
  - The radially averaged power-spectrum peak or autocorrelation first minimum gives the dominant object spacing.
  - Density-map counting: Lempitsky & Zisserman, NIPS 2010; Xie et al., 2018 "Microscopy cell counting with FCRNs".

### Inferences
- **Scale-estimation recipe without thresholds**:
  - **Pass 1**: run cpsam at native scale, or use LoG scale-space (`blob_log`) across σ, taking the median detected scale.
  - **Pass 2**: take the median equivalent diameter of the pass-1 masks, which is the Cellpose SizeModel logic.
  - **Then**: set the resampling factor = 30 / d_median for cpsam. For μSAM, pick a scale that puts objects comfortably inside its trained size range.
- **8 px yeast in 60×60 traps**: upsample each crop ×3–4, to about 24–32 px cell diameter and a 180–240 px crop. This also brings crops near cpsam's 256 px tile. Batch trap crops into one tiled canvas for GPU efficiency on 4 GB VRAM. Treat this as inference, not a published benchmark.
- **Density/crowding**: compute it from pass-1 masks (objects per area, fraction of touching masks) or the power-spectrum peak.
  - High crowding favours cpsam flows over μSAM AIS, and smaller tiles with larger overlap.
  - Sparse fields favour μSAM APG/AIS or cpsam at lower resolution for speed.

### Gaps
- I found no published benchmark of μSAM (hvit_t) performance versus object size, or of upsampling for objects ≤10 px.
- I found no peer-reviewed numeric evidence for cpsam accuracy below 7.5 px.

## Q5. Time-lapse specifics: per-frame drift (photobleaching, focus drift) and bad-frame detection

### Takeaway
I found no dedicated, recent (2020–2026) primary paper on per-frame QC for live-cell segmentation. The established approach is to compute standard QC metrics per frame and flag outliers relative to the movie's own distribution:
- Focus: PLLS, FocusScore, or the Google focus model.
- Intensity: mean, median, saturation.
- Noise: σ.

The Google focus model's absolute defocus scale is the only published absolute per-frame focus measure.

### Cited Findings
- CellProfiler QC metrics are per-image and designed for flagging outlier images in large screens. It also records outlier thresholds and aggregate statistics per experiment. — [CellProfiler manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html); [Bray 2012](https://pmc.ncbi.nlm.nih.gov/articles/PMC3593271)
- The Google focus model gives absolute defocus levels per patch, so focus drift can be tracked in comparable units across frames and movies. — [Yang 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029)
- FocusScore "assumes constant overall intensity and object count", so it is distorted by photobleaching and cell proliferation. LocalFocusScore is preferred across fields of view. — [CellProfiler manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)

### Inferences
- **Photobleaching**: fit a smooth (e.g. exponential) trend to per-frame median foreground intensity. As intensity drops, per-frame SNR falls, which can trigger denoising in later frames only.
- **Focus drift**: watch for changepoints in per-frame PLLS or defocus level. Use intensity-invariant metrics (PLLS, the CNN model), not raw FocusScore, because of bleaching.
- **Bad frames**: robust z-score of each QC feature against the movie's rolling median. Bad frames get mask propagation or tracking interpolation instead of re-segmentation.

### Gaps
- I found no primary 2020–2026 paper on automated bad-frame detection for live-cell segmentation; this area was not searched exhaustively.
