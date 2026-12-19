# Segmentation models for time-lapse microscopy (uPolar preprocessing): μSAM2 / micro-sam, SAM-based models, Cellpose, StarDist, Omnipose, Mesmer, classic methods, benchmarks

Research date: 2026-12-15. Notation: **[fetched]** = verified this session from the linked page; **[prior knowledge]** = bibliographic fact from the researcher's background knowledge with canonical DOI/link, NOT re-fetched this session (verify before final citation). bioRxiv returned HTTP 429 on every request, so the μSAM2 preprint's full text (exact numbers, authors list, VRAM tables) could not be read directly. Its details below come from search-engine snippets of that preprint plus the micro-sam docs, README and release notes.

## Q1. μSAM / micro-sam and its SAM2 successor (μSAM2 / micro-sam 2)

### Takeaway
The official name is **"Segment Anything for Microscopy 2" (μSAM2)**, bioRxiv preprint DOI 10.64898/2026.11.12.766082, posted mid-November 2026. It ships as **micro_sam v2.x** (v2.0.0 released 18 Nov 2026, latest v2.0.2 on 2 Dec 2026, MIT licence), built on SAM 2.1 hierarchical ViT (Hiera) backbones. Default model: `hvit_t_cells`. It gives prompt-free automatic instance segmentation (AIS, plus the more accurate APG) per frame and automatic 2D+t tracking through **Trackastra**. Interactive tracking uses SAM2 video propagation. It runs on CPU for 2D per-frame segmentation. The docs say automatic tracking and APG on timeseries are impractically slow without a GPU. No official VRAM figure exists, so 4 GB support is unverified, though `hvit_t_cells` is the most likely to fit.

### Cited Findings
**Identity, paper, dates**
- μSAM2 preprint "Segment Anything for Microscopy 2", bioRxiv DOI 10.64898/2026.11.12.766082. It is described as "a foundation model that adapts SAM2 for joint 2D and 3D segmentation in light and electron microscopy", based on SAM2's hierarchical vision transformer, and it retains SAM2's interactive image and video segmentation components — [bioRxiv μSAM2 PDF (search snippet; full text blocked by 429)](https://www.biorxiv.org/content/10.64898/2026.11.12.766082v1.full.pdf)
- The README cites the μSAM2 preprint as https://doi.org/10.64898/2026.11.12.766082 and μSAM1 as Nature Methods article s41592-024-02580-4. It asks users of automatic tracking to also cite Trackastra (arXiv 2405.15700) — [micro-sam GitHub README](https://github.com/computational-cell-analytics/micro-sam) [fetched]
- A secondary news post dated 2026-11-20 announced μSAM2's release for interactive and automatic segmentation, classification and tracking — [AGI Hunt (search snippet only; page body not retrievable)](https://agihunt.info/en/p/1a1f49b481150325e86d1aba4d2)
- Naming: the GitHub releases use "micro-sam2" and "micro_sam 2"; some PR titles say "uSAM2" or "UniSAM2". The preprint and README say "μSAM2" — [micro-sam releases](https://github.com/computational-cell-analytics/micro-sam/releases) [fetched]
- μSAM1: Archit A., Freckmann L., Nair S., …, Pape C. "Segment Anything for Microscopy", Nature Methods 22, 579–591 (2025), doi:10.1038/s41592-024-02580-4. The preprint was bioRxiv 10.1101/2023.08.21.554208 (Aug 2023) — [Nature Methods](https://www.nature.com/articles/s41592-024-02580-4) (link fetched via the README; volume and pages are [prior knowledge]); [bioRxiv 2023](https://www.biorxiv.org/content/10.1101/2023.08.21.554208v1.full.pdf)

**Releases and licence**
- v2.0.0 (18 Nov): "micro_sam 2 is built on SAM2 and the new micro-sam2 models for microscopy". Only SAM 2.1 checkpoints are supported, not 2.0. The segmentation and tracking annotators are SAM2-only. SAM1 code moved to `micro_sam.v1`. New models: preliminary micro-sam2 models, updated `hvit_t_cells`, and `hvit_s` EM mitochondria and nuclei models. v1.9.0 (14 Nov) is "the last release of microSAM 1". v2.0.1 (19 Nov) fixed the pip install of SAM2. v2.0.2 (2 Dec) made model downloads more robust and added fp16 inference on Mac MPS. v1.9.1 (2 Dec) is a v1 maintenance release. The page shows no years; 2026 is inferred from the preprint date — [micro-sam releases](https://github.com/computational-cell-analytics/micro-sam/releases) [fetched]
- Licence: MIT, "Copyright (c) 2023 Computational Cell Analytics (Research Group of Prof. Dr. Constantin Pape)" — [LICENSE](https://raw.githubusercontent.com/computational-cell-analytics/micro-sam/master/LICENSE) [fetched]
- Install: `pip install micro_sam` (or with uv), or `mamba create -n micro-sam -c conda-forge "micro_sam>=2" python=3.12`, adding the PyTorch CUDA options for NVIDIA. Requires PyTorch ≥2.5 and Python ≥3.11 for v2. On Windows with an NVIDIA GPU, install a GPU PyTorch build first — [micro-sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]
- GitHub: about 819 stars, 1,753 commits. A napari plugin covers interactive and automatic 2D/3D segmentation, 2D+T tracking, object and pixel classification, and batch annotation — [README](https://github.com/computational-cell-analytics/micro-sam) [fetched]

**Model variants (v2)**
- Original SAM2 (`hvit_t`, `hvit_s`, `hvit_b`, `hvit_l`) supports interactive segmentation and AMG only. These models have no decoder, so they offer no AIS or APG — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]
- micro-sam2 light-microscopy models `hvit_{t,s,b,l}_cells` cover cells and nuclei in LM, plus EM neurites, in 2D and 3D. **`hvit_t_cells` is the default.** "Use `hvit_t_cells` for speed; `hvit_b_cells`/`hvit_l_cells` for accuracy, especially in automatic segmentation, at higher resource cost." EM models: `hvit_s_em_mito`, `hvit_s_em_nuclei` — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]
- SAM1 models remain under `micro_sam.v1`: `vit_t`, `vit_b`, `vit_l`, `vit_h`, plus `*_lm` (light-microscopy generalist), EM-organelle, medical and histopathology variants — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]

**Automatic (prompt-free) segmentation and tracking**
- AIS is the fastest automatic method. APG (Automatic Prompt Generation) is the most accurate in the authors' experiments. AMG is the original SAM grid-prompt method — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]
- APG (Archit & Pape, arXiv 2603.17845, MIDL 2026) thresholds μSAM's foreground and distance predictions, uses connected components as point prompts, runs SAM's decoder, and merges the masks with IoU-NMS. It needs no retraining — [arXiv 2603.17845](https://arxiv.org/html/2603.17845) [fetched]
- The Tracking Annotator supports **2D+t only**, not volumetric timeseries. Automatic tracking links segmented objects across frames using **Trackastra**. Exports: Cell Tracking Challenge format, GEFF, TrackMate XML — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]
- The preprint says automatic and interactive tracking are available in the tracking widget, with interactive tracking relying on SAM2's promptable video segmentation (2D+t only) — [bioRxiv μSAM2 (snippet)](https://www.biorxiv.org/content/10.64898/2026.11.12.766082v1.full.pdf)
- Interactive tracking: μSAM2 was best on most metrics against μSAM and SAM2, but SAM2 was better on tracking accuracy in some 2D settings — [bioRxiv μSAM2 full (snippet)](https://www.biorxiv.org/content/10.64898/2026.11.12.766082v1.full)
- The Trackastra citation is arXiv 2405.15700 — [README](https://github.com/computational-cell-analytics/micro-sam). Gallusser & Weigert, "Trackastra: Transformer-based cell tracking for live-cell microscopy", ECCV 2024 [prior knowledge] — [arXiv](https://arxiv.org/abs/2405.15700)
- The v2 GUI fine-tuning interface was removed. Training now uses the CLI (`micro_sam train`) or the Python API — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]

**Benchmarks vs Cellpose and others**
- μSAM2 preprint: μSAM2 was the best method in **6 of 8** automatic-segmentation evaluation categories. CellPose-SAM was better for in-distribution cell segmentation in fluorescence microscopy, and CellPose 3 was better for out-of-distribution nucleus segmentation. Exact numbers were not retrievable — [bioRxiv μSAM2 (snippet)](https://www.biorxiv.org/content/10.64898/2026.11.12.766082v1.full)
- See Q5 for the μSAM v1 AIS/APG numbers against CellPoseSAM (arXiv 2603.17845).

**Hardware**
- "GPU or Apple M-series Mac recommended, >8 GB RAM. On CPU, 2D interactive segmentation and the classifiers work, but 3D segmentation and automatic tracking are too slow for practical use. APG on volumes/timeseries needs a GPU." No VRAM figures are given — [docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html) [fetched]
- "micro_sam works best on a computer with a GPU … can run on CPU-only laptop but will be slow for 3D or large images" — [README](https://github.com/computational-cell-analytics/micro-sam) [fetched]

### Inferences
- For uPolar the natural μSAM2 path is per-frame AIS with `hvit_t_cells`, then Trackastra linking, then export to CTC format (which carries the parent-daughter lineage needed for division calls). This gives centroid, area, track ID and divisions in one tool. SAM2 video propagation is interactive (prompted), so it is not the batch default.
- The tiny Hiera backbone is on the order of 40M parameters for SAM2.1 tiny [prior knowledge]. Per-frame 2D inference on a 4 GB RTX 3050 is therefore plausible at fp16 or with tiling, but the docs give no confirmation. Benchmark it before committing.
- v2 is weeks old (v2.0.0 on 18 Nov 2026, several fix releases since), so pin versions. Keep `micro_sam.v1` with `vit_b_lm` as a fallback.

### Gaps
- Exact μSAM2 author list, per-dataset mSA numbers, runtimes and VRAM tables (bioRxiv blocked the fetch).
- Whether the preprint has been peer-reviewed (as of Dec 2026 it appears to be a preprint only).
- No yeast-in-trap or mother-machine evaluation of μSAM2 was found.

## Q2. Other SAM-based microscopy models (CellSAM, Cellpose-SAM, others)

### Takeaway
Cellpose-SAM (cpsam) is the strongest independently benchmarked generalist in 2026. CellSAM (Van Valen lab, now Nature Methods Dec 2025) trails on label-free data and does very poorly on LIVECell. Vanilla SAM, SAM2 and SAM3 without microscopy fine-tuning are weak at automatic cell segmentation.

### Cited Findings
- **Cellpose-SAM**: Pachitariu M., Rariden M., Stringer C. "Cellpose-SAM: superhuman generalization for cellular segmentation", bioRxiv 2025, doi:10.1101/2025.04.28.651001 — [README](https://github.com/MouseLand/cellpose) [fetched]; [bioRxiv](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf). It combines the Cellpose flow framework with pretrained SAM image-encoder weights and approaches the human-consensus bound on the Cellpose test set. It is robust to channel shuffling, cell size, shot noise, downsampling and blur — [Janelia summary](https://www.janelia.org/publication/cellpose-sam-superhuman-generalization-for-cellular-segmentation); search snippets of the preprint. Caveat: the "superhuman" claim is measured against inter-annotator agreement.
- The CPSAM checkpoint is a 1.23 GB PyTorch file with **304.6M parameters**. A community FP16 ONNX export is 588 MB (unofficial) — [HF cellpose-sam-onnx](https://huggingface.co/jax-image-tools/cellpose-sam-onnx) (search snippet)
- **CellSAM**: Israel U., Marks M., Dilip R., Li Q., Schwartz M., Pradhan E., Pao E., Li S., Pearson-Goulart A., Perona P., Gkioxari G., Barnowski R., Yue Y., Van Valen D. "CellSAM: a foundation model for cell segmentation", Nature Methods, published 2025-12-08, doi:10.1038/s41592-025-02879-w. Preprint: bioRxiv 10.1101/2023.11.17.567630 / arXiv 2311.11004. A detector (CellFinder) generates box prompts for SAM, so it is prompt-free. Web deployment: cellsam.deepcell.org — [PMC12695629](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC12695629/); [arXiv](https://arxiv.org/abs/2311.11004v1)
- An independent benchmark (arXiv 2412.01410, which predates Cellpose-SAM) found that CellSAM beat StarDist on some datasets but consistently underperformed Cellpose-cyto2 — [arXiv 2412.01410](https://arxiv.org/pdf/2412.01410.pdf) (search snippet)
- In the Archit & Pape benchmark, SAM2 was excluded because it "was inferior to SAM and produced no objects for several datasets". SAM3 prompted with "cell" scored 0.269 / 0.143 / 0.255 / 0.331 mean mSA (label-free cell / fluorescence cell / fluorescence nucleus / histopathology nucleus), was sensitive to the text prompt, and did not recognise "nucleus" — [arXiv 2603.17845](https://arxiv.org/html/2603.17845) [fetched]
- Related but distinct work: "Segment Anything for Cell Tracking" (arXiv 2509.09943) is a zero-shot 2D/3D tracking pipeline built on pretrained SAM2 and SAM-Med3D. It is not μSAM2 — [arXiv 2509.09943](https://arxiv.org/pdf/2509.09943); "Biomedical SAM 2" — [arXiv 2408.03286](https://arxiv.org/pdf/2408.03286)
- CellViT (Hörst et al., Medical Image Analysis 2024) is an H&E histopathology nucleus model with a SAM encoder [prior knowledge, not fetched]. It does not apply to live-cell or yeast imaging.

### Inferences
- CellSAM is a poor fit for phase-contrast mammalian time-lapse: it scored 0.098 mSA on LIVECell against 0.444 for CellPoseSAM (Q5).
- SAM-Med and other medical SAMs are not relevant to uPolar.

### Gaps
- CellSAM code and weights licence were not verified (DeepCell projects historically used a modified Apache 2.0 non-commercial licence, see Q6, but this was not confirmed for CellSAM).
- No official CPSAM VRAM figure was found.

## Q3. Cellpose 1/2/3/4 (Cellpose-SAM)

### Takeaway
Cellpose is the most mature option, installed with `pip install cellpose`. Cellpose 4 (v4.0.4, May 2025) introduced `cpsam`. v4.2.x (June 2026) added `cpsam_v2`, with fewer spurious masks in low contrast, and DINOv3-based `cpdino` models. Human-in-the-loop retraining (Cellpose 2) remains. The Cellpose 3 restoration (denoise) path is not available with cpsam. The licence is ambiguous: the repo sidebar says BSD-3 but a README badge says GPL v3, and the training data is CC-BY-NC. A 4 GB GPU is marginal for cpsam (≈6 GB is the quoted practical minimum). cyto3 is far lighter.

### Cited Findings
- Versions: v4.0.4 (21 May [2025]) introduced Cellpose-SAM (CP4), removed the `Cellpose` class in favour of `CellposeModel`, and removed `SizeModel`. **Denoise not available with CP4.** v4.0.5 (25 Jun) switched default weights to **bfloat16, about 50% smaller and about 40% faster, helping with out-of-memory errors** (`use_bfloat16=False` reverts this), and made diameter only a rescaling parameter that is often unnecessary. v4.0.8 (3 Dec) added a GPU device choice and batch input. v4.1.0 (25 Mar [2026]). **v4.2.1.1 (14 Jun [2026], latest)** added new Cellpose4 models, DINO models and GPU augmentations. The last Cellpose3 release is v3.1.1.2 — [cellpose releases](https://github.com/MouseLand/cellpose/releases) [fetched; years inferred]
- Models: `cpsam` (current general model), `cpsam_v2` ("fewer spurious masks in low-contrast regions"), `cpdino` and `cpdino-vitb` (DINOv3, which needs `pip install git+https://github.com/facebookresearch/dinov3`), and `cyto3`. Cellpose4+ weights download from Hugging Face — [README](https://github.com/MouseLand/cellpose) [fetched]
- Licence: the sidebar says **BSD-3-Clause** but the README badge says "GPL v3" (conflict). "All models are trained on data licensed under CC-BY-NC" — [README](https://github.com/MouseLand/cellpose) [fetched]
- Install: `python -m pip install cellpose` (or `cellpose[gui]`). Python 3.8+, with conda and Python 3.12 recommended. RAM ≥8 GB, 16–32 GB for large or 3D images. The README states no VRAM figure. A GPU PyTorch build is recommended. Prebuilt executables are CPU-only — [README](https://github.com/MouseLand/cellpose) [fetched]
- Papers [prior knowledge, DOIs not re-fetched]: Cellpose 1, Stringer C., Wang T., Michaelos M., Pachitariu M., Nature Methods 18, 100–106 (2021), [doi:10.1038/s41592-020-01018-x](https://doi.org/10.1038/s41592-020-01018-x). Cellpose 2.0 (human-in-the-loop), Pachitariu M. & Stringer C., Nature Methods 19, 1634–1641 (2022), [doi:10.1038/s41592-022-01663-4](https://doi.org/10.1038/s41592-022-01663-4). Cellpose3 restoration, Stringer C. & Pachitariu M., Nature Methods (2025), citation confirmed in the [README](https://github.com/MouseLand/cellpose); DOI [10.1038/s41592-025-02595-5](https://doi.org/10.1038/s41592-025-02595-5) is [prior knowledge].
- Human-in-the-loop training was introduced in Cellpose 2.0 and is available in the GUI `Models` menu. A Cellpose-SAM training notebook exists — [README](https://github.com/MouseLand/cellpose) [fetched]
- VRAM: the Vizgen post-processing docs quote **about 6 GB VRAM as a practical minimum for CellposeSAM**, depending on tile size. CPU is "supported but significantly slower" — [Vizgen CellposeSAM options](https://vizgen.github.io/vizgen-postprocessing/segmentation_options/cellposesam_segment.html) (search snippet). The CPSAM network "is much larger than previous versions and CPU execution is slow" — [cellpose issue #918](https://www.github.com/MouseLand/cellpose/issues/918) (search snippet). If out of memory, lower `batch_size` (CLI default 8) or tile large images. The official benchmarks use an RTX 4070S or A100; numbers are only in images — [Cellpose benchmark docs](https://cellpose.readthedocs.io/en/latest/benchmark.html) [fetched]

### Inferences
- On an RTX 3050 4 GB: cpsam at bf16 with `batch_size` 1–2 may run on typical 1–2 MP frames, but this is unverified. cyto3 (a small U-Net) will run comfortably and is also practical on CPU. A pipeline should probe VRAM and fall back from cpsam to cyto3, then to CPU.
- The CC-BY-NC training-data statement matters if uPolar is ever used commercially. Flag it in the docs.

### Gaps
- No measured cpsam peak VRAM or per-frame CPU timing for about 1k×1k images was found in a fetchable source.

## Q4. StarDist, Omnipose, Mesmer/DeepCell, classic methods, yeast and mother-machine tools

### Takeaway
StarDist is excellent for convex nuclei in fluorescence but poor for irregular cytoplasm and brightfield. Omnipose is the specialist for bacteria and elongated cells (mother machine). Mesmer is tissue-imaging-oriented with a non-commercial licence. Otsu or adaptive thresholding plus watershed (scikit-image) is the zero-dependency fallback for clean fluorescence and trap images.

### Cited Findings
- **StarDist** [prior knowledge]: Schmidt U., Weigert M., Broaddus C., Myers G. "Cell Detection with Star-convex Polygons", MICCAI 2018, [arXiv 1806.03535](https://arxiv.org/abs/1806.03535). Weigert M., Schmidt U., Haase R., Sugawara K., Myers G. "Star-convex Polyhedra for 3D Object Detection and Segmentation in Microscopy", WACV 2020, [arXiv 1908.03636](https://arxiv.org/abs/1908.03636). Repo [github.com/stardist/stardist](https://github.com/stardist/stardist), BSD-3-Clause, `pip install stardist` (TensorFlow backend). Pretrained `2D_versatile_fluo` and `2D_versatile_he`. The star-convex shape prior suits nuclei but fails for non-star-convex cell bodies. No brightfield or phase pretrained model exists.
- In the CellSAM-vs-StarDist independent comparison, CellSAM beat StarDist on some datasets — [arXiv 2412.01410](https://arxiv.org/pdf/2412.01410.pdf) (snippet)
- **Omnipose** [prior knowledge]: Cutler K.J., Stringer C., Lo T.W., Rappez L., Stroustrup N., Peterson S.B., Wiggins P.A., Mougous J.D. "Omnipose: a high-precision morphology-independent solution for bacterial cell segmentation", Nature Methods 19, 1438–1448 (2022), [doi:10.1038/s41592-022-01639-4](https://doi.org/10.1038/s41592-022-01639-4). Repo [github.com/kevinjohncutler/omnipose](https://github.com/kevinjohncutler/omnipose), `pip install omnipose`. It uses distance-field-based flows that handle elongated and branched cells, with phase and fluorescence bacterial models.
- On the OmniPose (phase and brightfield bacteria) test split: APG 0.651, CellPoseSAM 0.644, AIS 0.599, CellSAM 0.531 mSA. On DeepBacs: CellPoseSAM 0.612, APG 0.586, AIS 0.497 — [arXiv 2603.17845](https://arxiv.org/html/2603.17845) [fetched]
- **Mesmer / DeepCell** [prior knowledge]: Greenwald N.F. et al. "Whole-cell segmentation of tissue images with human-level performance using large-scale data annotation and deep learning", Nature Biotechnology 40, 555–565 (2022), [doi:10.1038/s41587-021-01094-0](https://doi.org/10.1038/s41587-021-01094-0). Repo [github.com/vanvalenlab/deepcell-tf](https://github.com/vanvalenlab/deepcell-tf). It targets multiplexed tissue imaging with nuclear and membrane channels. DeepCell uses a modified Apache 2.0 licence restricted to non-commercial use, and weights download needs a DeepCell access token. Verify the current terms.
- **Yeast**: on YeaZ (yeast, brightfield and phase): CellPoseSAM 0.873, CellSAM 0.853, APG 0.849, AIS 0.841, CellPose 3 0.817, SAM3 0.723, AMG 0.382 mSA — [arXiv 2603.17845](https://arxiv.org/html/2603.17845) [fetched]
- Specialist yeast and mother-machine tools [prior knowledge, not fetched]: YeaZ (Dietler et al., Nature Communications 2020, [doi:10.1038/s41467-020-19557-4](https://doi.org/10.1038/s41467-020-19557-4)); DeLTA for mother machine and agar pads (Lugagne et al., PLoS Comput Biol 2020; O'Connor et al., PLoS Comput Biol 2022 for DeLTA 2.0).
- **Classic** [prior knowledge]: scikit-image (`threshold_otsu`, `threshold_local`, `segmentation.watershed` with `peak_local_max` on a distance transform, and `regionprops` for centroid and area) is BSD-3 and CPU-only, with millisecond-to-second per-frame cost — [scikit-image docs](https://scikit-image.org/docs/stable/auto_examples/segmentation/plot_watershed.html)

### Inferences
- For mother-machine data, use Omnipose or cpsam with trench-crop preprocessing. Classic thresholding inside known trap ROIs is often adequate for fluorescence channels.
- For yeast in traps, cpsam and μSAM-APG are near-equal (0.87 vs 0.85 on YeaZ). Either is acceptable as default; offer the other as an alternative.

### Gaps
- Current Omnipose and DeepCell licence texts and last release dates were not verified this session.

## Q5. Benchmarks and challenges (NeurIPS 2022, LIVECell, CTC, 2024–2026 comparisons)

### Takeaway
The most relevant head-to-head is Archit & Pape 2026 (MIDL; 36 test splits; mSA). CellPoseSAM leads label-free (0.544) and fluorescence cells (0.363), with μSAM-APG essentially tied (0.541 / 0.344) and ahead on fluorescence nuclei (0.518 vs 0.483). The μSAM2 preprint claims μSAM2 is best in 6/8 categories, losing to Cellpose-SAM on in-distribution fluorescence cells. An independent April 2026 bioRxiv study finds Cellpose-SAM best on live-cell phase imaging.

### Cited Findings
- **Archit & Pape, "Revisiting foundation models for cell instance segmentation"**, arXiv 2603.17845, 18 Mar 2026, accepted at MIDL 2026. 36 test splits across label-free cell, fluorescence cell, fluorescence nucleus and histopathology nucleus. Metric: mSA over IoU 0.5–0.95. Time-lapse was evaluated per frame. Mean mSA by category (label-free cell / fluorescence cell / fluorescence nucleus / histopathology nucleus): CellPoseSAM 0.544/0.363/0.483/0.418; APG (μSAM) 0.541/0.344/0.518/0.398; AIS (μSAM) 0.480/0.347/0.513/0.390; CellPose 3 0.424/0.218/0.438/0.155; CellSAM 0.380/0.272/0.386/0.277; SAM3 0.269/0.143/0.255/0.331; AMG (SAM) 0.106/0.091/0.283/0.200. **LIVECell**: CellPoseSAM 0.444, APG 0.437, AIS 0.415, CellPose 3 0.414, SAM3 0.331, CellSAM 0.098. APG beat AIS on all 9 label-free datasets. Caveats: training-data overlap and subsampled test sets. Note that the authors are the μSAM developers — [arXiv 2603.17845](https://arxiv.org/html/2603.17845) [fetched]
- **μSAM2 preprint**: best in 6 of 8 categories. Losses: Cellpose-SAM (in-distribution fluorescence cells) and Cellpose 3 (out-of-distribution nuclei) — [bioRxiv μSAM2 (snippet)](https://www.biorxiv.org/content/10.64898/2026.11.12.766082v1.full)
- **"Foundation cell segmentation models performance on live microscopy and spatial-omics data"**, bioRxiv 10.64898/2026.04.18.719315 (April 2026). Compares Cellpose-SAM, µSAM, CellSAM and Cellpose cyto3, and finds Cellpose-SAM outperforms the others on live-cell phase imaging. Authors and numbers were not retrievable (429) — [bioRxiv (snippet)](https://www.biorxiv.org/content/10.64898/2026.04.18.719315v1.full)
- **NeurIPS 2022 Cell Segmentation Challenge** [prior knowledge]: Ma J., Xie R., Ayyadhury S., …, Wang B. "The multimodality cell segmentation challenge: toward universal solutions", Nature Methods 21, 1103–1113 (2024), [doi:10.1038/s41592-024-02233-6](https://doi.org/10.1038/s41592-024-02233-6). The winner was **MEDIAR** (Lee G., Kim S., Kim J., Yun S.-Y., [arXiv 2212.03465](https://arxiv.org/abs/2212.03465)), with F1 ≈0.90 on the tuning set (exact final figure unverified). Multi-modality: brightfield, phase, DIC, fluorescence.
- **LIVECell** [prior knowledge]: Edlund C. et al. "LIVECell—A large-scale dataset for label-free live cell segmentation", Nature Methods 18, 1038–1045 (2021), [doi:10.1038/s41592-021-01249-6](https://doi.org/10.1038/s41592-021-01249-6). About 1.6M annotated cells across 8 cell lines (including mouse and human lines), phase contrast, Incucyte time-lapse. It is the closest public match to uPolar's mammalian phase-contrast use case.
- **Cell Tracking Challenge** [prior knowledge]: Maška M. et al. "The Cell Tracking Challenge: 10 years of objective benchmarking", Nature Methods 20, 1010–1020 (2023), [doi:10.1038/s41592-023-01879-y](https://doi.org/10.1038/s41592-023-01879-y). SEG (Jaccard), DET and TRA metrics. Its CTC format is the one micro-sam exports ([docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)).

### Inferences
- **Recommendation for uPolar.** Default backend: **Cellpose 4 (`cpsam`/`cpsam_v2`)** for segmentation. It has the best independent evidence on phase-contrast, LIVECell and yeast, is mature, pip-installable, and simple to batch. Pair it with a tracker such as Trackastra, or reuse the μSAM2 tracking path.
- **μSAM2 (`hvit_t_cells` AIS + Trackastra)** is the first-class alternative. It is the user's requested option, MIT-licensed, the smallest backbone of the SAM-based options, and integrates segmentation, tracking and lineage export with CTC lineage. It should become the default if testing on uPolar data shows parity, since it is likely to fit 4 GB better than the 305M-parameter cpsam.
- **Fallbacks**: cyto3 (low-VRAM/CPU), Omnipose (mother machine), StarDist (nuclear fluorescence channel), scikit-image threshold+watershed (no-GPU, clean fluorescence/traps).
- All benchmark numbers come from developer-authored papers (μSAM team, Cellpose team). Weight independent studies such as bioRxiv 2026.04.18 higher.

### Gaps
- No independent benchmark yet compares μSAM2 (v2 models) with Cellpose-SAM `cpsam_v2` or `cpdino`, since both are too recent.
- No benchmark on the 4 GB RTX 3050 class of hardware was found for either model.
- MEDIAR's exact final F1 and the authors and numbers of bioRxiv 2026.04.18.719315 were not verified.
