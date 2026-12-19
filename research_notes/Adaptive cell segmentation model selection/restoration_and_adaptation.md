# Adapting deep-learning cell segmentation to low-quality / unusual microscopy: restoration, rescaling, test-time adaptation, few-shot fine-tuning, temporal priors

Scope: uPolar pipeline, micro_sam 2.0.2 (hvit_t_cells) + Cellpose-SAM (cellpose 4.2.1.1, cpsam_v2), RTX 3050 4 GB laptop. Inputs: mammalian time-lapse (BF/phase/DIC/fluo) and HYAA microfluidic traps with about 8 px budding yeast in 60x60 crops.
Researched 2026-12-18. Tags: [V] means verified against a fetched primary source or official docs this session. [UNVERIFIED] means drawn from background knowledge or search snippets only. Re-check these before citing.
Note: bioRxiv/Nature full texts returned HTTP 429/paywall redirects during this session, so some numbers come from PMC or official docs.

## 1. Image restoration before segmentation (Cellpose3, CARE, N2V/N2V2, Noise2Self, classic baselines)

### Takeaway
Cellpose3's restoration models are trained to maximise *segmentation* quality, not pixel fidelity. They are the most segmentation-relevant restoration option, but they **run only under Cellpose 3.x, not Cellpose 4/cpsam** (official docs). This confirms the prior note. Cellpose-SAM claims built-in robustness to noise, blur and downsampling, so restoration should be triggered only when a measurable quality deficit exists. Self-supervised denoisers (N2V, Noise2Self) improved segmentation on average but **reduced accuracy on some images**.

### Cited Findings
- [V] Cellpose3: Stringer C, Pachitariu M. "Cellpose3: one-click image restoration for improved cellular segmentation." *Nature Methods* 22(3):592–599, 2025. DOI 10.1038/s41592-025-02595-5; PMCID PMC11903308 — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)
- [V] Method: a restoration network is chained in front of a *frozen* pretrained Cellpose (cyto2) network and trained to minimise the Cellpose segmentation loss (flow MSE + BCE on cell probability). A perceptual loss on Cellpose activations is added. The perceptual loss does not itself improve segmentation but improves visual appearance. Pixel-reconstruction-only training "sometimes blurred cell boundaries and hurt segmentation" — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)
- [V] Benchmark degradations were calibrated to roughly halve segmentation performance (noise, blur, downsampling). Upsampling networks were trained on images decimated by factors 2–7 and tested at factors 2–6. The full table of AP@0.5 noisy vs restored vs clean is only in the figures (not extracted) — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)
- [V] Comparators: Noise2Void/Noise2Self denoised images were more accurate than noisy ones on average, but accuracy dropped on some images. A first Noise2Self attempt gave mean AP@0.5 = 0.435 on cellular images, and a U-net variant gave 0.511. The authors state Cellpose3 outperformed CARE, but the text gives no CARE numbers — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)
- [V] Hallucination: the authors found no quantitative evidence of hallucinated cells (false-positive rates were similar to the noisy images). They still warn that denoisers may "invent" features and recommend analysing raw images where possible. For 3D axial restoration, consecutive slices can disagree — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)
- [V] Speed: about 750 images/s (224x224) on an A100 and about 210 images/s on an A4000 — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)
- [V] **Compatibility: "Image restoration is only implemented in Cellpose3, not available in Cellpose-SAM."** The docs say to use it via `pip install cellpose==3.1.1.2` — [Cellpose docs: restore](https://cellpose.readthedocs.io/en/latest/restore.html)
- [V] Models: `denoise_`, `deblur_`, `upsample_` and `oneclick_` × {`cyto3`, `cyto2`, `nuclei`}. API: `denoise.DenoiseModel(model_type=...)`, `.eval(imgs, channels, diameter=...)`. `CellposeDenoiseModel` = restore + segment. `upsample_cyto3` rescales so objects reach diameter 30 (`upsample_nuclei`: 17), given the true diameter. Custom restoration models can be trained with `DenoiseModel.train` — [Cellpose docs: restore](https://cellpose.readthedocs.io/en/latest/restore.html)
- [V] Cellpose-SAM: Pachitariu M, Rariden M, Stringer C. "Cellpose-SAM: superhuman generalization for cellular segmentation." bioRxiv 2025, 10.1101/2025.04.28.651001 (preprint). The authors state they made it robust to channel shuffling, cell size, shot noise, downsampling, and isotropic/anisotropic blur. No numbers were extracted this session — [Janelia summary](https://www.janelia.org/publication/cellpose-sam-superhuman-generalization-for-cellular-segmentation); [bioRxiv PDF](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf)
- [V] Cellpose-SAM training data are CC-BY-NC licensed, which matters for commercial use — [search summary of bioRxiv/Janelia](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf)
- [V] N2V2 (Höck E et al., ECCV Workshops 2022, DOI 10.1007/978-3-031-25069-9_33, pp. 503–518) fixes N2V checkerboard artefacts using blur-pool layers, no first skip connection, and median-based masking. It trains about as fast as N2V and has the same limitation to pixel-wise independent noise. Checkerboard artefacts are most visible with salt-and-pepper noise or sCMOS hot pixels — [CAREamics N2V2 docs](https://careamics.github.io/0.1/algorithms/N2V2); [CAREamics N2V docs](https://careamics.github.io/0.1/algorithms/Noise2Void); [ECCVW record](https://mlanthology.org/eccvw/2022/hock2022eccvw-n2v2)
- [V] The legacy `n2v` (TensorFlow) package is being deprecated in favour of CAREamics (PyTorch). In n2v, N2V2 is 2D-only — [juglab/n2v](https://github.com/juglab/n2v)
- [UNVERIFIED] Noise2Void: Krull A, Buchholz T-O, Jug F, CVPR 2019 (arXiv 1811.10980). It is self-supervised from single noisy images and needs no clean targets. It does not remove structured/correlated noise (structN2V addresses that) — [juglab/n2v](https://github.com/juglab/n2v)
- [UNVERIFIED] CARE: Weigert M et al., "Content-aware image restoration," *Nature Methods* 15:1090–1097 (2018), DOI 10.1038/s41592-018-0216-7. It needs paired low/high-quality acquisitions, so it is not applicable to archival HYAA data without paired acquisitions — [doi.org](https://doi.org/10.1038/s41592-018-0216-7)
- [UNVERIFIED] Noise2Self: Batson J, Royer L, ICML 2019 (arXiv 1901.11365). It uses J-invariant self-supervision and has the same independence assumption as N2V — [arXiv](https://arxiv.org/abs/1901.11365)

### Inferences
- Running Cellpose3 restoration inside the CP4 environment is not possible. Options are: (a) a separate conda env with cellpose==3.1.1.2 used as a preprocessing step that writes restored TIFFs; (b) using restored images only to feed μSAM2/CP-SAM; (c) training a CAREamics N2V2 model per dataset. The CP3 restorer was optimised against cyto2/cyto3 features, *not* cpsam. Its gain for cpsam is untested and should be measured on uPolar data, not assumed.
- Cellpose3 upsampling models are relevant to the 8 px yeast case, since they are trained for 2–6× decimation. The training data are mammalian/cyto, so domain transfer to brightfield yeast in traps is unknown.
- The cost on a 4 GB GPU is small: the restoration net is a Cellpose-sized U-net (A4000 ran 210 img/s), so VRAM should be far below the CP-SAM 1.9 GB peak. This is inferred, not measured.
- Restoration-triggering logic should be data-driven, not a fixed threshold. One option is to compute segmentation-agreement metrics (CP-SAM vs μSAM2 IoU, flow-consistency error, temporal mask stability) with and without restoration, then choose the variant that maximises agreement and stability. The evidence that restoration *can* hurt individual images (N2V/N2S) argues for per-image/per-trap selection rather than blanket application.

### Gaps
- Quantitative AP gains of Cellpose3 restoration (per degradation type) were not extracted because the numbers are in the figures. No independent benchmark of CP3 restoration + cpsam was found.
- No measured downstream-segmentation numbers for CARE or BM3D/non-local means (classic baselines) were found this session. Standard baselines are `skimage.restoration.denoise_nl_means` and the `bm3d` PyPI package, both CPU-only.
- CAREamics VRAM for 2D N2V2 training on 4 GB was not verified. The U-net is small, so it is likely feasible with patch 64–128 and batch 16–32 [UNVERIFIED].

## 2. Tiny objects: rescaling / upsampling for about 8 px yeast

### Takeaway
Cellpose-SAM was trained on ROI diameters of **7.5–120 px (mean 30)**, so about 8 px yeast sit at the extreme lower edge of its training range. Upsampling the 60x60 crops 2–4× (to about 16–32 px diameter, i.e. 120–240 px crops) is the evidence-aligned move. For SAM-family encoders (16 px ViT patches / Hiera stem), an 8 px cell is smaller than one patch, which is a further argument for upsampling.

### Cited Findings
- [V] Cellpose-SAM `diameter` is optional. The model was trained on ROI diameters from 7.5 to 120 px (mean 30). Setting `diameter` larger than 30 downsamples the image (e.g. 90 → ×3 down). The docs give no advice on upsampling small objects — [Cellpose docs: settings](https://cellpose.readthedocs.io/en/latest/settings.html)
- [V] CP4 training does not resize images or ROIs by default, so test images should have "a similar diameter distribution as the training data" — [Cellpose docs: train](https://cellpose.readthedocs.io/en/latest/train.html)
- [V] Cellpose3 `upsample_cyto3` rescales objects to diameter 30 (`upsample_nuclei` to 17) using a learned super-resolution net (CP3 environment only) — [Cellpose docs: restore](https://cellpose.readthedocs.io/en/latest/restore.html)
- [V] μSAM inference tiling is used by default for images larger than 768 px (512x512 tiles, 128 px halo). The docs recommend a halo larger than half the maximum object radius — [micro_sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)
- [V] BABY (Birth Annotator for Budding Yeast): Pietsch JMJ, Muñoz AF, Adjavon DA, Farquhar I, Clark IBN, Swain PS. *eLife* 12:e79812 (2023). It uses a CNN that separates overlapping cells into size-specific output targets and assigns buds via bud-neck detection. Small buds overlapping mothers are the core difficulty. It was built for ALCATRAS microfluidic traps. Code: git.ecdf.ed.ac.uk/swain-lab/baby; data DOI 10.7488/ds/3427 — [eLife](https://elifesciences.org/articles/79812)
- [UNVERIFIED] YeaZ (Dietler N et al., *Nature Communications* 11:5723, 2020) and DetecDiv (Aspert T, Hentsch D, Charvin G, *BMC Biology* 2022) are trap/yeast-specific segmenters. DetecDiv was designed for microfluidic trap time-lapse. The same Charvin lab now has a SAM2-based "CellSam2" repo for segmentation and tracking with division handling — [github.com/gcharvin/CellSam2](https://github.com/gcharvin/CellSam2)
- [UNVERIFIED] SAM/μSAM ViT encoders use 16x16 px patches on a 1024 px input. A 60x60 crop resized to 1024 is effectively upsampled about 17× internally by SAM preprocessing, so μSAM may be less sensitive to the input-scale problem than Cellpose. SAM2/Hiera (hvit_t) uses a different stem (stride-4 patch embed) [UNVERIFIED].

### Inferences
- For the HYAA crops, upsampling factor is the variable to optimise, not a threshold. The adaptive rule is: estimate object diameter per trap (e.g. from a first CP-SAM pass, or the median of μSAM2 AIS mask sizes), then choose the scale factor s = 30 / d_est for Cellpose-SAM. Clip s to about 2–5. This matches the documented training-range mean.
- For μSAM2, test whether stitching multiple 60x60 crops into a mosaic (e.g. 8x8 traps = 480x480) and upsampling 2× improves AIS. That reduces per-crop overhead and keeps objects at more than one encoder patch. Evaluate before adopting.
- Bicubic interpolation versus learned super-resolution (CP3 `upsample_*`): no head-to-head for yeast was found. Interpolation is the safe default, with CP3 upsample as a candidate to benchmark.

### Gaps
- No primary evidence was found on the minimum object size in px for μSAM2/hvit_t AIS.
- BABY's pixel size and cell diameter in px were not extracted (bioRxiv returned 429).
- No study directly compares interpolation and super-resolution for segmentation of 5 µm yeast at low magnification.

## 3. Test-time adaptation (TTA) / source-free adaptation

### Takeaway
There is no dedicated microscopy TTA benchmark (entropy minimisation / BN adaptation) for SAM or Cellpose-SAM. The closest verified work is **SelfAdapt** (2025): label-free student-teacher self-training of Cellpose with label-free stopping. It gives about +22–30% relative AP@0.5 on base Cellpose models, but only marginal gains on already fine-tuned models. It needs 25k training iterations, so it is a per-dataset adaptation run, not per-image.

### Cited Findings
- [V] SelfAdapt: Reith FH, Franzen J, Palli DR, Rumberger JL, Kainmueller D. arXiv:2508.11411 (Aug 2025); ICCV 2025 Workshops (BIC). It is source-free UDA: the teacher (EMA, α=0.99) makes pseudo-labels averaged over flips/90° rotations, and the student trains on strongly augmented inputs (intensity, contrast, blur, noise). Uncertain pixels (above the 80th-percentile teacher std) are masked from the loss, and L2-SP regularisation keeps weights near pretrained — [arXiv](https://arxiv.org/html/2508.11411v1); [ICCVW PDF](https://openaccess.thecvf.com/content/ICCV2025W/BIC/papers/Reith_SelfAdapt_Unsupervised_Domain_Adaptation_of_Cell_Segmentation_Models_ICCVW_2025_paper.pdf)
- [V] SelfAdapt results (AP@0.5, oracle stopping) on base Cellpose: LIVECell 0.415→0.538; TissueNet cyto 0.324→0.395; TissueNet nuclei 0.603→0.760. Label-free stopping (embedding distance) reaches 0.503 on LIVECell. On fine-tuned Cellpose, the gain is small (LIVECell 0.695→0.704). Removing L2-SP drops TissueNet nuclei to 0.642 — [arXiv](https://arxiv.org/html/2508.11411v1)
- [V] SelfAdapt compute: 25,000 iterations, batch 8, AdamW, cosine LR. Hardware is not stated. Code: github.com/Kainmueller-Lab/self_adapt (Cellpose extension). Licence not stated on the paper page. Tested only on Cellpose cyto2/nuclei, *not* cpsam or SAM — [arXiv](https://arxiv.org/html/2508.11411v1)
- [V] Other related work: the few-shot adaptation of Zaveri et al. 2024 (arXiv 2402.17165) and CellTranspose (Keaton et al. 2022) need a few labelled target cells. CMTT-JTracker (*Briefings in Bioinformatics* 2024) is a "fully test-time adaptive" cell-tracking framework — [arXiv 2402.17165](https://arxiv.org/pdf/2402.17165); [Brief Bioinform](https://academic.oup.com/bib/article/25/6/bbae591/7902784)
- [UNVERIFIED] Generic TTA: TENT (entropy minimisation of BN affine parameters; Wang et al., ICLR 2021). Cellpose-SAM and μSAM2 are transformer encoders with LayerNorm, not BatchNorm, so classic BN-statistics adaptation does not directly apply; LayerNorm-parameter tuning is the analogue. The peft-sam study evaluated "LayerNorm tuning" as a PEFT method (supervised) — [peft-sam arXiv](https://arxiv.org/html/2502.00418v2)

### Inferences
- The lowest-cost "test-time adaptation" that is threshold-free is **test-time augmentation ensembling**: flips and 90° rotations averaged, as SelfAdapt's teacher does. Its pixel-wise std doubles as an uncertainty/quality map that can *drive* model selection and restoration triggers. Cost is about 4–8× inference time and no extra VRAM beyond batch.
- Full SelfAdapt-style adaptation on cpsam within 4 GB is plausible only with batch 1–2, small crops, and possibly frozen early encoder blocks (see Section 4). It is an untested port.
- The time-lapse structure of uPolar (391 frames × 104 traps) is ideal for self-training. Frames where CP-SAM, μSAM2, and the previous-frame-propagated mask all agree can serve as pseudo-labels for fine-tuning (consensus pseudo-labelling). This is an inference from the SelfAdapt design, not a published result for this setting.

### Gaps
- No published TTA/entropy-minimisation results for SAM, μSAM or Cellpose-SAM on microscopy were found.
- No VRAM numbers for SelfAdapt were found.

## 4. Few-shot / human-in-the-loop fine-tuning (Cellpose 2 HITL, micro_sam PEFT, CP-SAM fine-tuning, 4 GB feasibility)

### Takeaway
Cellpose 2 HITL needs about **100–200 corrected ROIs** to reach SOTA (500–1,000 ROIs without HITL). The μSAM PEFT study shows that **1 training image + 1 validation image** (≥5 objects each) already gives most of the benefit. Its VRAM numbers (about 35–52 GB for ViT-B at its default settings) imply that 4 GB fine-tuning requires aggressive reduction: batch 1, small patches, few objects, and a frozen/late-layer encoder. CPU "freeze encoder" is the authors' recommendation for limited hardware.

### Cited Findings
- [V] Cellpose 2.0: Pachitariu M, Stringer C. "Cellpose 2.0: how to train your own model." *Nature Methods* 19(12):1634–1641 (2022). DOI 10.1038/s41592-022-01663-4. Pretrained models can be fine-tuned with 500–1,000 user-annotated ROIs. HITL reduces this to **100–200 ROIs** while maintaining SOTA. An annotator produced SOTA models in **1–2 h per category** — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9718665); [Nature PDF](https://www.nature.com/articles/s41592-022-01663-4.pdf)
- [V] CP4/cpsam training defaults: start from cpsam (not a previous custom model), 100 epochs, batch 1, LR 1e-5, weight decay 0.1, `min_train_masks`=5. GUI `_seg.npy` files can serve as labels. No ROI-count recommendation or VRAM guidance is given — [Cellpose docs: train](https://cellpose.readthedocs.io/en/latest/train.html)
- [V] A community zebrafish cpsam fine-tune was trained on CPU-only nodes (Cellpose 4.1.1), which shows CPU fine-tuning of cpsam is feasible, though slow — [HF SDu90/zebrafish-cellpose-finetunes](https://huggingface.co/SDu90/zebrafish-cellpose-finetunes)
- [V] Cellpose 3 users reported CUDA OOM on 6 GB GPUs during *evaluation* on large images (issue #918). No cpsam-specific training OOM issue was found — [GitHub issue #918](https://www.github.com/MouseLand/cellpose/issues/918)
- [V] μSAM PEFT: Teuber C, Archit A, Pape C. "Parameter Efficient Fine-Tuning of Segment Anything Model for Biomedical Imaging." MIDL 2025 (PMLR), arXiv 2502.00418. Code: github.com/computational-cell-analytics/peft-sam. It evaluated freeze-encoder, LayerNorm, bias, attention, LoRA, QLoRA, AdaptFormer, SSF, FacT, and late variants — [arXiv](https://arxiv.org/html/2502.00418v2)
- [V] PEFT results: μSAM base AIS full FT 0.406 vs LoRA 0.390. LoRA was the best PEFT method, and full FT was the most consistent. PEFT did *not* beat full FT even on small data. QLoRA was poor on vanilla SAM but competitive on μSAM (AIS 0.334 vs LoRA 0.390), i.e. fine for small domain gaps — [arXiv](https://arxiv.org/html/2502.00418v2)
- [V] VRAM (ViT-B, LIVECell, allocated): full FT 52.1 GB; late FT 45.1 GB; late LoRA 43.6 GB; freeze encoder 35.5 GB; LoRA/QLoRA about 51 GB (**LoRA saves almost no memory**). Unfreezing only the last block saves about 5 GB versus full FT. Late PEFT on 50% of the blocks was the best memory/quality trade-off. Iteration time on ViT-B was 1.44 s (full) versus 1.24 s (frozen encoder) — [arXiv](https://arxiv.org/html/2502.00418v2)
- [V] Minimum data: the "resource-efficient" recipe uses **1 annotated training image + 1 validation image**, 5 objects each. On MitoLab, using all training images beat single-image training by only 6% (full FT) and 2% (LoRA) — [arXiv](https://arxiv.org/html/2502.00418v2)
- [V] Recommendations: on CPU, freeze the encoder; on a consumer GPU, use late fine-tuning; on a server GPU, use full FT — [arXiv](https://arxiv.org/html/2502.00418v2)
- [V] micro_sam 2.x fine-tuning: modes `interactive` / `automatic` / `joint` / `semantic`. You can start from μSAM2 models such as `hvit_t_cells`. CLI: `micro_sam train -i images/ --image_key '*.tif' -l labels/ --label_key '*.tif' --mode joint`. Python: `default_sam2_loader` + `train_joint_sam2`, example `patch_shape=(512,512)`, `batch_size=1`. AIS/APG need dense labels. Memory is driven by `max_num_objects`, batch size, patch shape and model size. The FAQ says "most consumer GPUs" can fine-tune, and `--max_num_objects` is the biggest lever. Annotations made in the napari annotators can be used directly for fine-tuning. Export uses `export_sam2_model` (BioImage.IO) — [micro_sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)
- [V] CellSeg1 (arXiv 2412.01410) claims robust cell segmentation from a single training image by fine-tuning SAM with LoRA — [arXiv](https://arxiv.org/html/2412.01410v1)

### Inferences
- The 35–52 GB figures are for the paper's training defaults (ViT-B, large patches, many objects/prompts per image), not a floor. hvit_t (tiny Hiera) with patch 256, batch 1, `max_num_objects` about 5–10 and the encoder partially frozen is the most plausible 4 GB configuration. It **must be measured**. If it OOMs, train on CPU with the encoder frozen (the authors' recommendation) or use a free/cheap cloud GPU for one-off fine-tunes.
- For CP-SAM, fine-tuning on 4 GB is also unverified. The CP-SAM inference peak is already 1.9 GB, and training stores activations plus AdamW states for about 300M params (ViT-L-sized SAM encoder) [UNVERIFIED param count]. That likely exceeds 4 GB, so CPU or cloud is the realistic route.
- Data budget for HYAA: per the Cellpose 2 numbers, 100–200 corrected yeast ROIs. With about 1–4 cells per trap, that is about 50–100 trap-frames of corrections in the napari annotator or the Cellpose GUI. Choose frames by disagreement or uncertainty (active learning) rather than at random.

### Gaps
- No published VRAM measurement for μSAM2 (hvit_t) or cpsam fine-tuning on ≤4 GB GPUs.
- The peft-sam study is for μSAM v1 (SAM ViT). Applicability to μSAM2/Hiera is not reported.

## 5. Temporal priors: previous-frame masks as prompts / SAM2 video propagation

### Takeaway
SAM2's memory-attention video propagation is the natural mechanism for using frame t-1 masks to stabilise frame t. A zero-shot SAM2-based cell tracker (RWTH Aachen, 2025) and the Charvin lab's CellSam2 show this is viable for cells. No VRAM figures were verified for microscopy use on 4 GB.

### Cited Findings
- [V] Zero-shot cell tracking with SAM2 (RWTH Aachen; arXiv 2509.09943, Sept 2025): an unsupervised tracker built on SAM2 for 2D and large 3D time-lapse without fine-tuning (SAM-Med3D added for large 3D). It criticises the original μSAM approach of projecting 2D masks onto adjacent slices/frames as limiting accuracy — [arXiv](https://arxiv.org/html/2509.09943v1)
- [V] CellSam2: a SAM2 adaptation for cell segmentation and tracking, handling division, CTC data format (code repo, no paper) — [GitHub gcharvin/CellSam2](https://github.com/gcharvin/CellSam2)
- [V] Original μSAM: Archit A et al., *Nature Methods* 2025, "Segment Anything for Microscopy." Segmentation and tracking in multidimensional data. Tracking in v1 works by projecting masks across frames — [PMC11903314](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903314)
- [UNVERIFIED] micro_sam 2.x (μSAM2) builds on SAM2/Hiera and exposes video/volumetric propagation in its annotator tools. Its tracking annotator is inference/annotation-only, not used for training — [micro_sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)

### Inferences
- Cost is lower than the APG tiling: SAM2 video propagation keeps a memory bank of a few past frames' features. For 60x60 trap crops, batching traps is the main cost driver. Expected VRAM is ≤ AIS peak (about 1.5 GB) plus the memory bank [UNVERIFIED, must measure].
- Threshold-free use: treat the propagated mask as a third "voter" alongside CP-SAM and μSAM2 AIS. Per-object IoU agreement among the three gives a quality score without fixed intensity thresholds. Low agreement flags frames for restoration, upsampling, or human correction. High-agreement frames become pseudo-labels for self-training (Sections 3–4).
- Risk: propagation drifts after division or bud emergence (BABY notes small buds overlapping mothers are hardest). Re-initialise from fresh AIS each N frames or whenever new objects appear.

### Gaps
- No quantitative accuracy/VRAM numbers for SAM2 propagation on yeast traps or mammalian time-lapse were extracted. The arXiv 2509.09943 metrics were not fetched.
- Whether micro_sam 2.0.2 exposes a programmatic (non-GUI) video-propagation API was not confirmed this session.
