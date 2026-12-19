# Let self-consistency, not thresholds, choose segmenters

uPolar should not pick its segmentation model with a fixed quality-tier rule. It should run a **probe → score → select → monitor** loop on every movie. Cheap image descriptors (modality, focus, noise, illumination, object scale, density, per-frame drift) are measured automatically. They do not trigger anything at fixed values. They only order and prune a set of candidate configurations: μSAM2 `hvit_t_cells` AIS, Cellpose-SAM `cpsam_v2`, μSAM2 APG where memory allows, each at several rescale factors, optionally behind a learned restoration step. The final choice comes from the one label-free model-ranking signal validated on cells: **perturbation consistency** (CMR). Each model is run on a frame and on noise-perturbed copies of it, and the stability of its output is scored. Across 8 cell-segmentation models this reached **Spearman ρ 0.83 with true mAP**, while ensemble consensus reached only **ρ 0.16** ([Talks et al.](https://arxiv.org/html/2503.00450)). Consistency is multiplied by a soft plausibility guard, because empty or all-foreground output is trivially "consistent". For movies it is combined with a temporal-consistency score. All cut-offs come from the movie's own distribution, from cross-candidate comparisons or from bootstrap intervals, never from hand-set constants. Segmentation itself stays entirely deep-learning: no intensity thresholding. The whole loop fits on the RTX 3050. Models run one at a time, with peaks of 1.5 GB (AIS), 1.9 GB (Cellpose-SAM) and 3.2 GB (tiled APG). Probing costs about 2–5 minutes per mammalian movie and about 6 minutes per yeast chip, against 8–20 minutes (mammalian) or roughly 1–2 hours (104-trap chip) for the full run. The main caveat is that **the composite score is a reasoned design, not a published method.** CMR has not been tested on 8 px yeast or on time-lapse data. The first deliverable is therefore a validation showing that the selector's ranking tracks true accuracy on annotated movies, and that its choice beats every fixed default.

## Measure quality as features, because no single metric has a meaningful cut-off

The literature has a clear reason to drop fixed quality tiers. Classical blur scores are **relative**. The best general-purpose one, the power-spectrum log-log slope (PLLS), "requires a user-selected threshold, making it difficult to interpret the absolute value of the metric on any given image" ([Yang et al. 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029)). Large-screen QC moved from per-metric thresholds to **a classifier trained on many QC features** for the same reason ([Bray et al., Broad](https://pubs.broadinstitute.org/bray_methodsmolbiol_2016)). A 2025 preprint also warns that generic image-quality metrics "fail to accurately represent biological information in fluorescence microscopy" ([bioRxiv 2025.08.05.668508](https://www.biorxiv.org/content/10.1101/2025.08.05.668508.full.pdf)). A low quality score therefore does not mean a model will segment badly. The design below treats every descriptor as a **feature**, used in three ways. Descriptors set a prior order over candidates. They scale the perturbations used for scoring. They detect drift that warrants re-selection. None of them decides the model on its own.

| Characteristic | Recommended measurement | Evidence | Role in the selector |
|---|---|---|---|
| Modality (fluo/BF/phase/DIC) | File metadata first (OME-XML, channel names). Check with a k-NN over encoder embeddings or low-level features (histogram skew, halo/edge polarity, gradient anisotropy, spectrum asymmetry), trained on a few labelled movies per modality | No packaged modality classifier exists. NeurIPS 2022 winners routed on unsupervised clusters (MEDIAR, K-means into 40 latent modalities) or a ResNet18 on channel count, HSV and cell area (T2) ([MEDIAR](https://arxiv.org/abs/2212.03465v1); [Ma et al.](https://arxiv.org/html/2308.05864v2)) | Chooses which focus metric to use. Orders candidates. Never excludes one |
| Focus / blur | Fluorescence: Google focus CNN (11 absolute defocus levels per 84 px patch, with certainty). Label-free: normalized variance and PLLS as robust z-scores against the movie's own median | CNN: 95% of images within one defocus level; in/out-of-focus F 0.89 vs 0.84 for PLLS; **fluorescence only**. Normalized variance ranks best for BF/phase/DIC (Sun 2004) ([Yang 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029); [CellProfiler](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)) | Drift detection. Prior for restoration candidates |
| Noise / SNR | Poisson–Gaussian fit σ²(x) = a·x + b from a single frame | Physically correct for microscopy, estimable from one image ([Foi et al. 2008](https://dblp.org/rec/journals/tip/FoiTKE08)) | **Sets the perturbation scale for CMR scoring.** Drift feature |
| Illumination | Coefficient of variation of a large-scale smooth background | Uneven illumination is a standard QC target ([Bray 2012](https://pmc.ncbi.nlm.nih.gov/articles/PMC3593271)) | Feature. Prior for flat-field variant |
| Contrast / saturation | PercentMaximal / PercentMinimal, robust intensity spread | CellProfiler QC ([manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)) | Down-weights clipped frames in drift statistics |
| Object diameter | Pilot pass with the cheapest model (μSAM2 AIS). Median equivalent diameter of its masks, then one refinement pass at the implied scale | Cellpose 1–3 SizeModel logic: style regression then median mask diameter ([Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html)) | Centres the scale grid of candidates |
| Density | Objects per area and fraction of touching masks from the pilot pass | Inference from the notes; no benchmark | Feature. Tile and halo sizing |
| Per-frame drift | Per-frame descriptor vector, robust distance to the current segment's distribution, exponential fit for bleaching | No dedicated 2020–2026 paper. CellProfiler flags outliers per image ([manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)) | Re-selection trigger and bad-frame flag |

### Focus, noise and illumination: use within-movie z-scores, not absolute values

**Focus** needs two tools because the validated absolute measure covers only one modality. The Google model was trained on 384 in-focus Hoechst images, synthetically defocused, and needs no manual labels. It runs at about 1.1 s per 2048² image on one CPU thread. Its per-patch certainty lets the system abstain when it is unsure. It was never evaluated on brightfield, which the paper lists as future work ([Yang et al. 2018](https://pmc.ncbi.nlm.nih.gov/articles/PMC5853029)). For label-free movies, CellProfiler's normalized-variance FocusScore is the "best-ranking algorithm for brightfield, phase contrast, and DIC" ([CellProfiler manual](https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html)). It "assumes constant overall intensity and object count", however, so it is distorted by photobleaching and proliferation, which time-lapse always has. PLLS and LocalFocusScore are the better per-frame drift signals. Bray et al. found PLLS best on human-rated images ([Bray 2012](https://pmc.ncbi.nlm.nih.gov/articles/PMC3593271)). Expressing both as robust z-scores against the movie's own median turns them into drift detectors without any absolute cut-off.

**Noise** is where the design gets its most useful descriptor. A Foi-style Poisson–Gaussian fit gives a per-pixel noise standard deviation as a function of intensity, from one frame ([Foi et al. 2008](https://dblp.org/rec/journals/tip/FoiTKE08)). That function is used again in scoring. The perturbation added to probe frames is a **second draw of the image's own noise**. The consistency score then asks a physically meaningful question: would another exposure of the same scene give the same masks? This makes the score adapt to image quality automatically. A noisy movie is perturbed more, and a model that is brittle to that noise loses rank. No noise threshold is involved. Microscopy-specific no-reference IQA such as µDeepIQA, which produces global and patch-wise quality maps, is promising but recent and not independently validated ([Corbetta & Bocklitz 2025](https://arxiv.org/abs/2510.04859)). It is best treated as an optional extra feature.

### Object scale decides more than modality for these two use cases

Scale matters most for uPolar because the yeast case sits at the edge of what the models were trained on. Cellpose-SAM was trained on ROI diameters of **7.5–120 px with a mean of 30 px**, and its `diameter` argument mainly controls resampling ([Cellpose models docs](https://cellpose.readthedocs.io/en/latest/models.html)). Cellpose 4 training does not resize images, so test images should have "a similar diameter distribution as the training data" ([Cellpose train docs](https://cellpose.readthedocs.io/en/latest/train.html)). HYAA yeast are about **8 px across** in 60×60 trap crops. That is at the very bottom of the range, and no benchmark of μSAM2 against object size exists. Scale should therefore be estimated, not assumed. The pipeline already rescales internally (`segment.upsample`), so it applies the same explicit factor to both backends rather than relying on each model's own diameter handling. The estimate follows the Cellpose SizeModel logic. The cheap pilot model segments a few frames, the median mask diameter d̂ is taken, and the scale grid is centred on s = 30/d̂ ([Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html)). Cellpose-SAM returns a zero style vector, so the older style-regression route is not available with `cpsam_v2` ([Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html)). The scale estimate is not a rule either. It only fixes the centre of a small grid of scale candidates, and the scorer picks among them.

Modality matters less than it once did. μSAM concluded that "a single model that consistently improves across microscopy modalities is not feasible" with the SAM architecture, which is why it ships domain-specific models ([Archit et al. 2025](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903314)). Cellpose-SAM, by contrast, was trained to be robust to "channel order, cell size, shot noise, downsampling, and isotropic and anisotropic blur" ([Pachitariu et al. 2025](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf)). For uPolar both candidates are generalists and both are tried. Modality mainly decides which focus metric is valid and which candidates are probed first when time is short.

## Rank candidates by perturbation consistency, guarded against collapse

Ranking models without ground truth has one validated method for cells and several weaker or unvalidated ones. The selector should build on the validated signal and treat the rest as secondary.

| Signal | Best evidence | Status for uPolar |
|---|---|---|
| **Perturbation consistency (CMR-ARS)** | Cells, 8 models: Kendall τ 0.69, Spearman ρ 0.83, Pearson 0.90 vs mAP (Gaussian noise); dropout gave the same. Reproduced the true ranking of μSAM ViT-T/B/L and Cellpose-SAM on Covid-IF ([Talks et al.](https://arxiv.org/html/2503.00450)) | **Validated on cells.** Untested on time-lapse and on 8 px yeast |
| Ensemble / inter-model consensus (SEG) | ρ 0.16 on cells in CMR's comparison. Correct ranking on 5 TMA cores, but no coefficient reported ([Talks et al.](https://arxiv.org/html/2503.00450); [SEG](https://pmc.ncbi.nlm.nih.gov/articles/PMC9980141/)) | Validated as **weak**. Do not use as primary |
| Reverse classification accuracy | r ≈ 0.96 vs Dice on multi-organ MRI. Needs a labelled reference set; slow ([Valindria et al. 2017](https://ar5iv.labs.arxiv.org/html/1702.03407)) | Not on cells; impractical |
| Learned QC networks (EvanySeg, Bayesian QuickNAT) | Strong Dice correlation, ViT best (EvanySeg); 0.71–0.91 (QuickNAT); medical images ([EvanySeg](https://arxiv.org/html/2409.14874v2); [QuickNAT](https://arxiv.org/pdf/1811.09800)) | Not on cells; need training data |
| Feature-based learned ranker | Spearman 0.41 on cryo-ET (plain geometric mean of features: 0.67); about −0.12 on placenta ([MLM hackathon](https://github.com/Blue0318/mlm3-1.8)) | Weak; within-image ranking only |
| Flip/rotation TTA agreement | Improves accuracy, mainly at borders ([Moshkov et al. 2020](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7081314/)); TTA gives useful aleatoric uncertainty in medical images ([Wang et al. 2019](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6783308/)) | **Not validated** as a ranking signal for cells |
| Model-internal confidence (SAM predicted IoU, Cellpose flow error) | Used as per-mask filters only ([Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html); [Archit & Pape](https://arxiv.org/html/2603.17845)) | **No evidence** of correlation with image-level AP |
| Temporal consistency | Used for label-free QC and hypothesis selection ([MorphoNet 2.0](https://elifesciences.org/reviewed-preprints/106227v2); [ISBI 2023](https://hal.archives-ouvertes.fr/hal-03923509v1); [Ultrack](https://www.biorxiv.org/content/10.1101/2024.09.02.610652.full.pdf)) | Plausible; **unquantified** against 2D AP |
| Style-vector routing | +0.01–0.06 AP over the generalist; no gain on nuclei ([Cellpose 2.0](https://pmc.ncbi.nlm.nih.gov/articles/PMC9718665)) | Validated small gain; unavailable for cpsam |
| Modality classifier → specialist | T2 median F1 84.5% vs 89.7% for the unrouted winner; 75.0% vs 86.8% on DIC ([Ma et al.](https://arxiv.org/html/2308.05864v2)) | Works, but did not beat a strong generalist |

### Why consistency, and why consensus fails

CMR perturbs each test image with additive Gaussian noise or test-time dropout. Gamma, brightness and contrast perturbations gave similar results. It then scores a foreground-restricted Adapted Rand Score between perturbed and unperturbed predictions. The per-image score is the mean over perturbations, and the dataset score is the median over images. It needs only predictions, so it treats μSAM2 and Cellpose-SAM as black boxes. The authors report that about **two extra inference passes per image** suffice ([Talks et al.](https://arxiv.org/html/2503.00450)). The contrast with consensus is instructive. Pooling models' votes sounds safer, but models that share an encoder lineage (both candidates here are SAM-derived) can share errors and agree on them. That is the most likely reason SEG-style consensus ranked cell models so poorly. Inter-model agreement therefore has a narrow role in the design below. It feeds the plausibility guard, where it only catches outliers, and never the ranking itself.

CMR has failure modes that the design must handle explicitly. **Mode collapse**, meaning all-background or all-foreground output, gives falsely high consistency. A generalist can segment the wrong thing, such as PDMS trap walls or debris, and do so stably. And the score tracks overlap metrics better than boundary metrics ([Talks et al.](https://arxiv.org/html/2503.00450)). A related trap is a **consistent-but-wrong** model. Merging touching yeast cells is a systematic error that noise does not disturb. Conservative settings that emit fewer, larger objects can also look stable. Three countermeasures follow. A plausibility guard compares each candidate's object count, foreground fraction and median area against the other candidates on the same frame, using robust z-scores. A logical collapse test (empty output, or a single object spanning the frame) zeroes the guard. And a temporal score penalises candidates whose objects do not persist between frames. RCA's medical evidence that overlap quality is estimable but distance quality is not (HD r 0.19) also suggests that QC should report overlap-type confidence only ([Valindria et al. 2017](https://ar5iv.labs.arxiv.org/html/1702.03407)).

### Select one configuration, do not average masks

The benchmarks narrow the candidate set and argue against mask fusion. In the MIDL 2026 comparison, Cellpose-SAM and μSAM APG are consistently in the top three. They scored mSA 0.544 and 0.541 on label-free cells, 0.363 and 0.344 on fluorescence cells, and 0.483 and 0.518 on fluorescence nuclei, with AIS close behind on fluorescence. Vanilla SAM2 automatic mask generation "segmented nothing" on several datasets ([Archit & Pape 2026](https://arxiv.org/html/2603.17845)). No top-three NeurIPS 2022 team used a model ensemble. The challenge discouraged large ensembles on efficiency grounds ([Ma et al.](https://arxiv.org/html/2308.05864v2)). CellSAM-style detector→SAM prompting scored lowest of the four foundation methods (mSA 0.27–0.39) ([Archit & Pape 2026](https://arxiv.org/html/2603.17845)). No evidence was found that weighted mask fusion helps cell instance segmentation. The adaptive decision is therefore mainly about **settings, scale and failure cases**, not about mixing models. The selector keeps one winner per movie segment. Per-object agreement with the runner-up is used for flags, not for fusion.

## Restore, rescale, adapt and fine-tune only as scored candidates

The same rule applies to every corrective step: **add it as a candidate and let the scorer decide.** Do not trigger it at a quality cut-off. The evidence behind this is that corrective steps help on average but hurt individual images.

### Restoration is a candidate in its own environment, never a blanket step

Cellpose3's denoise, deblur, upsample and one-click models are the most segmentation-relevant restorers. Each was trained in front of a frozen Cellpose network to minimise the *segmentation* loss, not pixel error. Pixel-only training "sometimes blurred cell boundaries and hurt segmentation" ([Stringer & Pachitariu 2025](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)). Three facts limit their use here. First, **restoration is "only implemented in Cellpose3, not available in Cellpose-SAM"**. It needs `cellpose==3.1.1.2` in a separate environment that writes restored frames ([Cellpose restore docs](https://cellpose.readthedocs.io/en/latest/restore.html)). Second, the restorers were optimised against cyto2/cyto3 features, so their benefit for `cpsam_v2` or μSAM2 is untested. Cellpose-SAM was itself trained with noise and blur augmentation, so the benefit may be small ([Pachitariu et al. 2025](https://www.biorxiv.org/content/10.1101/2025.04.28.651001.full.pdf)). Third, self-supervised denoisers (Noise2Void, Noise2Self) improved mean accuracy but **reduced it on some images** ([Stringer & Pachitariu 2025](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)). The authors found no quantitative evidence of hallucinated cells, but they still recommend analysing raw images where possible. Restored frames therefore feed segmentation only. Exported intensities and features always come from raw frames.

CARE needs paired low- and high-quality acquisitions, which archival HYAA data lack ([Weigert et al. 2018](https://doi.org/10.1038/s41592-018-0216-7)). N2V2 removes Noise2Void's checkerboard artefacts and can be trained per dataset through CAREamics. It shares N2V's assumption of pixel-independent noise ([Höck et al. 2022](https://careamics.github.io/0.1/algorithms/N2V2)). It is a reasonable second restoration candidate for sCMOS fluorescence. The scorer must also handle one subtlety. The restored image is perturbed *before* restoration, so the restorer and the segmenter are scored as one pipeline. Otherwise a denoiser would inflate consistency simply by removing the noise that was injected.

### Rescaling for 8 px yeast is a search over factors

For trap crops, upsampling is the highest-leverage setting. Upsampling 2–4× puts 8 px cells at 16–32 px, inside Cellpose-SAM's trained range and near its 30 px mean ([Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html)). The current yeast preset hard-codes `upsample: 4`. The adaptive module replaces that with a grid {2, 3, 4} ∪ {round(30/d̂)}, scored by consistency. Interpolation is the default. Cellpose3's learned `upsample_cyto3`, trained on 2–7× decimation, is one optional candidate. Its training data are mammalian, so its transfer to brightfield yeast is unknown ([Cellpose restore docs](https://cellpose.readthedocs.io/en/latest/restore.html)). Trap crops are batched into mosaics for GPU efficiency. The Phase 0 benchmark already ran a 960² mosaic of sixteen ×4 crops in **1.21 s (AIS) and 2.98 s (Cellpose-SAM)**.

### Test-time adaptation: cheap augmentation now, self-training per dataset later

No microscopy benchmark of entropy-minimisation or normalisation-layer test-time adaptation exists for SAM-family models. Both candidates use LayerNorm transformers, so classic BatchNorm-statistics adaptation does not transfer directly. The closest validated method is **SelfAdapt**. It is label-free teacher–student self-training of Cellpose. The teacher averages flips and 90° rotations, and pixels with high teacher variance are masked out of the loss. It raised base-Cellpose AP@0.5 on LIVECell from **0.415 to 0.538**, and to 0.503 with label-free stopping. Gains on an already fine-tuned model were marginal (0.695 → 0.704). It ran for **25,000 iterations** and has been tested only on cyto2/nuclei ([Reith et al. 2025](https://arxiv.org/html/2508.11411v1)). That makes it a per-dataset adaptation job, not a per-image step. For uPolar the practical test-time element is flip/rotation augmentation. Its pixel-wise variance is an uncertainty map. It can be offered as an extra candidate variant ("model + 4-way TTA"), and its value is measured by the same scorer.

### Fine-tuning within 4 GB: μSAM2 late layers on GPU, Cellpose-SAM on CPU or cloud

The data requirements are small. Cellpose 2.0 reached state-of-the-art accuracy with **100–200 human-corrected ROIs**, about 1–2 hours per image category ([Pachitariu & Stringer 2022](https://pmc.ncbi.nlm.nih.gov/articles/PMC9718665)). μSAM's PEFT study found that **one training image plus one validation image** (5+ objects each) captures most of the benefit. LoRA did not beat full fine-tuning, and LoRA saves almost no memory. With ViT-B at default settings, memory was 52 GB for full fine-tuning and 35.5 GB with a frozen encoder. The authors recommend a frozen encoder on CPU and late-layer fine-tuning on consumer GPUs ([Teuber et al. 2025](https://arxiv.org/html/2502.00418v2)). micro_sam 2.x can fine-tune from `hvit_t_cells`. `max_num_objects`, patch shape and batch size are the main memory levers ([micro_sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)). The plausible 4 GB recipe is the tiny Hiera model, 256² patches, batch 1, `max_num_objects` 5–10 and a frozen or late-only encoder. **It must be measured.** Cellpose-SAM training defaults are batch 1, LR 1e-5 and 100 epochs ([Cellpose train docs](https://cellpose.readthedocs.io/en/latest/train.html)). Its 305M-parameter encoder already peaks at 1.9 GB in inference, so it will almost certainly not train in 4 GB. A community CPU-only cpsam fine-tune shows that the slow route works ([HF zebrafish fine-tunes](https://huggingface.co/SDu90/zebrafish-cellpose-finetunes)).

Fine-tuning should be proposed, not run automatically. The trigger is data-derived: the movie's best achievable score falls in the lower tail of the score library built from previously processed movies. Frames for annotation are chosen where candidates and per-object stability disagree most. Consensus frames (high stability and temporal agreement) can seed pseudo-labels, following the SelfAdapt design. That is an inference, not a published result for this setting.

## The adaptive segmentation module: components and exact algorithm

### Components

The module sits between `roi` and `features` in the existing package and replaces the single `make_segmenter(cfg)` call. It has seven parts. `quality.py` holds the descriptors: Poisson–Gaussian noise fit, PLLS / normalized variance / Google focus CNN, background CV, saturation, embedding-based modality check, and per-frame drift. `candidates.py` builds a candidate list of (backend, mode, scale, restoration, TTA) tuples, plus the existing `Segmenter` classes extended with rescale and restore wrappers. `scoring.py` computes consistency, guard and temporal scores. `selector.py` handles probe sampling, ranking, bootstrap tie-breaking and the re-selection monitor. `objqc.py` computes per-object stability, which fills the existing `seg_score` column. `adapt.py` holds the Cellpose3 / N2V2 subprocess bridge and the fine-tune proposal. A `library` (JSON/Parquet) stores each processed movie's descriptors and scores, to serve as a k-NN prior and as the reference distribution for data-derived cut-offs. Each deep-learning model is loaded, used, deleted and followed by `torch.cuda.empty_cache()`. **Two models are never resident at once.**

### Algorithm

```
INPUT  movie I[1..T] (per ROI or trap mosaic), preset ∈ {mammalian, yeast}, time budget B
0  Descriptors (CPU, all frames, subsampled pixels):
     d_t = [PLLS_z, NV_z or focusCNN, log σ̂_PG, median_I, bgCV, %max]   per frame
     modality = metadata ∨ kNN(embedding, labelled library)
     (a_t, b_t) = Poisson–Gaussian fit per probe frame
1  Probe selection:
     K probe frames = k-medoids on {d_t} (K=8 mammalian; yeast: 8 frames × 2 mosaics of
     16 traps, traps chosen by k-medoids on per-trap descriptors)
     + 2 short clips of L=6 consecutive frames starting at the two most distant medoids
2  Pilot scale: run μSAM2 AIS on probes → d̂ = median equivalent diameter
     scale grid S = {1, round(30/d̂)} (mammalian) or {2,3,4, round(30/d̂)} (yeast)
3  Candidate set C (preset table below), ordered by prior:
     prior = kNN over library (movies with similar d) → mean past rank of each candidate;
     cold start: order by cost. Prune from the tail until the projected probe cost ≤ B.
4  For each c ∈ C, each probe f:
     L0 = seg_c(I_f)
     for n = 1..N (N=2):  I_f^n = I_f + sqrt(a_f·I_f + b_f) ⊙ ξ_n,  ξ ~ N(0,1), seeded
                          (perturb BEFORE any restoration step in c)
                          L_n = seg_c(I_f^n)
     S_cons(c,f) = mean_n ARS_fg(L0, L_n)
     stats x(c,f) = [log count, logit fg-fraction, median log area, (yeast) fg∩trap-wall frac]
5  Guard, per frame, across candidates:
     collapse(c,f) = (count = 0) ∨ (one object touches all four borders)  → G = 0
     z_j(c,f) = (x_j(c,f) − med_c' x_j(c',f)) / max(1.4826·MAD_c' x_j(c',f), τ_j)
        τ_j = 1.4826·MAD over probes of med_c' x_j(·,f)   (natural frame-to-frame spread)
     G(c,f) = exp(−½ · max_j z_j²)
   Q(c) = median_f [ S_cons(c,f) · G(c,f) ]
6  Temporal (clips, clean passes only):
     for consecutive t,t+1: Hungarian match on 1−IoU, keep pairs with IoU>0
     TC_t = 2·Σ IoU(matched) / (k_t + k_{t+1})
     S_temp(c) = median over clip pairs of TC_t
7  Rank and select:
     R(c) = rank(Q) + λ·rank(S_temp),  λ = 0.5 (rank 1 = worst)
     c* = argmax R
     bootstrap probes (B=200): if the 95% paired-bootstrap interval of Q(c*)−Q(c)
        contains 0 for a cheaper c, choose the cheapest such c (record "tie → cost")
8  Full run with c*. Per frame t: masks, per-object stability (step 9), d_t,
     TC_t with previous frame.
9  Object QC: on every m-th frame (m set so monitoring ≤10% of run time), one perturbed
     pass → per-object IoU with its match = seg_score; objects below the movie's own
     5th percentile of seg_score get qc_flag "unstable" (flagged, never deleted).
10 Re-selection:
     D_t = robust Mahalanobis distance of d_t to the current segment's frames
     cut = 99th percentile of leave-one-out D within the segment (data-derived)
     trigger if D_t > cut for ≥3 consecutive frames, OR the monitored S_cons of c*
        falls below its own minimum over the probe set twice in a row
     on trigger: new segment; redo steps 1–7 on probes drawn after the change point
        (candidate set restricted to the top 3 of the last ranking plus restoration
        variants)
11 Bad frames: if every candidate collapses on a frame, or TC_t is the movie's lowest 1%
     and the frame is a focus outlier → qc_flag "bad_frame"; carry masks from t−1 marked
     "carried" so uPolar's consecutive Time axis is preserved. Never drop the frame.
12 Fallbacks: CUDA OOM → retry the tiled variant → drop that candidate → CPU μSAM2 AIS.
     Restoration env missing → skip those candidates (logged). No thresholding fallback.
```

The constants left in the algorithm are N, K, L, λ, the bootstrap level and the monitoring fraction. They are **budget and statistics hyperparameters, not image cut-offs**. Every decision boundary on image content is a quantile of the movie's own data, a comparison across candidates, or a bootstrap interval. The segmentation models keep their internal defaults (Cellpose `cellprob_threshold` 0, `flow_threshold` 0.4; APG t_fg = t_b = t_c = 0.5) ([Cellpose settings](https://cellpose.readthedocs.io/en/latest/settings.html); [Archit & Pape](https://arxiv.org/html/2603.17845)). Adding those as search dimensions is deliberately deferred. Consistency tends to reward conservative settings, and a larger search space raises the risk of picking a stable-but-incomplete configuration. The existing fixed `min_area` / `max_area` deletion in `segment._filter_sizes` should become a relative flag (an area outlier against the movie's own distribution), in keeping with the no-threshold principle.

### Defaults for the two presets

| Setting | (a) Mammalian (BF/phase/DIC/fluo) | (b) Yeast in 60×60 traps |
|---|---|---|
| Unit of selection | per movie / position, re-selected per segment | per chip (all traps share c*), re-selected per segment; per-trap issues go to object QC |
| Candidates | μSAM2 AIS @1; `cpsam_v2` @1; best-of-those @ round(30/d̂) if ≠1; μSAM2 APG tiled 384²+64 if frame ≤ 512² and budget allows; optional Cellpose3 `oneclick_cyto3` → each model; optional 4-way TTA variant | {μSAM2 AIS, `cpsam_v2`} × {2,3,4, round(30/d̂)} on mosaics of 16 crops; optional Cellpose3 `upsample_cyto3`; APG tiled only if budget allows |
| Probes | K=8 k-medoid frames + 2 clips × 6 | 8 frames × 2 mosaics (32 traps) + 2 clips × 6 |
| Perturbations | N=2, Poisson–Gaussian-scaled | same |
| Extra guard statistic | — | fraction of foreground on trap wall (from template mask) |
| Temporal score | matched-IoU TC | matched-IoU TC plus mother persistence (fraction of frames the gate-nearest track continues) averaged in |
| Focus metric | Google CNN (fluo); NV + PLLS (label-free) | PLLS on the full frame (84 px patches exceed a 60 px trap) |
| Linker | unchanged (Trackastra / Hungarian) | unchanged (mother-persistent Hungarian) |
| Default prior order (cold start) | AIS, cpsam, APG, restoration variants | AIS×4, cpsam×4, AIS×3, cpsam×3, ×2 variants |

### Run manifest

Every run should write, per movie or chip, the following. The descriptor summary: per-frame `d_t` as a Parquet side table, the noise-model parameters, modality with its source (metadata or classifier) and confidence, and d̂ with its pilot model. The probe frame indices, trap ids, clip ranges and perturbation seeds. The full candidate list, each with backend, model name, weight checksum and licence, package versions, scale, restoration model and environment, and TTA flag. The per-candidate results: S_cons per probe, guard components and collapse flags, Q, S_temp, R, bootstrap win frequency, the chosen c* and the reason ("rank", "tie → cost", "fallback: OOM"). Every re-selection event, with frame index, trigger type (descriptor drift or score drop), the quantile cut used, and the new c*. Library version and k-NN neighbours used for the prior. Counts of bad frames and carried frames, and of objects flagged unstable. Peak VRAM and wall time per stage, and the device actually used. Any fine-tune proposal with the frames suggested for annotation. And a `validation_status` field naming the annotated benchmark, if any, against which this version of the selector was checked. This makes every automatic decision auditable after the fact, which matters because no ground truth exists at run time.

### Compute budget on the RTX 3050 (4 GB)

The estimates below come from the Phase 0 per-image timings, multiplied by (K probes × (1 + N) passes) plus the temporal clips. They are not yet measured end to end.

| Workload | Probe + scoring cost | Full run (391 frames) | Peak VRAM |
|---|---|---|---|
| Mammalian 512², AIS + cpsam (+ rescale variant) | AIS ≈ 5 s + 2 s clips; cpsam ≈ 26 s + 13 s per scale → **≈1–1.5 min** | AIS ≈ 8 min; cpsam ≈ 20 min (Phase 0 estimates) | 1.9 GB |
| + μSAM2 APG tiled | +≈ 2 min (4.95 s/frame) | APG not advised for full runs at ≥1024² (17.3 s/frame) | 3.2 GB |
| Yeast chip, 104 traps, 2 models × 3–4 scales | ≈ 6 min (mosaic 1.2 s AIS / 3.0 s cpsam at ×4, fewer pixels at ×2–3) | ≈ 55 min AIS ×4; ≈ 2.3 h cpsam ×4 | 1.9 GB |
| Monitoring (step 9) | ≤ 10% of run time by construction | — | same as c* |
| CPU only | AIS variants only (3 s per 512² frame); cpsam excluded (405 s/frame) | AIS ≈ 20 min (Phase 0) | — |

Probing therefore adds roughly **10–25% to a mammalian movie** and **under 10% to a yeast chip**. The Cellpose3 restorer is a small U-Net (about 210 images/s at 224² on an A4000), so its cost is minor ([Stringer & Pachitariu 2025](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)). Its VRAM on the 3050 is unmeasured, and its separate environment adds process start-up time.

## Validate the selector against annotated movies before trusting it

The selector makes one testable claim: its ranking of candidates tracks their true accuracy, and its pick beats any fixed default. The validation should measure exactly that, using the methodology CMR's authors used ([Talks et al.](https://arxiv.org/html/2503.00450)). For every validation movie, all candidates are run, true mSA/AP is computed against ground truth, and four quantities are reported. Spearman ρ and Kendall τ between R(c) and true accuracy. **Top-1 hit rate.** **Regret**, meaning the oracle-best accuracy minus the selected candidate's accuracy. And the same numbers for Q alone, Q·G, and Q·G plus temporal, as ablations. Ablations should also cover noise-model-scaled versus fixed-σ perturbations, and adding a flip-TTA pass. Baselines are the current fixed default (μSAM2 AIS, upsample 4 for yeast), fixed `cpsam_v2`, the earlier three-tier rule, and random choice. Downstream metrics matter more for uPolar than mask scores, so the same runs should report traccuracy TRA/LNK and division F1 at ±1 frame. For yeast they should also report per-mother RLS error and R², where the old area-sum baseline reached 0.65 ([Ghafari et al. 2022](https://par.nsf.gov/servlets/purl/10318953)).

The datasets cover both presets and are mostly redistributable. Mammalian: Cell Tracking Challenge PhC-C2DH-U373, DIC-C2DH-HeLa, Fluo-N2DL-HeLa and Fluo-N2DH-SIM+ ([CTC](https://celltrackingchallenge.net/2d-datasets/)), C2C12 phase contrast with lineage ground truth (CC BY 4.0) ([Ker et al. 2018](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6233481/)), and a LIVECell subset for per-frame AP (CC BY-NC) ([LIVECell](https://github.com/sartorius-research/LIVECell)). Yeast: YeaZ, Yeast-in-Microstructures (MIT) ([Reich et al. 2023](https://arxiv.org/pdf/2304.07597)), the DetecDiv segmentation set ([Zenodo 6077125](https://zenodo.org/records/6077125)), and **about 50 hand-annotated HYAA trap-frames from the user's own data**, which no public set can replace. Two controlled stress tests show whether the selector *adapts*, not just whether it ranks. The first follows the Cellpose3 benchmark design and degrades clean movies with noise, blur and downsampling calibrated to roughly halve accuracy ([Stringer & Pachitariu 2025](https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/)). The second **downsamples public yeast images until cells are about 8 px across**, which creates the HYAA regime with known ground truth. The pass criterion is that the selector moves to the right scale or restoration variant as degradation grows. Re-selection should be tested by splicing a degraded segment into a clean movie and measuring detection delay and false-alarm rate. Reasonable acceptance targets are a rank correlation near CMR's published ρ ≈ 0.8 on cells, mean regret smaller than that of the best fixed default, and no movie where the selector picks the worst candidate.

## Risks and open questions

The biggest risk is that the core signal is validated on generic cell benchmarks but **not on 8 px yeast or on time-lapse**. Systematic merges of touching yeast are exactly the kind of stable error that consistency rewards. The guard and the temporal score only help if most candidates are not making the same mistake. The perturbation design is also new. CMR used generic Gaussian noise ([Talks et al.](https://arxiv.org/html/2503.00450)). Scaling the noise to the image's own Poisson–Gaussian model is the principled adaptation, but it is untested and should be ablated. μSAM2 is weeks old and its paper is an unreviewed developer preprint, while Cellpose-SAM is also a preprint. Their relative strengths on the user's data are what the selector discovers, so the published near-parity numbers matter less than measured scores. Cellpose3 restoration needs its own environment, was tuned for older Cellpose features, and can hurt individual images ([Cellpose restore docs](https://cellpose.readthedocs.io/en/latest/restore.html)). The Google focus model is fluorescence-only and requires porting a TensorFlow 1 model. The embedding-based modality check needs a small labelled library. Cellpose-SAM gives no style vector, so Cellpose 2.0-style routing is unavailable for it. Data-derived quantile cut-offs need enough frames: short movies should fall back to bootstrap intervals over probes alone. The score library has a cold-start period of roughly the first ten movies, during which prior ordering is by cost only. Fine-tuning memory on 4 GB is unmeasured for both models. Licences need recording rather than assuming: Cellpose-SAM's training data are CC BY-NC, and the BSD/GPL status of several packages was not re-verified. Finally, the composite formula R is a design decision, not a published method. λ and the treatment of division-driven count changes in the temporal score may need tuning on the validation set, and that tuning must use held-out movies to avoid circularity.

## Conclusion

The shift is from asking "how good is this image?" to asking "which model gives answers this image cannot easily disturb?". The first question has no transferable cut-off, because quality metrics are relative and only loosely tied to segmentation success. The second is measurable on every movie, costs a few minutes on a 4 GB laptop GPU, and has the only published evidence of tracking true accuracy without labels. Two consequences follow for uPolar. Image-quality measurement becomes a supporting cast: it scales perturbations, orders candidates and detects drift, but it never decides. And the yeast problem turns out to be mostly a **scale-selection** problem. That is exactly the kind of setting a consistency search handles well, and a fixed `upsample: 4` does not.

Without ground truth, the most valuable output of the module is not the masks. It is the manifest record of how and why each configuration won, and the score library that builds up across movies. Together they turn every run into evidence. They also make the remaining open question, whether consistency ranks correctly on 8 px yeast, answerable with about fifty annotated trap-frames rather than more literature.

## References

Archit A., Freckmann L., Nair S., …, Pape C. (2025). Segment Anything for Microscopy. *Nature Methods* 22, 579–591. https://doi.org/10.1038/s41592-024-02580-4

Archit A., Pape C. (2026). Revisiting foundation models for cell instance segmentation. *MIDL 2026*; arXiv:2603.17845. https://arxiv.org/abs/2603.17845

Pape lab / Computational Cell Analytics (2026). Segment Anything for Microscopy 2 (μSAM2). *bioRxiv* preprint. https://doi.org/10.64898/2026.11.12.766082 ; docs: https://computational-cell-analytics.github.io/micro-sam/micro_sam.html

Pachitariu M., Rariden M., Stringer C. (2025). Cellpose-SAM: superhuman generalization for cellular segmentation. *bioRxiv*. https://doi.org/10.1101/2025.04.28.651001 ; docs: https://cellpose.readthedocs.io/en/latest/models.html

Stringer C., Pachitariu M. (2025). Cellpose3: one-click image restoration for improved cellular segmentation. *Nature Methods* 22(3), 592–599. https://doi.org/10.1038/s41592-025-02595-5 ; https://pmc.ncbi.nlm.nih.gov/articles/PMC11903308/

Pachitariu M., Stringer C. (2022). Cellpose 2.0: how to train your own model. *Nature Methods* 19, 1634–1641. https://doi.org/10.1038/s41592-022-01663-4

Talks J., Marchesini K., Lumetti L., Bolelli F., Kreshuk A. (2025/2026). Unsupervised Source-Free Ranking of Biomedical Segmentation Models Under Distribution Shift. arXiv:2503.00450 (v4). https://arxiv.org/abs/2503.00450

Sims Z., Strgar L., …, Chang Y.H. (2023). SEG: Segmentation Evaluation in absence of Ground truth labels. *bioRxiv*. https://doi.org/10.1101/2023.02.23.529809 ; https://pmc.ncbi.nlm.nih.gov/articles/PMC9980141/

Valindria V.V. et al. (2017). Reverse Classification Accuracy: Predicting Segmentation Performance in the Absence of Ground Truth. *IEEE Transactions on Medical Imaging*; arXiv:1702.03407. https://arxiv.org/abs/1702.03407

Robinson R. et al. (2019). Automated quality control in image segmentation: application to the UK Biobank cardiovascular magnetic resonance imaging study. *J. Cardiovasc. Magn. Reson.* 21, 18. https://doi.org/10.1186/s12968-019-0523-x

EvanySeg authors (2024). Evaluating segmentation quality without ground truth (EvanySeg). arXiv:2409.14874. https://arxiv.org/abs/2409.14874

Roy A.G., Conjeti S., Navab N., Wachinger C. (2018). Bayesian QuickNAT: model uncertainty in deep whole-brain segmentation for structure-wise quality control. arXiv:1811.09800. https://arxiv.org/abs/1811.09800

Jungo A. et al. (2018). Uncertainty-driven sanity check: application to postoperative brain tumor cavity segmentation. arXiv:1806.03106. https://arxiv.org/abs/1806.03106

Machine Learning for Microscopy Hackathon 3, challenge 1.8 (2025). Segmentation QA without ground truth. https://github.com/Blue0318/mlm3-1.8

Moshkov N., Mathe B., Kertesz-Farkas A., Hollandi R., Horvath P. (2020). Test-time augmentation for deep learning-based cell segmentation on microscopy images. *Scientific Reports*. https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7081314/

Wang G. et al. (2019). Aleatoric uncertainty estimation with test-time augmentation for medical image segmentation with convolutional neural networks. *Neurocomputing*. https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6783308/

Ma J. et al. (2024). The multimodality cell segmentation challenge: toward universal solutions. *Nature Methods*. https://doi.org/10.1038/s41592-024-02233-6 ; arXiv:2308.05864

Lee G., Kim S., Kim J., Yun S.-Y. (2023). MEDIAR: Harmony of data-centric and model-centric for multi-modality microscopy. *PMLR* 212. https://proceedings.mlr.press/v212/lee23a.html ; arXiv:2212.03465

Lou W. et al. (2023). Multi-stream Cell Segmentation with Low-level Cues for Multi-modality Images. arXiv:2310.14226. https://arxiv.org/abs/2310.14226

Israel U. et al. (2023). CellSAM: a foundation model for cell segmentation. arXiv:2311.11004. https://arxiv.org/abs/2311.11004

Yang S.J., Berndl M., Ando D.M., et al. (2018). Assessing microscope image focus quality with deep learning. *BMC Bioinformatics* 19, 77. https://doi.org/10.1186/s12859-018-2087-4

Bray M.-A., Fraser A.N., Hasaka T.P., Carpenter A.E. (2012). Workflow and metrics for image quality control in large-scale high-content screens. *J. Biomol. Screen.* 17, 266–274. https://pmc.ncbi.nlm.nih.gov/articles/PMC3593271

Bray M.-A., Carpenter A.E. (2016/2018). Quality control for high-throughput imaging experiments using machine learning in CellProfiler. *Methods Mol. Biol.* https://pubs.broadinstitute.org/bray_methodsmolbiol_2016

CellProfiler. MeasureImageQuality module documentation. https://cellprofiler-manual.s3.amazonaws.com/CPmanual/MeasureImageQuality.html

Foi A., Trimeche M., Katkovnik V., Egiazarian K. (2008). Practical Poissonian-Gaussian noise modeling and fitting for single-image raw-data. *IEEE Trans. Image Process.* 17(10), 1737–1754. https://doi.org/10.1109/TIP.2008.2001399

Corbetta E., Bocklitz T. (2025). µDeepIQA [microscopy no-reference image quality assessment]. arXiv:2510.04859. https://arxiv.org/abs/2510.04859

(Authors not retrieved) (2025). [Preprint arguing image quality metrics fail to represent biological information in fluorescence microscopy]. *bioRxiv*. https://www.biorxiv.org/content/10.1101/2025.08.05.668508.full.pdf

Reith F.H., Franzen J., Palli D.R., Rumberger J.L., Kainmueller D. (2025). SelfAdapt: Unsupervised Domain Adaptation of Cell Segmentation Models. *ICCV 2025 Workshops (BIC)*; arXiv:2508.11411. https://arxiv.org/abs/2508.11411

Teuber C., Archit A., Pape C. (2025). Parameter Efficient Fine-Tuning of Segment Anything Model for Biomedical Imaging. *MIDL 2025*; arXiv:2502.00418. https://arxiv.org/abs/2502.00418

Höck E., Buchholz T.-O., Brachmann A., Jug F., Freytag A. (2022). N2V2 – Fixing Noise2Void checkerboard artifacts with modified sampling strategies and a tweaked network architecture. *ECCV Workshops*, 503–518. https://doi.org/10.1007/978-3-031-25069-9_33

Krull A., Buchholz T.-O., Jug F. (2019). Noise2Void – learning denoising from single noisy images. *CVPR 2019*; arXiv:1811.10980. https://arxiv.org/abs/1811.10980

Batson J., Royer L. (2019). Noise2Self: blind denoising by self-supervision. *ICML 2019*; arXiv:1901.11365. https://arxiv.org/abs/1901.11365

Weigert M. et al. (2018). Content-aware image restoration: pushing the limits of fluorescence microscopy. *Nature Methods* 15, 1090–1097. https://doi.org/10.1038/s41592-018-0216-7

MorphoNet 2.0 authors (2025). MorphoNet 2.0. *eLife* reviewed preprint 106227. https://elifesciences.org/reviewed-preprints/106227v2

(ISBI 2023). A detector-independent quality score for cell segmentation without ground truth in 3D live fluorescence microscopy. HAL hal-03923509. https://hal.archives-ouvertes.fr/hal-03923509v1

Bragantini J. et al. (2024). Ultrack: pushing the limits of cell tracking across biological scales. *bioRxiv*. https://www.biorxiv.org/content/10.1101/2024.09.02.610652

Gallusser B., Weigert M. (2024). Trackastra: Transformer-based cell tracking for live-cell microscopy. *ECCV 2024*. https://doi.org/10.1007/978-3-031-73116-7_27

Chen Z., Edgü M., Jin E., Stegmaier J. (2025). Segment Anything for Cell Tracking. arXiv:2509.09943. https://arxiv.org/abs/2509.09943

Pietsch J.M.J., Muñoz A.F., Adjavon D.-Y.A., Farquhar I., Clark I.B.N., Swain P.S. (2023). Determining growth rates from bright-field images of budding cells through identifying overlaps. *eLife* 12, e79812. https://doi.org/10.7554/eLife.79812

Dietler N. et al. (2020). A convolutional neural network segments yeast microscopy images with high accuracy. *Nature Communications* 11, 5723. https://doi.org/10.1038/s41467-020-19557-4

Reich C., Prangemeier T., Françani A.O., Koeppl H. (2023). An instance segmentation dataset of yeast cells in microstructures. *EMBC 2023*; arXiv:2304.07597. https://arxiv.org/abs/2304.07597

Aspert T., Hentsch D., Charvin G. (2022). DetecDiv, a generalist deep-learning platform for automated cell division tracking and survival analysis. *eLife* 11, e79519. https://doi.org/10.7554/eLife.79519 ; segmentation data: https://zenodo.org/records/6077125

Edlund C. et al. (2021). LIVECell—a large-scale dataset for label-free live cell segmentation. *Nature Methods* 18, 1038–1045. https://doi.org/10.1038/s41592-021-01249-6

Ker D.F.E. et al. (2018). Phase contrast time-lapse microscopy datasets with automated and manual cell tracking annotations. *Scientific Data* 5, 180237. https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6233481/

Maška M. et al. (2023). The Cell Tracking Challenge: 10 years of objective benchmarking. *Nature Methods* 20, 1010–1020. https://doi.org/10.1038/s41592-023-01879-y ; datasets: https://celltrackingchallenge.net/2d-datasets/

Ghafari M., Whitt C., Hatami P., Yang L., Dang W., Qin H. (2022). Estimate yeast replicative lifespan from time-lapse microfluidic images with object tracking and lineage analysis. *IEEE ICCRD*. https://par.nsf.gov/servlets/purl/10318953
