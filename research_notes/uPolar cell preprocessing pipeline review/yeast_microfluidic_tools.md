# Yeast / microfluidic time-lapse analysis tools for the uPolar preprocessing pipeline

Research date: 2026-12-15. Verification key: **[V]** = checked against a primary source fetched in this session; **[S]** = search-engine summary only, primary page not fetched; **[K]** = background knowledge with a DOI or repo given but NOT re-fetched this session. Re-verify every [K] item before citing it in a publication.

## Q1. Tool-by-tool survey (authors, venue, DOI, repo, licence, language, outputs, accuracy, GPU)

### Takeaway
DetecDiv is the only mature, published tool built for RLS in single-mother yeast traps. It reports about 1% error on total generation counts versus manual counts, but it is MATLAB. BudFinder (Hao lab, PLoS Comput Biol, May 2026) is the newest Python alternative and uses a transformer to detect divisions. For a Python, 4 GB GPU pipeline, the most reusable pieces are Cellpose/YeaZ-style segmentation, BABY-style mother-bud logic, and a DetecDiv/BudFinder-style per-frame classifier over the time series inside each trap crop.

### Cited Findings

**DetecDiv (Aspert, Hentsch, Charvin; eLife 2022)** [V]
- eLife 2022;11:e79519, DOI 10.7554/eLife.79519, PMC9444243; IGBMC Strasbourg (Charvin lab); article licence CC BY 4.0 — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Repo https://github.com/gcharvin/DetecDiv. MATLAB with a GUI; needs the Computer Vision, Deep Learning and Image Processing toolboxes. I did not see the software licence in the text I read — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Division and RLS method: an Inception v1 (GoogLeNet) CNN extracts per-frame features from brightfield trap crops, and a bidirectional LSTM (150 hidden units) labels each frame with one of six classes: unbud, small, large, dead, empty, clog. A lifespan ends at the first "dead" label, an arrest longer than 10 h, a clog, or an empty trap — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Training data: about 200,000 annotated frames (200 ROIs × 1,000 frames); 50 ROIs held out for testing — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Accuracy versus manual: per-class precision and recall about 90–95%. Total predicted generations were 1,147 against 1,127 in ground truth (<2% off). Cell-cycle duration R² = 0.996. Predicted survival curves did not differ significantly from ground truth (p = 0.74; Pearson 0.991). It reproduced the fob1Δ lifespan increase and the sir2Δ decrease — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Segmentation: DeepLabV3+ with a ResNet50 encoder and three classes (background, mother, other cell), F1 ≈ 0.90; nuclear fluorescence F1 ≈ 0.91 — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Hardware and speed: trained on 8 Tesla K80 GPUs. Classifying 1,000 frames (one lifespan) takes under 3.5 s, against 5–10 min per lifespan by hand — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Generalisation: tested on public data from the Acar and Swain labs, i.e. other trap geometries — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/); abstract says it "performs similarly with various imaging platforms and geometries of microfluidic traps" — [eLife](https://elifesciences.org/articles/79519)

**BudFinder (Nguyen, Mousavi Karimi, Layer, Wan, Su, Hasty, Hao; PLoS Comput Biol 2026)** [V]
- Published 2026-05-18, DOI 10.1371/journal.pcbi.1013700, code https://github.com/haolab-ucsd/BudFinder, article CC BY 4.0 — [PLoS CB](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1013700)
- Method: a ViT masked autoencoder is pretrained self-supervised on about 250k unlabeled frames from about 2,167 mother cells. A lightweight temporal Transformer then labels each frame budded or non-budded over an 11-frame window, and consecutive positive frames are merged into one division event. Inputs are 224×224 crops centred on a tracked mother (Cellpose segmentation, "ictrack" tracking). Frames are aligned to correct stage drift — [PLoS CB](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1013700)
- Accuracy versus manual RLS: WT R² = 0.927, division F1 ≈ 0.8 at ±1 frame, RLS error SD < 3.5 divisions; sir2Δ R² = 0.882; on a second microscope R² = 0.883. Trained on about 70 WT mothers. The paper gives no head-to-head comparison with DetecDiv and states no GPU requirement — [PLoS CB](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1013700)

**BABY (Pietsch, Muñoz, Adjavon, Farquhar, Clark, Swain)** [S]
- Correction: the published BABY paper is in **eLife 2023;12:e79812** (DOI 10.7554/eLife.79812), titled "Determining growth rates from bright-field images of budding cells through identifying overlaps". It is NOT in Genome Biology. The 2022 preprint was "A label-free method to track individuals and lineages of budding cells" (bioRxiv 10.1101/2022.05.11.491488) — [PubMed 37417869](https://www.pubmed.gov/37417869/); [bioRxiv](https://www.biorxiv.org/content/10.1101/2022.05.11.491488.full.pdf)
- A CNN segments overlapping cells by splitting them into size categories and assigns buds to mothers by detecting bud necks. Machine learning handles tracking and lineage. Built for ALCATRAS-type traps (Swain lab). Code is on Edinburgh GitLab, data on DataShare doi 10.7488/ds/3427 — [eLife search summary](https://elifesciences.org/articles/79812)
- Published on PyPI as `baby-seg` ("Birth Annotator for Budding Yeast"): segmentation, bud-to-mother assignment, birth-time estimation — [PyPI](https://pypi.org/project/baby-seg). [K] It is TensorFlow-based. I could not load the licence or GPU requirements because the PyPI page failed to render.

**DeLTA 2.0 (O'Connor, Alnahhas, Lugagne, Dunlop; PLoS Comput Biol 2022)** [S]
- PLoS Comput Biol 18(1):e1009797, DOI 10.1371/journal.pcbi.1009797. U-Net segmentation plus tracking in 2D (agar pads and chambers), fully compatible with mother-machine data, records pole age, runs under 10 min per movie with about 1% error. Open source on GitLab with a Colab notebook — [PMC8797229](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC8797229/)
- [K] DeLTA 1 is Lugagne, Lin, Dunlop, PLoS Comput Biol 2020, DOI 10.1371/journal.pcbi.1007673. It is for bacteria in mother machines, written in Python/TensorFlow/Keras, and installable via pip as `delta2` (repo gitlab.com/delta-microscopy/DeLTA, MIT). For the mother machine it locates chambers by template matching and crops each one. Not re-verified.

**YeaZ (Dietler, Minder, Gligorovski, Economou, Joly, Sadeghi, Chan, Poźniak, Barth, Wu, Rahi; Nat Commun 2020)** [S]/[K]
- U-Net for label-free segmentation of yeast brightfield and phase-contrast images; training set of 349 images hosted via IDR; data licence unclear — [bioRxiv](https://www.biorxiv.org/content/10.1101/2020.05.11.082594v1); [licence note in a GitHub PR](https://github.com/AI-HHMI/mia-agentic-search/pull/415)
- GUI at github.com/lpbsscientist/YeaZ-GUI; the related repo rahi-lab/YeaZ-micromap is MIT — [GitHub](https://github.com/rahi-lab/YeaZ-micromap). [K] DOI 10.1038/s41467-020-19557-4. Tracking is Hungarian matching on IoU or centroid. Python/TensorFlow, later PyTorch. Did not verify a "YeaZ-micron"; the only related repo found is "YeaZ-micromap".

**Cell-ACDC (Padovani et al.; BMC Biology 2022)** [S]
- DOI 10.1186/s12915-022-01372-6. A GUI framework (Python, PyQt) for segmentation, tracking and cell-cycle annotation. When a new cell appears, a cost-optimisation routine assigns it to its predicted mother, and users fix mistakes by drag-and-drop. It wraps other segmentation models such as YeaZ and Cellpose — [Springer](https://link.springer.com/article/10.1186/s12915-022-01372-6); [libraries.io](https://libraries.io/pypi/cellacdc)

**YeastMate (Bunk et al.; Bioinformatics 2022)** [S]
- Bioinformatics, btac107. A Mask R-CNN (Detectron2) backend detects mating and budding events and assigns mother and daughter in single images. It is not a time-lapse RLS tool — [LMU ePub PDF](https://epub.ub.uni-muenchen.de/113069/1/btac107.pdf)

**Ghafari/Qin (UTC) pipeline: the upstream of uPolar** [V]. See Q5.

**Yeast Lifespan Machine (bioRxiv 2022.02.14.480146)** [S]
- A 24-channel PDMS device with automated analysis that uses two models, one for division detection and one for the lifespan endpoint — [bioRxiv](https://www.biorxiv.org/content/10.1101/2022.02.14.480146.full.pdf). I did not get the authors, code or later journal version (fetch returned HTTP 429).

**DYLC chip with ResNet analysis (diploid yeast)** [S]
- A chip with 1,100 traps; a computer-vision step plus a ResNet measures RLS and budding intervals — [PubMed 42961751](https://pubmed.ncbi.nlm.nih.gov/42961751/); chip paper [PMC8973578](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC8973578/). Date and code not verified.

**bioRxiv 2025.11.04.686463** [S]: a general frame-classification approach to reconstructing lifespan trajectories, with yeast RLS as the test case — [bioRxiv](https://www.biorxiv.org/content/10.1101/2025.11.04.686463v1.full.pdf). The full text was rate-limited, so authors and code are unverified.

**Older and other tools: background only, not re-verified [K]**
- MoMA (Jug, Pietzsch, Kainmüller, Myers et al.; MICCAI 2014; Kaiser et al. Nat Commun 2018, DOI 10.1038/s41467-018-03044-y): a Fiji/Java tool for mother-machine tracking by assignment optimisation with human curation.
- BACMMAN (Ollion, Elez, Robert; Nat Protoc 2019, DOI 10.1038/s41596-019-0216-9): a Fiji/Java tool for mother-machine microchannel detection, segmentation and lineage. "MiMB" appears to refer to the Methods in Molecular Biology series rather than a separate tool. Unverified.
- Yeast Image Toolkit (Versari et al., J R Soc Interface 2017, DOI 10.1098/rsif.2016.0705): a benchmark dataset and challenge for yeast segmentation and tracking, not RLS-specific.
- CellStar (Versari 2017) is a MATLAB segmentation/tracking tool used in YIT. CellX (Dimopoulos et al., Bioinformatics 2014) is a MATLAB membrane-pattern segmentation tool.
- ALCATRAS (Crane, Clark, Bakker, Smith, Swain; PLoS ONE 2014, DOI 10.1371/journal.pone.0100042): the trap design analysed by BABY.
- Hao/Hasty lab traps: Jo, Liu, Gu, Dang, Qin; PNAS 2015, "High-throughput analysis of yeast replicative aging using a microfluidic system" — [PNAS](https://www.pnas.org/doi/10.1073/pnas.1510328112). This is the HYAA chip that produced the uPolar data (see Q5). Other trap papers: Lee et al. PNAS 2012 — [PNAS](https://www.pnas.org/doi/10.1073/pnas.1113505109); Yeast Replicator (Cell Reports 2015) — [Cell Rep](https://www.cell.com/cell-reports/fulltext/S2211-1247(15)01023-2); single-channel chip 2024 — [PMC11657196](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC11657196/)
- SAM-based segmentation: a third-party repo applies Cellpose-SAM to the YeaZ dataset — [GitHub](https://github.com/Irene-tdg/yeast-cell-morphology-imaging). I found no published SAM- or transformer-based end-to-end yeast-trap RLS tool other than BudFinder, which uses a ViT-MAE.

### Inferences
- The most accurate published approach treats division detection as a per-frame classifier over the time series of each trap crop (DetecDiv, BudFinder), not as explicit segmentation followed by tracking. The ICCRD 2022 UTC paper reached the same conclusion: its area-sum signal beat its tracking-based count.
- For an RTX 3050 4 GB card, the realistic choices are: Cellpose (cyto3 or CPSAM-small) or a small U-Net/YOLOv8-seg for masks; a ResNet18 or MobileNet frame encoder plus a GRU/LSTM or small temporal Transformer for division labels. Inference for all of these fits easily in 4 GB. BudFinder's ViT-MAE pretraining on about 250k frames probably does not fit for training; inference with a ViT-S should.
- To produce uPolar's track/lineage IDs, use mother-bud logic like Cell-ACDC or BABY (bud-neck proximity or a cost-optimal assignment) inside each trap. Mother identity is usually easy because traps hold the mother near the gate.

### Gaps
- Software licences for DetecDiv, BABY and YeaZ-GUI not confirmed. GPU requirements for BABY and BudFinder not stated.
- No independent benchmark compares DetecDiv, BABY and BudFinder on the same RLS ground truth.
- "YeaZ-micron" not found. "MiMB" as a tool name could not be resolved.

## Q2. Trap detection, per-trap cropping and drift correction

### Takeaway
Trap finding is usually done by cross-correlation or template matching of one trap template against the first frame, then reused across all frames with a per-frame global shift estimate. The UTC data instead used a fixed grid: each image was cut into 60×60 px sub-images per trap, 104 traps in 16 rows.

### Cited Findings
- DetecDiv: traps (ROIs) are "automatically detected using XY cross-correlation processing", and each ROI's time series is extracted and saved. A software autofocus corrects defocus, mainly from thermal drift — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- BudFinder: frames are aligned to correct stage drift before crops are centred on the segmented mother; there is no trap-detection step — [PLoS CB](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1013700)
- UTC/HYAA: 391 images at 1280×960, 10-min interval over 96 h, Olympus IX-81 with a DP72 CCD, 30 °C. Each image holds 104 traps in 16 rows (alternating 7 and 6 columns). Images were partitioned into 60×60 px sub-images per trap, and noisy or overflowing traps were excluded — [ICCRD 2022 PDF](https://par.nsf.gov/servlets/purl/10318953)
- The Yeast in Microstructures dataset provides instance masks for both cells and trap microstructures, so it can train a learned trap detector — [dataset page](https://christophreich1996.github.io/yeast_in_microstructures_dataset/)
- [K] DeLTA mother-machine mode detects chambers by template matching and corrects drift by cross-correlation against the first frame. BABY/aliby crops traps by template matching ALCATRAS traps. Not re-verified.

### Inferences
- Recommended default: phase correlation for global drift (skimage.registration.phase_correlation, sub-pixel), done once per frame on a downsampled image. Then detect trap positions once with normalised cross-correlation (cv2.matchTemplate) against a user-picked trap template, using non-max suppression on a lattice prior, and apply the cumulative shift to every crop. Optionally add a small per-trap refinement by matching the crop against the trap template. This reproduces what DetecDiv does and is CPU-cheap.
- A learned trap mask, e.g. U-Net or YOLO trained on Yeast-in-Microstructures, is a fallback for chip geometries where templates fail.

### Gaps
- None of the RLS papers I read report quantitative drift-correction accuracy.

## Q3. Division and bud detection, and RLS computation

### Takeaway
Three families exist. (a) Per-frame bud-state classification over time, the most accurate: DetecDiv's unbud→small→large→unbud cycles and BudFinder's budded/non-budded. (b) Segmentation plus mother-bud assignment and tracking: BABY bud necks, Cell-ACDC cost optimisation, the UTC likelihood family tree. (c) 1-D signal methods: peaks of the summed cell area per trap, as in UTC.

### Cited Findings
- DetecDiv counts a division at each large→unbud (or small) transition in the CNN+LSTM sequence; error is under 2% on total generations — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- BudFinder: division events are merged runs of budded frames; F1 ≈ 0.8 at ±1 frame; RLS R² 0.88–0.93 — [PLoS CB](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1013700)
- BABY assigns buds to mothers by identifying bud necks and estimates birth times from growth rate — [eLife search summary](https://elifesciences.org/articles/79812); [PyPI](https://pypi.org/project/baby-seg)
- The DetecDiv paper notes that misclassifying a single frame can badly compromise RLS accuracy, which motivates sequence models over frame-wise thresholds — [eLife](https://elifesciences.org/articles/79519)
- UTC tracking-based method: build an empirical null distribution of frame-to-frame centroid displacement from single-cell traps, which beat log-normal and Gamma fits. Each cell at frame k is linked to the predecessor at k−1 with the highest probability. Back-tracking from the last frame gives a family tree, and RLS is the number of short branches off the longest (mother) branch. Result against manual counts: R² = 0.052, p = 0.0265. Mean RLS 17 computed vs 20 experimental — [ICCRD 2022](https://par.nsf.gov/servlets/purl/10318953)
- UTC area-sum method: sum the cell areas in each trap per frame, find peaks with scipy.signal.find_peaks (min distance 5 frames, i.e. 50 min, consistent with a 50–70 min cycle), and stop counting when the signal reaches 0 (washout), when its SD flattens (no more divisions), or when an outlier peak appears (debris). R² = 0.65, p = 2.2e-16 against manual RLS. A known failure: a daughter washed out and a new bud starting within one 10-min interval causes a missed division — [ICCRD 2022](https://par.nsf.gov/servlets/purl/10318953)
- Earlier UTC work compared CNNs and capsule networks for classifying trap images into aging stages; CNNs were more accurate — [PLoS ONE PMC7968698](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7968698/)

### Inferences
- Recommended default: compute per-trap features from segmentation (cell count, mother area, total area, bud area near the mother) and run a simple area-peak / count-change detector as a baseline, like UTC. Add an optional learned per-frame classifier (ResNet18 + BiLSTM, DetecDiv-style, with classes unbud/small/large/dead/empty/clog) trained on DetecDiv's Zenodo data and fine-tuned on a few UTC traps. Write `RLS=1` at frames where large→unbud transitions occur, which maps directly onto uPolar's red stars.
- The UTC "predecessorID/successorID" columns already implement nearest-neighbour linking. A Hungarian assignment (scipy.optimize.linear_sum_assignment) on centroid distance, gated with the empirical displacement null distribution, is a drop-in improvement.

### Gaps
- No published comparison of the area-signal approach against DetecDiv on the same data.

## Q4. Public datasets with ground truth

### Takeaway
The most useful set for training trap RLS is DetecDiv's Zenodo data: about 200k frame labels with RLS ground truth. Useful for segmentation: Yeast-in-Microstructures (MIT, trap and cell masks), BABY DataShare, YeaZ/IDR.

### Cited Findings
- DetecDiv training and test data: doi.org/10.5281/zenodo.6078462; trained network: doi.org/10.5281/zenodo.5553862; chip designs: github.com/TAspert/DetecDiv_Data — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9444243/)
- Yeast in Microstructures (Reich, Prangemeier, Françani, Koeppl; EMBC 2023): 493 brightfield images with instance masks for cells AND traps, MIT licence, download via TUdatalib handle 3799 (https://tudatalib.ulb.tu-darmstadt.de/handle/tudatalib/3799), plus about 9k unlabeled sequences (handle 2880) — [dataset page](https://christophreich1996.github.io/yeast_in_microstructures_dataset/); [arXiv 2304.07597](https://arxiv.org/pdf/2304.07597)
- BABY data: Edinburgh DataShare doi 10.7488/ds/3427 — [eLife search summary](https://elifesciences.org/articles/79812)
- YeaZ: 349 training images on IDR; licence not stated — [GitHub PR](https://github.com/AI-HHMI/mia-agentic-search/pull/415)
- BudFinder training data comes from Zhou et al. (Hao lab). Check the BudFinder repo for availability — [PLoS CB](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1013700)
- DeLTA: datasets are distributed with the GitLab repo (bacteria) — [PMC8797229](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC8797229/)
- [K] Yeast Image Toolkit benchmark: yeast segmentation and tracking ground truth, not trap RLS (Versari 2017). Not re-verified.

### Gaps
- Licences of the DetecDiv Zenodo records and the BABY DataShare record not checked (Zenodo defaults are usually CC BY 4.0, but verify).
- The UTC HYAA/"Beacon" image set does not appear to be publicly deposited. Only the derived CSVs are in the uPolar repo.

## Q5. uPolar / µPolar publication and the UTC detection pipeline

### Takeaway
µPolar is a PSB 2022 poster published by F1000Research (DOI 10.7490/f1000research.1118884.1, 5 Dec 2021). Its input data came from a YOLOv3 detector on 60×60 px trap crops of HYAA-chip images, followed by a likelihood-based tracker written in R (Ghafari et al., IEEE ICCRD 2022). The CSV columns `predecessorID`/`successorID`, `detect_class` and `predic_rate` match that pipeline. `gateDist`/`edgeDist`/`region` are not described in any published source I found.

### Cited Findings
- Poster: "µPolar: An interactive 2D visualization tool for microscopic time-series images", by Ghafari M, Mailman D (the poster PDF spells it "Milman"), Qin H. F1000Research 2021, 10:1241 (poster), DOI 10.7490/f1000research.1118884.1, presented at the Pacific Symposium on Biocomputing 2022, CC BY 4.0, not peer reviewed — [F1000](https://f1000research.com/posters/1118884)
- Poster content (local copy, uPolar_poster.pdf in the repo): input is 60×60 px sub-images. The dataset format is Time, X, Y, Area (optional), RLS (optional). Distance d is measured from a reference point (xr, yr) and a reference line. "Up"/"Down" regions show cells above or below the mother. Line colour encodes the number of cells and dot colour encodes cell identity. Red stars mark experimentally observed divisions; for Trap 1 the plot suggests 22 divisions against 21 experimental. Funded by NSF #1720215 and #1761839 — local file `/home/user/github/uPolar/uPolar_poster.pdf` (same poster as [F1000](https://f1000research.com/posters/1118884))
- Repo: github.com/merang2050/uPolar, MIT licence, an R package (deps dplyr, plotly, plyr), signature `uPolar(df, refPoint=NULL, title=NULL, refLine=NULL, Area=FALSE, aAdjust=1, zeroAdjust=NULL, track=FALSE, RLS=FALSE)`, releases 0.1.0–0.2.1 — [GitHub](https://github.com/merang2050/uPolar)
- Related paper: Ghafari M, Whitt C, Hatami P, Yang L, Dang W, Qin H. "Estimate Yeast Replicative Lifespan from Time-lapse Microfluidic Images with Object Tracking and Lineage Analysis". 2022 14th ICCRD (IEEE), DOI 10.1109/ICCRD54409.2022.9730498; accepted manuscript on NSF PAR — [NSF PAR record](https://par.nsf.gov/biblio/10318953); [PDF](https://par.nsf.gov/servlets/purl/10318953)
  - Images come from HYAA chips (Jo et al. PNAS 2015; Weiwei Dang, Baylor, is a co-author). Two classes were labelled on 100 sub-images: "cell" and "trap" (empty). Faster R-CNN, SSD and YOLOv3 were considered and YOLOv3 was chosen, with 93% average accuracy for cell and trap detection. YOLOv3 outputs image number, trap number, time-point, object number, coordinates, cell area and accuracy. This gave 87,257 rows (8,884 single-cell traps). Trap occupancy: 0 cells 5.8%, 1 cell 12.2%, 2 cells 48.4%, multiple 33.6%. The likelihood tracker is written in R. Mean cell area is about 48 px; areas over 120 px are treated as noise — [PDF](https://par.nsf.gov/servlets/purl/10318953)
- Dissertation: Ghafari M., "Machine Learning for Lifespan Inference from Time-Lapse Microfluidic Images of Dividing Yeast Cells", PhD, UTC, Dec 2021 (chair Hong Qin). YOLO beat Mask R-CNN on detection, while Mask R-CNN was better for cell area and for traps with fewer than 3 cells. The visualisation chapter is "mPolar" — [UTC Scholar](https://scholar.utc.edu/theses/739/)
- Companion paper: "A Comparison of YOLO and Mask-RCNN for Detecting Cells from Microfluidic Images" (NSF PAR record) — [NSF PAR](https://par.nsf.gov/biblio/10318951) [S]
- The local file `data/BC8_tp51.csv` has columns `image_num, trap_num, time_num, total_objs, obj_num, detect_class ("cell"), predic_rate ("95%"), obj_X, obj_Y, width, height, area, gateDist, edgeDist, region (A/B), predecessorID, successorID`. These match the YOLOv3 output fields described in the ICCRD paper — local file; [ICCRD PDF](https://par.nsf.gov/servlets/purl/10318953)
- Note: the Tian lab is not connected to uPolar in any source I found. The supervising lab is Hong Qin's (UTC; Qin has since moved — not verified), with Weiwei Dang (Baylor) as the experimental collaborator — [NSF PAR](https://par.nsf.gov/biblio/10318953)

### Inferences
- `width`/`height` are YOLO bounding-box sizes, and `predic_rate` is the YOLO confidence. `area` (e.g. 57 for a 9×8 box) is not simply w×h, so it may come from a mask or ellipse estimate. This is unverified.
- In the sample rows, `gateDist` is signed (−8.06 for region B, +4.12 for region A), while `edgeDist` ≈ obj_Y (42.0 vs 42; 30.0 vs 30). This suggests `gateDist` is a signed distance from the trap gate/constriction point (the uPolar reference point), whose sign defines region A ("Up") or B ("Down"). `edgeDist` looks like the Euclidean distance to the crop's top-left corner or edge. Both readings are inference only; confirm with the author or the dissertation PDF.
- So that existing uPolar outputs can be reproduced, the new Python pipeline should keep these columns: trap_num, time_num, obj_num, X, Y, area, a signed distance to the reference point, region, predecessorID/successorID, and RLS.

### Gaps
- The full dissertation PDF (41 MB, scholar.utc.edu viewcontent article=1901) was not read. It probably defines gateDist, edgeDist and region, and gives the YOLO training details.
- No public code was found for the YOLOv3 detector or for the R tracker.
- The co-author's name is spelled "Mailman" on the F1000 page and "Milman" in the poster PDF.
