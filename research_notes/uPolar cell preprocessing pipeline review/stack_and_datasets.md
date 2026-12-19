# Supporting engineering stack and public validation datasets for the uPolar time-lapse preprocessing pipeline

Research date: 2026-12-15. Package versions, release dates and licence fields were pulled live from the PyPI JSON API (`https://pypi.org/pypi/<pkg>/json`) on that date unless noted. Claims marked **[unverified]** come from background knowledge or secondary snippets and were not confirmed against a primary source in this session.

## Image I/O: which readers to use, their licences, maintenance status and lazy loading

### Takeaway
bioio (BSD-3, v4.0.2 released 2026-12-10) is the actively maintained umbrella reader, and its plugins were all re-released in the same week. Most plugins are MIT/BSD, but **bioio-czi is GPLv3** (it depends on aicspylibczi, also GPL-3.0). For an MIT-clean core, read Nikon files with `nd2` (BSD-3), TIFF and OME-TIFF with `tifffile` (BSD-3), and LIF with bioio-lif (BSD-3, now backed by `liffile`). Make CZI support an optional extra, either via GPL bioio-czi or via Zeiss's LGPLv3 pylibCZIrw.

### Cited findings
- bioio core is BSD-3-Clause and says "BioIO's various plugins each carry their own license". The plugin list covers bioio-czi, -dv, -imageio, -imagexpress, -lif, -nd2, -ome-tiff, -ome-tiled-tiff, -ome-zarr, -sldy, -tifffile, -tiff-glob and -bioformats, plus community plugins (imzml, qptiff). — [bioio GitHub](https://github.com/bioio-devs/bioio)
- The scene API is `img.scenes`, `img.current_scene` and `img.set_scene(name|index)`. This matters for multi-position ND2/CZI/LIF files, where each stage position or trap field is a scene. — [bioio GitHub](https://github.com/bioio-devs/bioio)
- PyPI versions as of 2026-12-15 — [PyPI JSON API](https://pypi.org/pypi/bioio/json):

  | Package | Version | Released | Licence (PyPI metadata) | Python |
  |---|---|---|---|---|
  | bioio | 4.0.2 | 2026-12-10 | BSD | >=3.11 |
  | bioio-nd2 | 3.0.2 | 2026-12-10 | MIT | >=3.11 |
  | bioio-czi | 5.0.2 | 2026-12-10 | **GPLv3** (depends on aicspylibczi>=4.0.1) | >=3.11 |
  | bioio-lif | 3.2.2 | 2026-12-10 | BSD-3 (depends on `liffile>=2026.2.16`) | >=3.11 |
  | bioio-ome-tiff | 2.0.2 | 2026-12-10 | MIT | >=3.11 |
  | bioio-ome-zarr | 4.1.3 | 2026-12-10 | MIT | >=3.11 |
  | bioio-tifffile | 2.0.2 | 2026-12-10 | MIT | >=3.11 |
  | bioio-bioformats | 3.0.0 | 2026-11-24 | MIT wrapper; needs Java via scyjava/bffile | >=3.11 |
  | tifffile | 2026.12.12 | 2026-12-13 | BSD-3-Clause | **>=3.12** |
  | nd2 (Talley Lambert) | 0.12.1 | 2026-11-30 | BSD-3-Clause | >=3.10 |
  | pims | 0.7 | 2024-06-10 | BSD-3 | >=3.7 |
  | aicspylibczi | 4.0.1 | 2026-09-18 | **GPL-3.0-or-later** | – |
  | pylibCZIrw (Zeiss) | 7.0.0 | 2026-11-30 | **LGPLv3** (classifier) | 3.11–3.14 |
  | readlif | 0.6.6 | 2025-07-02 | **GPLv3** | 3.9–3.x |
  | ome-zarr | 0.21.0 | 2026-10-07 | BSD-2-Clause | >=3.12 |
  | zarr | 3.4.2 | 2026-10-27 | MIT | >=3.12 |

- bioio-czi's `requires_dist` includes `aicspylibczi>=4.0.1`. bioio-lif's `requires_dist` lists `liffile>=2026.2.16` and does **not** include readlif, so the GPL readlif dependency appears to have been dropped. — [PyPI bioio-czi](https://pypi.org/pypi/bioio-czi/json), [PyPI bioio-lif](https://pypi.org/pypi/bioio-lif/json)
- bioio-bioformats depends on `scyjava` and `bffile`, so it needs a JVM. Bio-Formats itself is GPL-2 **[unverified in this session; widely documented]**. — [PyPI bioio-bioformats](https://pypi.org/pypi/bioio-bioformats/json)
- pims has had no release since 0.7 (June 2024), which makes it effectively in maintenance mode compared with bioio/tifffile/nd2. — [PyPI pims](https://pypi.org/pypi/pims/json)
- Lazy loading **[unverified against current v4 docs; this was the API in bioio 1–3]**: `BioImage(path).dask_data` returns a lazy dask array (dims "TCZYX"). `img.get_image_dask_data("TYX", C=0, Z=0)` slices lazily. `img.physical_pixel_sizes` returns a (Z, Y, X) tuple in µm, or None when the metadata lacks it. `nd2.ND2File(path).to_dask()` / `.to_xarray()`, and `tifffile.imread(path, aszarr=True)` with `zarr.open`, give the same lazy pattern without bioio. — [bioio docs](https://bioio-devs.github.io/bioio/), [nd2 GitHub](https://github.com/tlambert03/nd2), [tifffile GitHub](https://github.com/cgohlke/tifffile)

### Inferences
- For a pipeline that will be released under MIT next to uPolar, the safest default install is: bioio + bioio-nd2 + bioio-ome-tiff + bioio-tifffile + bioio-lif + bioio-ome-zarr (all MIT/BSD). Put bioio-czi and bioio-bioformats behind an optional `[czi]` / `[bioformats]` extra and document the licence. A user can run a GPL plugin, but bundling or redistributing it inside an MIT package would bring in GPL obligations.
- tifffile and ome-zarr now require Python >=3.12, so Python 3.12 is a sensible floor, and it matches the target hardware.
- Converting each acquisition once to OME-Zarr (NGFF) gives a chunked, lazily readable intermediate. It also works as a cache for per-trap crops, and napari can open it directly.

### Gaps
- I did not read the bioio v4 changelog. It is a major version (4.0.x) and may have changed the API; check `dask_data`, `get_image_dask_data` and `physical_pixel_sizes` before coding against them.
- I did not confirm liffile's licence (it is by C. Gohlke and presumably BSD-3, like tifffile).
- I did not check pylibCZIrw's Python-3.12 wheel availability on Linux.

## Registration, drift correction and trap detection

### Takeaway
Use scikit-image `phase_cross_correlation` (BSD) for translational drift, applied to a reference frame or chained frame-to-frame with cumulative sums. Use OpenCV `matchTemplate` (Apache-2.0) to find traps from a user-supplied template of one empty trap. pystackreg is **GPL-3.0-or-later**, so keep it an optional backend only. No standard open Python package for yeast-trap detection was found; the published methods use normalised cross-correlation or fiducial template matching.

### Cited findings
- pystackreg 0.3.0 (2026-11-21) is licensed GPL-3.0-or-later. — [PyPI pystackreg](https://pypi.org/pypi/pystackreg/json)
- scikit-image 0.26.0 (2025-12-20) requires Python >=3.11. — [PyPI scikit-image](https://pypi.org/pypi/scikit-image/json)
- Kim et al. (SPIE 7798, 2010) studied yeast chambers in PDMS devices. Time-lapse images are aligned with offsets from **normalised cross-correlation (template matching within a local search)**, and the chamber is identified and cropped as a separate step. — [Kim et al. SPIE 2010](https://carpenter-singh-lab.broadinstitute.org/files/anne/files/49-Kim_ProcSPIE7798_2010.pdf)
- A bioRxiv high-density chamber-chip preprint finds cross-shaped **fiducial marks by template matching** in each field of view. It uses the fiducial centroids to correct small rotations and defines chamber ROIs from the layout's known translations. — [bioRxiv 2020.12.31.424955](https://www.biorxiv.org/content/10.1101/2020.12.31.424955v1.full.pdf)
- ViCAR is a Python/OpenCV method for landmark-free registration (rotation and translation) of microfluidic time-lapse data, built for bacteria. The code is at github.com/ghattab/vicar. — [ViCAR, PMC5449445](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC5449445/)
- DetecDiv (MATLAB) and BABY (Python, ALCATRAS traps) both work on trap-cropped regions. BABY images cells in ALCATRAS traps. — [BABY eLife 2023](https://elifesciences.org/articles/79812), [DetecDiv PMC9444243](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC9444243/)

### Inferences
- A practical design is: (1) estimate global drift per frame with `phase_cross_correlation(ref, frame, upsample_factor=10)` on a downsampled or band-passed brightfield channel; (2) on the registered reference frame, detect traps once with `cv2.matchTemplate(..., TM_CCOEFF_NORMED)` plus non-maximum suppression (peak_local_max), or let the user specify a grid; (3) crop fixed per-trap windows through time, with an optional per-trap residual registration.
- Bacterial mother-machine tools (e.g. MMHelper) are a weak fit for round yeast traps.

### Gaps
- I did not check whether BABY's code (Swain lab GitLab) exposes a reusable trap-finder.
- I did not fetch the scikit-image `phase_cross_correlation` docs page; the API recalled above is **[unverified for 0.26]**.

## Feature extraction and µm calibration

### Takeaway
`skimage.measure.regionprops_table(labels, properties=("label","centroid","area"), spacing=(dy,dx))` gives X, Y and Area per mask. With spacing set, the area comes out in physical units. Take the pixel size from bioio `physical_pixel_sizes`, nd2 `voxel_size()`, or the OME-XML `PhysicalSizeX/Y`. Keep both pixel and µm columns, because uPolar's CSV conventions should fix the units explicitly.

### Cited findings
- The CTC dataset pages list pixel sizes, for example 0.645 µm (HeLa H2B, MuSC, HSC), 0.65 µm (U373, Huh7), 0.24 µm (GOWT1) and 0.19 µm (DIC-HeLa). Real data therefore spans about 0.1–1.6 µm per pixel, and the calibration materially changes Area. — [CTC 2D datasets](https://celltrackingchallenge.net/2d-datasets/)
- **[unverified]** In recent scikit-image (>=0.20), `regionprops` accepts a `spacing` argument that scales centroid and area into physical units.

### Inferences
- Record `pixel_size_um` and `frame_interval_min` in a run manifest written next to the CSV. If the metadata has no calibration, fail loudly or require it in the YAML config.

### Gaps
- I did not verify the exact `regionprops` `spacing` semantics in 0.26 (for example, whether `centroid` is scaled or only `area`).

## Workflow and QA: napari, CLI, environments and running on a 4 GB GPU

### Takeaway
napari 0.10.0 (BSD-3) is the correction UI. micro-sam 2.0.2 (MIT) ships a napari plugin and now depends on SAM2 and Trackastra. Cellpose 4.2.x (BSD, Cellpose-SAM), btrack 0.7.0 (MIT), ultrack 0.8.0 (BSD-3) and trackastra 0.5.6 (BSD-3) are all permissively licensed. On a 4 GB RTX 3050, use micro-sam `vit_b` (or `vit_t`), tiled inference, batch size 1–4 and fp16/bf16 autocast. No source states a measured VRAM figure for these models at 4 GB, so benchmark it yourself.

### Cited findings
- Versions from PyPI on 2026-12-15 — [PyPI](https://pypi.org/):

  | Package | Version | Released | Licence |
  |---|---|---|---|
  | micro-sam | 2.0.2 | 2026-12-02 | MIT |
  | cellpose | 4.2.1.1 | 2026-06-14 | BSD |
  | stardist | 0.9.2 | 2025-12-15 | BSD-3 |
  | btrack | 0.7.0 | 2025-09-29 | MIT |
  | ultrack | 0.8.0 | 2026-08-13 | BSD-3 (Python 3.11–3.13) |
  | trackastra | 0.5.6 | 2026-09-08 | BSD-3 |
  | napari | 0.10.0 | 2026-10-30 | BSD-3 |
  | typer | 0.29.3 | 2026-11-26 | MIT |
  | traccuracy | 0.5.0 | 2026-12-01 | BSD-3 |

- micro-sam 2.0.2 dependencies are heavy. They include `sam2==1.1.0`, `segment-anything-py`, `trackastra>=0.5.3`, `torch>=2.5`, `torch-em`, `napari>=0.7.1,<0.11`, `PyQt6<6.10` (Linux), `zarr>=3`, `transformers>=4.56`, and `pydantic<2.14`. — [PyPI micro-sam](https://pypi.org/pypi/micro-sam/json)
- The cellpose 4.x core depends on `segment_anything`, torch, opencv-python-headless and tifffile. The GUI is in a `[gui]` extra (pyqt6), and `nd2` is only in `[all]`. — [PyPI cellpose](https://pypi.org/pypi/cellpose/json)
- micro-sam docs say to pass `model_type` `vit_b` or `vit_l` to speed up computation (the default is `vit_h`), possibly at some cost in quality. Tiling is supported in all annotators for large images. — [micro-sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html), [micro-sam GitHub](https://github.com/computational-cell-analytics/micro-sam)
- A Jackson Lab tutorial notes that micro-sam's tiled pipeline loads all pixel data into memory first. When several dask workers share one GPU, the VRAM must hold every model copy. — [JAX distributed micro-sam](https://thejacksonlaboratory.github.io/imaging_applications/posts/2025-02-17-distributed-micro-sam/index.html)
- Cellpose docs: `batch_size` is the number of 256×256 patches run at once on the GPU, and the advice for out-of-memory errors is to reduce `batch_size` in `model.eval` or on the CLI. — [Cellpose benchmark docs](https://cellpose.readthedocs.io/en/latest/benchmark.html), [Cellpose API](https://cellpose.readthedocs.io/en/latest/api.html)
- A Cellpose-3-era GitHub issue reports a 6 GB GPU running out of memory on a large image. — [cellpose issue #918](https://www.github.com/MouseLand/cellpose/issues/918)
- A third-party Cellpose-SAM tool doc suggests about 6 GB VRAM as a practical minimum. This is not an official figure. — [Vizgen CellposeSAM options](https://vizgen.github.io/vizgen-postprocessing/segmentation_options/cellposesam_segment.html)
- A community FP16 ONNX export of Cellpose-SAM exists, which shows that fp16 inference works. — [HF cellpose-sam-onnx](https://huggingface.co/Ballon999/cellpose-sam-onnx)

### Inferences
- **Environment:** micro-sam pins napari and PyQt6, and its own docs recommend conda/mamba **[unverified]**. Use one conda-forge/pixi environment for the GUI and SAM stack, and keep pip-only core extras (I/O, regionprops, CSV) importable without torch. A lockfile (pixi.lock or conda-lock) improves reproducibility. Install PyTorch from the CUDA wheel index that matches the driver.
- **Segmentation backends:** Running micro-sam, Cellpose and StarDist in one environment risks dependency conflicts. StarDist pulls in TensorFlow, and micro-sam pins pydantic, napari and PyQt. A plugin interface that runs each backend in its own environment or subprocess is safer.
- **4 GB VRAM recipe (inferred, needs benchmarking):** set batch size 1; wrap inference in `torch.autocast("cuda", dtype=torch.float16)` (Ampere supports bf16 too); tile 512–1024 px with a halo; use micro-sam `vit_b_lm` or `vit_t`; call `torch.cuda.empty_cache()` between backends; crop per trap first, since yeast traps are small and greatly cut the pixels processed; fall back to CPU automatically on OOM.
- **CLI:** typer (MIT) + a YAML or pydantic config, with each run writing its resolved config, package versions, git hash and model checksum next to the outputs. Napari stays the QA layer: open the label layers plus a `Tracks` layer, edit, then re-export.

### Gaps
- I found no measured peak VRAM for micro-sam (vit_b, SAM2-based) or Cellpose-SAM on a 4 GB card. This needs a local benchmark.
- I did not verify the current Cellpose-SAM default `bsize` (sources disagree between 224 and 256).
- I did not verify the napari plugin names or versions for btrack and ultrack (btrack ships a napari plugin and ultrack has a napari widget per their repos **[unverified]**).

## Evaluation metrics and tools

### Takeaway
traccuracy 0.5.0 (BSD-3, 2026-12-01) reimplements the CTC DET, LNK, TRA and branching metrics in Python. It also computes division precision, recall and F1 with a frame tolerance, CHOTA, and track-overlap metrics, and it loads CTC format directly. Use it as the main scorer. Use the official CTC Java/C++ measures for cross-checking SEG and TRA. Compute segmentation AP@IoU separately (StarDist's `matching` or a pycocotools-style evaluation, which suits LIVECell's COCO annotations).

### Cited findings
- traccuracy supports CTC DET, LNK, TRA, BC (branching correctness), AOGM with custom weights, division precision/recall/F1 with an N-frame tolerance, mitotic branching correctness, node/edge precision/recall/F1, track purity, effectiveness, fractions, complete tracks, complete tracks by length, and CHOTA. It has a `load_ctc_data` loader, builds a `TrackingGraph` from a networkx DiGraph, offers point- or mask-based matchers, and provides a CLI for the CTC metrics. — [traccuracy GitHub](https://github.com/live-image-tracking-tools/traccuracy)
- traccuracy 0.5.0 is BSD-3, released 2026-12-01. — [PyPI traccuracy](https://pypi.org/pypi/traccuracy/json)
- The official CTC measures (TRA, SEG, DET; originally C++ by Martin Maška) are in the Java repo, renamed in August 2024 from "measures" to "java-ctcmetrics". The executables are downloaded from the CTC site. — [CTC measures GitHub](https://github.com/CellTrackingChallenge/measures), [byotrack CTC docs](https://byotrack.readthedocs.io/en/latest/metrics/ctc.html)
- TRA is a normalised AOGM: 1 − min(AOGM, AOGM0)/AOGM0. — [CHOTA arXiv 2408.11571](https://arxiv.org/pdf/2408.11571)
- The YIT evaluation platform matches predicted centroids to ground-truth centroids within a maximum distance. This suits a centroid-only output like the uPolar CSV. — [yeastcells-detection-maskrcnn](https://github.com/ymzayek/yeastcells-detection-maskrcnn)

### Inferences
- The uPolar CSV (Time, X, Y, track_id, parent_id) maps directly onto a networkx DiGraph, so traccuracy's PointMatcher can score tracks and divisions without masks. Also export CTC format (`res_track.txt` + mask TIFFs) to get SEG/TRA comparable with the CTC leaderboard.
- RLS (replicative lifespan) has no standard metric. Compare the per-mother division count against DetecDiv's lifespan time series (absolute error and Kaplan–Meier curves).

### Gaps
- I could not confirm whether a separate "py-ctcmetrics" package exists.
- I did not fetch the CTC evaluation-methodology page directly.

## Public validation datasets

### Takeaway
The best small first tests on a 4 GB laptop are the CTC 2D training sets **PhC-C2DH-U373 (40 MB)**, **Fluo-C2DL-Huh7 (36 MB)**, **DIC-C2DH-HeLa (37 MB)**, **Fluo-N2DH-GOWT1 (53 MB)** and **Fluo-N2DH-SIM+ (91 MB, perfect GT)**. The CTC terms are restrictive, so do not redistribute or bundle any CTC data. For yeast, use the **DetecDiv lifespan data (CC BY 4.0, Zenodo, 2.7 GB)** for RLS/division validation and **YIT** for tracking. LIVECell (CC BY-NC 4.0) has segmentation ground truth only and no tracks. I found no fibroblast dataset with tracking GT; **C2C12 mouse myoblasts (Ker et al. 2018, CC BY 4.0)** is the closest.

### Cited findings

**Cell Tracking Challenge 2D** — [CTC 2D datasets](https://celltrackingchallenge.net/2d-datasets/)

| Dataset | Cells | Pixel size (µm) | Δt (min) | Train download |
|---|---|---|---|---|
| Fluo-N2DH-GOWT1 | GFP-GOWT1 mouse ES cells | 0.240 | 5 | 53 MB |
| Fluo-N2DL-HeLa | HeLa H2B-GFP | 0.645 | 30 | 182 MB |
| PhC-C2DH-U373 | U373 glioblastoma | 0.65 | 15 | 40 MB |
| PhC-C2DL-PSC | pancreatic stem cells | 1.6 | 10 | 124 MB |
| DIC-C2DH-HeLa | HeLa | 0.19 | 10 | 37 MB |
| BF-C2DL-MuSC | mouse muscle SCs in microwells | 0.645 | 5 | 1.2 GB |
| BF-C2DL-HSC | mouse HSCs in microwells | 0.645 | 5 | 1.6 GB |
| Fluo-N2DH-SIM+ | simulated HL60 nuclei | 0.125 | 29 | 91 MB |
| Fluo-C2DL-MSC | rat MSCs | 0.3 (0.3977) | 20 (30) | 72 MB |
| Fluo-C2DL-Huh7 | human hepatocarcinoma YFP-TIA-1 | 0.65 | 15 | 36 MB |

- In the table above, GOWT1, HeLa, U373, PSC, DIC-HeLa, MuSC, HSC and MSC also have silver reference segmentation. SIM+ is synthetic, with perfect segmentation masks. — [CTC 2D datasets](https://celltrackingchallenge.net/2d-datasets/)
- **CTC conditions of use:**
  - No CC licence is stated.
  - CTC-related use needs no consent.
  - "Public non-CTC scientific use requires explicit permission from the challenge organizers."
  - Commercial use needs permission from the organisers and the data providers.
  - "Cloning the datasets or their parts, including reference annotations, is strictly forbidden."
  - Users must cite Maška et al. Nat Methods 2023 (doi:10.1038/s41592-023-01879-y) and optionally Ulman et al. 2017 (doi:10.1038/nmeth.4473).
  - All 2D+t datasets are downloadable by anyone.

  — [CTC datasets page](https://celltrackingchallenge.net/datasets/)
- **LIVECell:**
  - About 1.6 million annotated cells across 8 cell types (A172, BT474, BV2, Huh7, MCF7, SH-SY5Y, SkBr3, SKOV3).
  - COCO-format annotations.
  - Images 1.3 GB, annotations 2.1 GB, models 15 GB.
  - Images and annotations are **CC BY-NC 4.0**; the code is MIT.
  - File names include a timestamp field, but tracking annotations are not described.
  - Images: http://livecell-dataset.s3.eu-central-1.amazonaws.com/LIVECell_dataset_2021/images.zip

  — [LIVECell GitHub](https://github.com/sartorius-research/LIVECell)
- **CTMC** (Anjum & Gurari, CVPR Workshops 2020) has more and longer sequences and more cell lines than the ISBI CTC, with mitosis annotations, a public evaluation server and challenge editions in 2021–2023. — [CTMC paper](https://openaccess.thecvf.com/content_CVPRW_2020/html/w57/Anjum_CTMC_Cell_Tracking_With_Mitosis_Detection_Dataset_Challenge_CVPRW_2020_paper.html), [CTMC project page](https://csel-web.cs.colorado.edu/~saan9732/ctmc/). I did not verify its licence, size or download terms.
- **C2C12 mouse myoblasts** (Ker et al., Sci Data 2018) has 48 phase-contrast sequences with ground-truth tracking for at least three parent cells and their descendants. The tracks include mitosis, apoptosis, and cells entering or leaving the field. It is CC BY 4.0. — [Ker et al. 2018, PMC6233481](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6233481/)
- **NIST NIH-3T3 fibroblasts:** there are reference manual segmentations of phase-contrast NIH-3T3 time-lapse sets (520×696 px, three sets × three replicates). I did not confirm tracking ground truth or a licence. As US-government work they are likely public domain **[unverified]**. — [NIST data dissemination](https://isg.nist.gov/deepzoomweb/data/dissemination)
- **DetecDiv (yeast RLS in traps):**
  - "Annotated images from yeast cell lifespans – Training set (id01)": about 200,000 brightfield images from 200 lifespans (700–1,000 frames each), BY4742.
  - Six classes (unbudded, small, large, dead, empty, clog), plus a .mat file with class time series.
  - `lifespanAnnotation.zip`, 2.7 GB, **CC BY 4.0**, published 2021-10-06; a newer version exists.
  - Separate test-set records: 5866746 (about 35k images, 50 lifespans, 647.7 MB) and 5866747.
  - A segmentation set (record 6077125) has about 1,950 brightfield images with background/mother/other masks.

  — [Zenodo 5552642](https://zenodo.org/records/5552642), [Zenodo 5866746](https://zenodo.org/record/5866746), [Zenodo 6077125](https://zenodo.org/records/6077125), [DetecDiv paper](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC9444243/)
- **YeaZ** (Dietler et al., Nat Commun 2020): training data has more than 10,000 segmented cells (phase contrast, 10,422 cells; brightfield, 3,841 cells × 6 exposures), including time courses. Downloads are on the EPFL LPBS page. Tracking uses bipartite matching. I found no licence statement. — [YeaZ paper PMC7665014](https://pmc.ncbi.nlm.nih.gov/articles/PMC7665014), [EPFL LPBS data](https://epfl.ch/labs/lpbs/data-and-software)
- **Yeast Image Toolkit (YIT)** (Versari et al., J R Soc Interface 2017): a manually curated brightfield yeast benchmark with segmentation and tracking ground truth (centroids), plus an evaluation platform. It is "freely available". — [Versari et al. PMC5332563](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC5332563/)
- **BABY** (Pietsch et al., eLife 2023): training and benchmark annotations for segmentation and tracking of yeast in ALCATRAS traps, DOI 10.7488/ds/3427 (Edinburgh DataShare). The annotations were curated starting from BABY output. — [BABY eLife](https://elifesciences.org/articles/79812)
- **Yeast cells in microstructures:** an instance-segmentation dataset (TU Darmstadt) released under MIT, with no tracking labels. — [arXiv 2304.07597](https://arxiv.org/pdf/2304.07597), [TUdatalib](https://tudatalib.ulb.tu-darmstadt.de/items/c0d7da20-0b3b-4f85-a2cd-d9819b9e1c23/full)

### Inferences
- **Suggested validation ladder for the RTX 3050:**
  1. Fluo-N2DH-SIM+ (perfect GT, 91 MB), to unit-test tracking, divisions and the CSV export.
  2. PhC-C2DH-U373 and DIC-C2DH-HeLa (phase/DIC, about 40 MB, mammalian, brightfield-like), for the label-free mammalian path.
  3. Fluo-N2DL-HeLa (many divisions), for division F1.
  4. Yeast: YIT, plus a few DetecDiv test lifespans (record 5866746, about 650 MB), for trap cropping and RLS.
  5. Later: BF-C2DL-MuSC/HSC (1.2–1.6 GB, microwells, an analogue of traps).
- LIVECell is useful only for checking per-frame segmentation AP on phase-contrast mammalian lines. It cannot validate tracking.

### Gaps
- I did not record frame counts and image sizes for the CTC sequences (they are not on the overview page).
- I did not verify CTMC's licence, size or current availability.
- I did not verify the YIT site URL, current hosting or licence.
- I found no licence for YeaZ data or for the BABY DataShare record (Edinburgh DataShare commonly uses CC BY 4.0 **[unverified]**).
- I found no public **mouse fibroblast** time-lapse dataset with tracking GT. C2C12 myoblasts and NIST NIH-3T3 segmentation are the nearest.

## Licence compatibility with MIT uPolar

### Takeaway
uPolar's MIT licence is compatible with *depending on* MIT, BSD and Apache tools: bioio core, nd2, tifffile, scikit-image, napari, micro-sam, cellpose, stardist, btrack, ultrack, trackastra, traccuracy, typer and zarr. GPL components (bioio-czi/aicspylibczi, pystackreg, readlif, Bio-Formats) must stay optional and must not be vendored. Datasets cannot be bundled at all: CTC forbids redistribution, and LIVECell is NonCommercial. Only CC BY (DetecDiv, C2C12) or MIT (yeast microstructures) data can be redistributed, with attribution.

### Cited findings
- The licences in the tables above come from the [PyPI JSON API](https://pypi.org/) on 2026-12-15.
- CTC: "cloning … including reference annotations, is strictly forbidden", and non-CTC public scientific use requires organiser permission. — [CTC datasets](https://celltrackingchallenge.net/datasets/)
- LIVECell data is CC BY-NC 4.0. — [LIVECell GitHub](https://github.com/sartorius-research/LIVECell)
- DetecDiv data is CC BY 4.0. — [Zenodo 5552642](https://zenodo.org/records/5552642)
- C2C12 data is CC BY 4.0. — [Ker et al. 2018](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6233481/)

### Inferences
- Ship download scripts that fetch datasets from their official URLs with checksums, rather than the data itself. Publishing benchmark *results* on CTC data in a paper may need the explicit organiser permission the CTC terms require, so contact the organisers early.
- Model weights have their own licences (SAM/SAM2 are Apache-2.0 per Meta **[unverified]**; micro-sam's fine-tuned weights are on BioImage.IO/Hugging Face with their own terms **[unverified]**). Record the weight licence in the run manifest.

### Gaps
- I did not verify the licences of the pretrained model weights (micro-sam `vit_b_lm`, Cellpose-SAM `cpsam`, StarDist `2D_versatile_fluo`).
- I did not verify the YeaZ, YIT, CTMC or BABY data licences.
