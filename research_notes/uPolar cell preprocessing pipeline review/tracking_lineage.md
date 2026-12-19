# Cell tracking, lineage reconstruction and division detection for 2D time-lapse (uPolar preprocessing)

Research date: 2026-12-15. About 16 tool calls (web search and fetch). Where a fact comes from prior knowledge and was not checked against a source in this session, it is listed under **Gaps** and marked UNVERIFIED.

## Q1. Tool-by-tool comparison (authors, venue, DOI, repo, licence, pip, maintenance, divisions, speed)

### Takeaway
**Default: Trackastra.** It is pip-installable, BSD-3 licensed and ships pretrained 2D models. Its `greedy` linker handles divisions and needs no solver. It won the 2024 Cell Tracking Challenge linking track. It also works inside micro-sam, napari and TrackMate, and takes the (imgs, masks) arrays any segmenter produces.
**Fallback: LapTrack.** It is classic LAP tracking (gap closing plus a splitting cost), CPU-only, with no deep learning and tunable metrics. **btrack** is a second fallback, offering Bayesian motion models with MIT licence and a Rust core.
**Ultrack** suits the case where segmentation is uncertain, because it selects among segmentation hypotheses with an ILP. It is heavier (Gurobi is recommended).
**TrackMate 7** is GPL-3 and Java/Fiji. It is best kept as a reference or GUI baseline rather than a dependency of a Python pipeline.

### Cited Findings

**Trackastra**
- Gallusser B. & Weigert M. (EPFL). "Trackastra: Transformer-based cell tracking for live-cell microscopy." ECCV 2024, LNCS vol. 15134, pp. 467–484, DOI 10.1007/978-3-031-73116-7_27, arXiv:2405.15700 (v1 24 May 2024, v2 24 Jul 2024). — [arXiv](https://arxiv.org/abs/2405.15700); [TU Dresden record](https://fis.tu-dresden.de/portal/en/publications/trackastra(593740fb-4647-4db8-9635-307ea700ebfa).html)
- Method: a transformer learns pairwise cell associations within a temporal window. The architecture explicitly accounts for dividing cells and works with simple greedy linking. — [arXiv](https://arxiv.org/abs/2405.15700v2)
- Repo github.com/weigertlab/trackastra. BSD-3-Clause licence. Python 3.10+. Install with `pip install trackastra` or conda-forge. Extras: `[fast]`, `[train]`, and `[etultra]` (SAM2 features). — [GitHub](https://github.com/weigertlab/trackastra)
- Pretrained models include `general_2d` and `general_2d_w_SAM2_features`, the latter suggested for data such as bacteria. The SAM2 model is "slow on CPU" and a GPU is recommended. The CTC model is distributed as a Docker image. — [GitHub](https://github.com/weigertlab/trackastra)
- Linking modes:
  - `greedy_nodiv`: fast, no divisions.
  - `greedy`: fast, handles divisions, no extra dependencies.
  - `ilp`: slower but more accurate. Uses `motile` with SCIP, or Gurobi if a licence is found.
  — [GitHub](https://github.com/weigertlab/trackastra)
- Input is two arrays of shape `time,(z),y,x`: images and instance masks. A CLI (`trackastra track`) reads TIF series. Device can be automatic, cuda, mps or cpu. Exports: CTC format (`graph_to_ctc`), GEFF zarr (`write_to_geff`), napari tracks (`graph_to_napari_tracks`). — [GitHub](https://github.com/weigertlab/trackastra)
- Won the 7th Cell Tracking Challenge (ISBI 2024), which focused on generalizable cell linking. This is the project's own claim. — [GitHub](https://github.com/weigertlab/trackastra); [PyPI](https://pypi.org/project/trackastra/0.5.2/)
- Integrations:
  - napari-trackastra plugin. — [PyPI](https://pypi.org/project/napari-trackastra/)
  - Available as a tracker in Fiji TrackMate. — [GitHub](https://github.com/weigertlab/trackastra)
  - micro-sam's automatic tracking requires Trackastra in the same environment ("If you use automatic tracking, please also cite Trackastra"). — [micro-sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html)
- The repo page showed no release dates (the Releases section was empty in the capture) but had a 2026 copyright footer. This suggests the project is active, but I could not confirm a date. — [GitHub](https://github.com/weigertlab/trackastra)

**Ultrack**
- Bragantini J. et al. (Royer lab, CZ Biohub). Method papers:
  - ECCV 2024, "Large-Scale Multi-Hypotheses Cell Tracking Using Ultrametric Contours Maps" (arXiv:2308.04526).
  - bioRxiv "Ultrack: pushing the limits of cell tracking across biological scales".
  - A Nature Methods paper, a companion to inTRACKtive, is reported only via a LinkedIn post (see Gaps).
  — [GitHub](https://github.com/royerlab/ultrack); [arXiv](https://arxiv.org/abs/2308.04526v2); [ECCV pdf](https://www.ecva.net/papers/eccv_2024/papers_ECCV/papers/10114.pdf); [LinkedIn post](https://nl.linkedin.com/in/teunhuijben)
- Method: multi-hypothesis segmentation plus integer linear programming, selecting segments and links jointly. It handles 2D, 3D and multichannel data. Intermediate results are stored in an SQL database. Gurobi is optional but "recommended for best performance". BSD-3. `pip install ultrack`. Integrates with Fiji, napari and SLURM. — [GitHub](https://github.com/royerlab/ultrack)
- Self-reported (LinkedIn): more than 2x fewer manual corrections on a 500-frame dataset, and TRA up to 0.9989. — [LinkedIn](https://nl.linkedin.com/in/teunhuijben) (UNVERIFIED against the paper)
- An official tutorial shows 2D tracking with Ultrack plus MicroSAM. — [Ultrack docs](https://royerlab.github.io/ultrack/examples/micro_sam/micro_sam_tracking.html)

**LapTrack**
- Fukai Y.T. & Kawaguchi K. "LapTrack: linear assignment particle tracking with tunable metrics." Bioinformatics 39(1):btac799, published 10 Dec 2022 (often cited as 2023). DOI 10.1093/bioinformatics/btac799. PMID 36495181. bioRxiv 10.1101/2022.10.05.511038. — [OUP](https://academic.oup.com/bioinformatics/article/39/1/btac799/6887138); [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9825786)
- A linear-assignment tracker that accepts arbitrary cost functions and inputs, supports parallel parameter tuning and preserves ground-truth tracks. On PyPI as `laptrack`, with docs on readthedocs. — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9825786); [PyPI](https://pypi.org/project/laptrack); [docs](https://laptrack.readthedocs.io/)

**btrack**
- Ulicna K., Vallardi G., Charras G., Lowe A.R. (2021), Frontiers in Computer Science, DOI 10.3389/fcomp.2021.734559. Also Bove et al. 2017, MBoC, DOI 10.1091/mbc.E17-06-0368. — [GitHub](https://github.com/quantumjot/btrack)
- MIT licence. `pip install btrack`. The core is now Rust (PyO3), not C++, so building from source needs a Rust toolchain. Tracklets are built first, then hypotheses (including divisions) are scored heuristically to find a global solution. napari integration includes the "arboretum" lineage-graph plugin. At capture time there were 51 open issues and 6 open PRs. — [GitHub](https://github.com/quantumjot/btrack)

**TrackMate 7**
- Ershov D. et al. "TrackMate 7: integrating state-of-the-art segmentation algorithms into tracking pipelines." Nat Methods 19, 829–832 (2022), DOI 10.1038/s41592-022-01507-1. — [Nature](https://www.doi.org/10.1038/s41592-022-01507-1)
- Integrates Cellpose, StarDist (built-in and custom models), ilastik, Weka and MorphoLibJ. GPL-3.0. Updated through Fiji. — [Springer Nature community](https://communities.springernature.com/posts/trackmate-v7-cell-tracking-for-everyone-with-almost-everything); [Turku repository](https://research.utu.fi/converis/portal/detail/Publication/175931238)
- Has "interoperability tools with MATLAB, Python and Icy" and scripting. I found no specifics of a Python API. — [search summary of utupub pdf](https://www.utupub.fi/bitstreams/6dff9e74-d21c-4ebd-b975-9fa2026a758b/download)
- The TrackMate/Mastodon plugin is the baseline on the official CTC Cell Linking Benchmark page. — [CTC CLB results](https://celltrackingchallenge.net/latest-clb-results/)

**EmbedTrack (joint segmentation and tracking)**
- Löffler K. & Mikut R. (KIT). IEEE Access 10:77147–77157 (2022), DOI 10.1109/ACCESS.2022.3192880. A single CNN predicts offset embeddings and clustering bandwidths for simultaneous segmentation and tracking. Team KIT-Loe-GE, later KIT-GE(4), reported "several state-of-the-art results on 2D datasets" of the CTC. — [arXiv](https://arxiv.org/abs/2204.10713v2); [GitHub](https://github.com/kaloeffler/EmbedTrack)
- A 2024 paper describes it as state-of-the-art and end-to-end learnable from existing data. — [arXiv 2403.15011](https://arxiv.org/pdf/2403.15011)

**SAM2-based propagation tracking**
- Chen Z., Edgü M., Jin E., Stegmaier J. (RWTH Aachen). "Segment Anything for Cell Tracking", arXiv:2509.09943 (Sept 2025). Code at github.com/zhuchen96/sam4celltracking. — [arXiv](https://arxiv.org/html/2509.09943v1)
  - Zero-shot: crops around each mask, prompts SAM2 with a box and points, and checks overlap with the previous frame.
  - Divisions: two masks at frame t linking to the same mask at t-1 count as a mitosis.
  - CTC result: LNK top-3 on average over 13 datasets, BIO weaker. The authors blame ID switches from the local frame-to-frame design.
  - Runtime: about 1 hour for 200 frames with ~100 cells, on an RTX 4090 with the sam2.1_hiera_l checkpoint.
- CellSam2 (github.com/gcharvin/CellSam2, Charvin lab) adapts SAM2 for cell segmentation and tracking with division events. Output is CTC format only. — [GitHub](https://github.com/gcharvin/CellSam2) (details from search summary only)
- micro-sam: its napari tools cover 2D, 3D and tracking. Automatic tracking depends on Trackastra. Release notes mention a better mask-propagation heuristic for interactive tracking. — [micro-sam docs](https://computational-cell-analytics.github.io/micro-sam/micro_sam.html); [PyPI](https://pypi.org/project/micro-sam/)

**traccuracy (metrics)**
- `pip install traccuracy`. Latest PyPI version in search results was 0.4.3. — [PyPI](https://pypi.org/project/traccuracy)
- Implements CTC-style metrics plus DivisionMetrics (division precision, recall and F1, with a `frame_buffer` tolerance). Matchers include PointMatcher. Division metrics assume dense ground truth. — [docs](https://traccuracy.readthedocs.io/en/stable/)
- CHOTA is a newer higher-order tracking metric. — [arXiv 2408.11571](https://arxiv.org/pdf/2408.11571)

**Cell-ACDC**
- Padovani F. et al. BMC Biology, Aug 2022, DOI 10.1186/s12915-022-01372-6. Repo SchmollerLab/Cell_ACDC, on PyPI as `cellacdc`. A GUI Python framework for segmentation, tracking and cell-cycle annotation. — [BMC Biol](https://link.springer.com/article/10.1186/s12915-022-01372-6); [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9356409); [libraries.io](https://libraries.io/pypi/cellacdc)
- When a new cell appears, a cost-optimisation routine assigns it to a predicted mother. Users correct by drag and drop. Division annotation updates generation number and cell-cycle stage for mother and daughter. Integrates YeaZ and "delta" models. — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9356409)

**BABY (budding yeast)**
- Pietsch J.M.J. et al., Swain lab. "Determining growth rates from bright-field images of budding cells through identifying overlaps." eLife 2023;12:e79812. Note this is eLife, not BMC Biology.
- Uses machine learning to track cells, assign lineages and estimate growth rates from bright field. It separates overlapping cells by size and assigns buds to mothers by detecting bud necks. Used with ALCATRAS microfluidic traps. Code at git.ecdf.ed.ac.uk/swain-lab/baby.
— [eLife](https://elifesciences.org/articles/79812)

**DetecDiv (yeast replicative lifespan)**
- Aspert T., Hentsch D., Charvin G. eLife 2022 (article 79519, PMID 35976090).
- A CNN classifies each trap image (bright field) by cell state over time. State changes mark new generations, and a "dead" class marks the end of lifespan. It reconstructs replicative lifespan (RLS) automatically and works across imaging platforms and trap geometries.
- The authors caution that misclassifying a single frame can badly compromise RLS accuracy.
— [eLife](https://elifesciences.org/articles/79519); [PMC](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC9444243/)

### Inferences
- **Fit for uPolar's CSV.** The columns Time, X, Y, Area, track_id, parent_id and division come straight from the CTC "res_track.txt" convention (L B E P: label, begin, end, parent). Trackastra (`graph_to_ctc`), Ultrack, LapTrack and btrack can all produce lineage graphs, so one adapter from a CTC or networkx graph to the CSV would cover all of them.
- **Hardware.** On a 4 GB RTX 3050 or CPU, Trackastra `general_2d` with `greedy` should be practical, because it is a small transformer operating on detections. The SAM2-feature variant and SAM2-propagation trackers are GPU-heavy: about 1 h per 200 frames even on a 24 GB 4090.
- **Licences.** TrackMate is GPL-3, while Trackastra and Ultrack are BSD-3 and btrack is MIT. Calling TrackMate (for example via pyimagej) would add a JVM dependency and GPL considerations. That argues for keeping it as a validation baseline, not the default.

### Gaps
- **Ultrack Nature Methods** DOI, date and abstract were not found. Its existence rests only on a LinkedIn post.
- **trackpy** (Allan et al., soft-matter; Crocker & Grier 1996 J Colloid Interface Sci): no source fetched. UNVERIFIED from prior knowledge: BSD licence, pip-installable, a particle linker with no native division handling. Poor fit for lineage.
- **CellTracker, CellSAM tracking (Israel et al., Van Valen lab), DeLTA / DeLTA 2.0** (Lugagne 2020 and O'Connor 2022, PLoS Comput Biol; mother-machine bacteria): not checked this session. UNVERIFIED.
- **Release versions and dates** for Trackastra, btrack and Ultrack were not visible on the fetched pages.
- **TrackMate Python access:** there is no verified documentation of a Python API (pyimagej or Jython scripting are assumed routes).
- **Memory and speed benchmarks** comparing these trackers on the same hardware: none found.

## Q2. Cell Tracking Challenge: metrics and top 2D methods

### Takeaway
The CTC (Maška et al. 2023) ranks trackers by TRA/SEG (Cell Tracking Benchmark) and, since 2024, by LNK/BIO in a linking-only Cell Linking Benchmark. Trackastra (EPFL-CH) won the 2024 generalizable-linking edition. The per-dataset leaderboard tables are images or an xlsx file and could not be extracted, so no per-dataset ranking is verified.

### Cited Findings
- Maška M., Ulman V., …, Ortiz-de-Solórzano C. "The Cell Tracking Challenge: 10 years of objective benchmarking." Nat Methods 20(7):1010–1020, published online 18 May 2023, DOI 10.1038/s41592-023-01879-y. CC BY 4.0. — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC10333123)
  - The Cell Tracking Benchmark (CTB) scores SEG and TRA. The Cell Segmentation Benchmark (CSB, since 2019) scores SEG and DET. Overall measures are OP_CTB and OP_CSB.
  - The paper classifies methods by linking strategy: SegLnk/DetSegLnk (link after segmentation), DetLnkSeg, and Seg&Lnk (joint).
  - U-Net variants were among the top segmenters.
- The earlier report is Ulman et al., Nat Methods 14:1141–1152 (2017), DOI 10.1038/nmeth.4473. — [PMC](https://pmc.ncbi.nlm.nih.gov/articles/PMC10333123)
- The ISBI 2024 (7th) edition introduced a linking-only Cell Linking Benchmark. Task 3 was generalizable solutions across 13 preselected datasets. Task 4 was dataset-specific solutions. — [Zenodo CTC 2024](https://zenodo.org/doi/10.5281/zenodo.10687041)
- The CLB results page (last update 2026-11-06) ranks by OP_CLB, LNK and BIO. The TrackMate/Mastodon baseline is shown. Recent submissions include "AC (11)" (generalizable, 2026-11-06) and "CZB-US" (2026-10-26). Full scores are in public.celltrackingchallenge.net/documents/CellLinkingBenchmark.xlsx. — [CTC CLB results](https://celltrackingchallenge.net/latest-clb-results/)
- In the SAM2 cell-tracking paper's comparison on 2D CTC sets (Fluo-N2DH-GOWT1, PhC-C2DL-PSC, Fluo-C2DL-MSC), the top-ranked competitors were KTH-SE, EPFL-CH (Trackastra), SIAT-CN, PAST-FR and MON-AU. — [arXiv 2509.09943](https://arxiv.org/html/2509.09943v1)

### Inferences
- **What to optimise.** For uPolar, a linking-only benchmark (LNK/BIO) is the relevant one, because segmentation is done upstream by μSAM2, Cellpose-SAM or StarDist. Trackastra's win there is directly relevant.
- **Possible newcomer.** CZB-US is plausibly a CZ Biohub entry (perhaps Ultrack-related). This is a guess and UNVERIFIED.

### Gaps
- Per-dataset top methods and scores for Fluo-N2DH-GOWT1, PhC-C2DL-PSC, DIC-C2DH-HeLa, Fluo-N2DL-HeLa, BF-C2DL-HSC and BF-C2DL-MuSC: the leaderboard is image or xlsx only and was not parsed.
- Exact definitions of the CT, TF, BC(i) and CCA biological measures that make up BIO were not fetched. UNVERIFIED from prior knowledge: CT is complete tracks, TF is track fractions, BC(i) is branching correctness within i frames, and CCA is cell-cycle accuracy.

## Q3. Division detection and yeast mother–daughter assignment

### Takeaway
There are three families:
1. **Linking-based.** One parent links to two children in a graph, scored by cost or ILP. Used by Trackastra greedy/ilp, LapTrack splitting cost, btrack hypotheses, Ultrack and the SAM2 tracker.
2. **Classifier-based.** Per-frame or per-trap CNN state classification, as in DetecDiv.
3. **Morphology/learned bud-neck detection** for budding yeast, as in BABY and Cell-ACDC's cost-based mother–bud assignment.

Budding yeast needs a different notion of division: the mother persists, the bud is a new track, and division is a cytokinesis event. Symmetric mammalian mitosis instead ends the parent track and starts two daughters.

### Cited Findings
- Trackastra's transformer "accounts for dividing cells". Its `greedy` and `ilp` modes produce divisions; `greedy_nodiv` does not. — [GitHub](https://github.com/weigertlab/trackastra)
- The SAM2 tracker flags mitosis when two masks at t map to the same mask at t-1, keeping the two closest. Its BIO metric was weaker due to ID switches. — [arXiv 2509.09943](https://arxiv.org/html/2509.09943v1)
- btrack scores division hypotheses heuristically after building tracklets. — [GitHub](https://github.com/quantumjot/btrack)
- For budding yeast the bud must be linked to its mother and the time of division determined. Cell-ACDC triggers automatic cost-optimised mother assignment when a new cell appears, then updates generation numbers. — [PMC Cell-ACDC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9356409)
- BABY assigns buds to mothers by locating bud necks and handles overlaps between bud and mother. — [eLife BABY](https://elifesciences.org/articles/79812)
- DetecDiv counts generations from changes in the classified cell state over time, without explicit segmentation or tracking of daughters. The "dead" class ends the lifespan. — [eLife DetecDiv](https://elifesciences.org/articles/79519)
- traccuracy DivisionMetrics provides division F1 with a frame tolerance, useful for validating any division detector. — [traccuracy docs](https://traccuracy.readthedocs.io/en/stable/)

### Inferences
- **Yeast in traps (uPolar case b).** Set track_id for the persistent mother. For each daughter emergence, set division = 1 on the mother's row at the bud-separation frame, and optionally give the short-lived daughter a new track_id with parent_id = mother.
- **How to get the yeast signal.** Generic Trackastra may model a budding event as a parent ending and two children starting, which is wrong for a persisting mother. A simple heuristic is likely more robust for RLS counts:
  - The mother is the largest or oldest object nearest the trap centre.
  - A new object adjacent to the mother counts as a bud or daughter event.
  - Optionally add DetecDiv-style classification.
  This is an inference that needs validation on real data.
- **Mammalian cells (case a).** Linking-based division (Trackastra greedy, or ilp if SCIP is available) maps directly to parent_id. Add a post-hoc sanity filter: daughters roughly half the parent's area and close to the parent's last position.

### Gaps
- No head-to-head evaluation of mitosis-classifier methods versus linking-based division detection on 2D data was found this session.
- Whether Trackastra's pretrained `general_2d` handles budding-yeast mother persistence correctly is untested and unknown.

## Q4. Which method for small-N yeast traps vs dense migrating mammalian cells

### Takeaway
- **Yeast traps.** With few cells, short distances and a persistent mother, a simple IoU or Hungarian (LAP) linker such as LapTrack, plus a custom mother–bud rule (Cell-ACDC/BABY style), is enough and is CPU-trivial. DetecDiv-style classification is the specialised route for RLS.
- **Dense migrating, dividing mammalian cells.** Trackastra (default) is the learned, division-aware option. Use Ultrack when segmentation is ambiguous. LapTrack or btrack are the CPU fallbacks.

### Cited Findings
- Cell-ACDC and BABY are purpose-built for budding-yeast mother–bud lineage. — [PMC Cell-ACDC](https://pmc.ncbi.nlm.nih.gov/articles/PMC9356409); [eLife BABY](https://elifesciences.org/articles/79812)
- DetecDiv works across trap geometries and imaging platforms for RLS, and is orders of magnitude faster than manual annotation. — [eLife DetecDiv](https://elifesciences.org/articles/79519)
- Trackastra is general-purpose, needs no parameter tuning in napari, and won the generalizable-linking CTC. — [GitHub](https://github.com/weigertlab/trackastra)
- Ultrack is designed for segmentation uncertainty and scales up to terabyte data. — [GitHub](https://github.com/royerlab/ultrack)
- LapTrack's tunable cost functions allow custom features such as area or overlap. — [PMC LapTrack](https://pmc.ncbi.nlm.nih.gov/articles/PMC9825786)
- The SAM2 zero-shot tracker is too slow for the target hardware: about 1 h per 200 frames on a 24 GB GPU. — [arXiv 2509.09943](https://arxiv.org/html/2509.09943v1)

### Inferences
- **Recommended pipeline.**
  1. Segment.
  2. Run Trackastra (`general_2d`, `greedy`; `ilp` optional).
  3. Convert the CTC graph to the CSV columns (Time, X, Y, Area, track_id, parent_id, division).
  4. Apply a mode switch "yeast_trap" that runs a LapTrack/IoU linker plus a mother-persistence rule.
  5. Validate with traccuracy (LNK and DivisionMetrics) on a small hand-annotated subset.
- **Fallback chain.** If torch or a GPU is unavailable, use LapTrack (pure CPU, with a splitting cost for divisions), then btrack.

### Gaps
- No published benchmark of Trackastra versus LapTrack or btrack on yeast-trap data was found.
- Memory footprint on a 4 GB GPU has not been measured for any tool.
