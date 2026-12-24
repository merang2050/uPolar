# upolar-prep: from microscopy movies to uPolar CSVs

`upolar-prep` turns a time-lapse (image folder, TIFF / OME-TIFF stack, Zeiss `.czi`, Leica `.lif`,
Nikon `.nd2`) into the CSV that the uPolar R package plots. It segments every frame with a learned model,
measures each cell, tracks cells and their divisions, flags doubtful frames and writes one CSV per region.

```
read -> drift correction -> regions (whole field / grid / traps) -> model selection -> segmentation
     -> features (X, Y, Area, intensity) -> tracking + lineage -> divisions (RLS) -> QC -> uPolar CSV
```

No intensity thresholds are used for segmentation. The default back-end is Cellpose-SAM, the most accurate model
in our benchmark. With `backend: auto` the model and its scale are instead chosen per movie from the images
themselves (see *Model selection*).

## Install

```bash
conda create -n upolar-prep python=3.12 -y && conda activate upolar-prep
pip install torch --index-url https://download.pytorch.org/whl/cu128   # or the CPU wheel
pip install -e "preprocessing[cellpose,musam2,trackastra,bioio]"
pip install -e "preprocessing[czi]"     # Zeiss .czi reader (GPLv3, optional)
```

StarDist needs TensorFlow, which conflicts with the PyTorch stack, so it runs in its own environment and is called
through a small worker script:

```bash
conda create -n stardist python=3.11 -y && conda run -n stardist pip install "tensorflow[and-cuda]==2.18.*" stardist
# then set segment.stardist_python: ~/anaconda3/envs/stardist/bin/python
```

A 4 GB GPU is enough: peak memory is about 1.5 GB for μSAM2 AIS, 1.9 GB for Cellpose-SAM and 3.2 GB for tiled μSAM2 APG.
On CPU everything still runs, but Cellpose-SAM takes minutes per 1024 px frame.

## Use

```bash
upolar-prep demo                       # synthetic movies with ground truth; checks the install
cp preprocessing/src/upolar_prep/presets/mammalian.yaml my_run.yaml   # edit io.path etc.
upolar-prep run my_run.yaml
upolar-prep plot out_mammalian/field_roi001.csv           # calls R + uPolar, writes HTML
upolar-prep families out_mammalian/field_roi001.csv --plot   # one uPolar plot per cell family
```

uPolar is clearest with a few cells around one centre, as in a yeast trap. For a field of freely moving
cells (tens of nuclei per frame, no traps), `upolar-prep families` splits a ROI into cell families: a cell
with no tracked parent plus all its descendants, kept if tracked over at least `--min-span` frames (100).
Each family gets its own uPolar CSV centred where the founder was first seen, covering only its own frames
(`--whole-movie` for frames 1..T). `families.json` lists each family's frames, cell tracks, divisions and
`edge_exits`: frames where a member track ends near the ROI border, i.e. the cell probably moved out of
the field (for example into a neighbouring tile of a whole-well scan). Set `export.families: true` to
write them during `upolar-prep run`.

Minimal configuration for a folder of frames with two channels named `..._w00.png` / `..._w01.png`:

```yaml
io:
  path: /data/movie_folder
  pattern: "*_w00.png"         # pick one channel from a folder
  frame_interval_min: 9
  pixel_size_um: 0.65          # optional; read from metadata when the file has it
register: {enabled: false}     # turn on for stage drift
segment: {backend: cellpose, min_area: 100}
link: {backend: trackastra, division_style: split}
export: {out_dir: out, prefix: movie, write_masks: true}
```

Two presets ship with the package: `mammalian.yaml` (whole field, cells that split into two daughters) and
`yeast_traps.yaml` (microfluidic traps found by template matching; budding mother keeps her identity; replicative
life span from area peaks).

The yeast preset does not use the Cellpose-SAM default. Trapped yeast cells are only ~8 px across, and on a
391-frame trap movie (Beacon-8, 104 traps) Cellpose-SAM at ×4 matched the per-frame cell counts of the earlier
HSYAA pipeline in only 55-70 % of frames on three reference traps, while μSAM2 APG at ×6 matched 81-89 %. The preset
also drops objects that lie mostly on the trap pillars (`roi.exclude_structure`, from segmenting the empty-trap
template), objects over 400 px (`segment.max_area`) and objects centred more than 10 px from the pillars
(`roi.trap_margin`, pieces of neighbouring traps at the crop edges). Expect about 1.8 min per trap for 391 frames on a 4 GB GPU.

Multi-dimensional files: `io.channel` selects the channel, `io.scene` the position / scene (`.czi`, `.lif`),
and z-stacks are reduced to 2D by `io.z_mode: max` (maximum projection) or `plane` with `io.z_plane`.

## Segmentation back-ends

| backend | model | best for |
|---|---|---|
| `cellpose` | Cellpose-SAM `cpsam_v2` (Pachitariu et al. 2025) | default; whole cells and nuclei, any modality |
| `musam2` | μSAM2 `hvit_t_cells`, AIS or APG (Archit et al. 2025) | cells in light microscopy; APG is strongest on sparse nuclei |
| `stardist` | `2D_versatile_fluo` (Schmidt et al. 2018) | round fluorescent nuclei |
| `instanseg` | `fluorescence_nuclei_and_cells` (Goldsborough et al. 2024) | nuclei + cells from multiplexed fluorescence |

Accuracy on 4 Cell Tracking Challenge datasets (gold truth, SEG score, higher is better), from
`reports/Accuracy_benchmark_CTC.md`:

| model | DIC-HeLa | GOWT1 | Fluo-HeLa | U373 | mean |
|---|---|---|---|---|---|
| Cellpose-SAM | 0.764 | 0.760 | 0.793 | 0.914 | **0.808** |
| μSAM2 APG | 0.677 | 0.821 | 0.767 | 0.636 | 0.725 |
| μSAM2 AIS | 0.626 | 0.715 | 0.732 | 0.802 | 0.719 |

## Model selection (`backend: auto`)

1. Take 8 probe frames spread over the movie (and over regions). Frames larger than 768 px are cut to the
   crop with the most image structure.
2. A pilot pass measures the median object diameter. Below 15 px, upsampled variants (×2 and ×30/d) are added,
   because the models are trained on objects of about 30 px.
3. Each candidate segments every probe frame and two noise-perturbed copies. Its score is the agreement of the
   three results (adjusted Rand index on foreground; Talks et al. 2025), set to 0 if the output is empty or
   covers more than 90 % of the image. The median over probe frames wins.
4. All scores are written to `*_manifest.json` under `segmentation_selection`.

On the CTC data this rule picks a model whose mean SEG equals always using Cellpose-SAM (0.808); the rule was tuned
on those same data, so treat it as a sanity check rather than an independent validation. Nucleus specialists are
only tried with `segment.auto_include_specialists: true`, because on whole-cell images they are consistently
wrong in a stable way and would win on agreement.

## Outputs

* `<prefix>_roiNNN.csv` (e.g. `movie_roi001.csv`): uPolar input. `Time` is 1-based with every frame present; frames without cells get one
  sentinel row (X = Y = Area = 0); `RLS` is 1 on the row of the dividing cell. Extra columns: `track_id`,
  `parent_id`, `generation`, `is_mother`, `obj_num`, `total_objs`, `ref_dist`, `time_min`, `X_um`, `Y_um`,
  `Area_um2`, `mean_intensity`, `qc_flag`.
* `<prefix>_roiNNN_legacy.csv`: the older UTC/YOLO layout, if `export.legacy_utc: true`.
* `<prefix>_roiNNN_masks.tif`: label stacks, if `export.write_masks: true`.
* `<prefix>_roiNNN_families/`: `family_fNNN.csv` (uPolar input), `family_fNNN.ref` (`x,y` for `refPoint`)
  and `families.json`, if `export.families: true` (or from `upolar-prep families`).
* `<prefix>_all.csv`, `<prefix>_manifest.json`: everything in one table; versions, settings, drift, model choice.

QC flags: `count_jump` (cell count changes by more than `qc.count_jump` between frames), `drift`, `area_outlier`,
`short_track`.

## Tests

```bash
pip install -e "preprocessing[test]" && pytest -q preprocessing/tests
```

The tests need no model or GPU. `bench/` holds the GPU memory and CTC accuracy benchmarks; the CTC data are
not redistributed (download from celltrackingchallenge.net).

## Limitations

* 2D only. Z-stacks are projected or a single plane is used; 3D segmentation and 3D tracking are not yet implemented.
* Whole-slide scans (fixed tissue, many gigapixels) need tiled processing that is not yet in the pipeline.
* Branched cells such as microglia are not segmented as whole cells by any of the pretrained models; segment nuclei
  and classify them, or fine-tune Cellpose-SAM on a few hundred annotated cells.
