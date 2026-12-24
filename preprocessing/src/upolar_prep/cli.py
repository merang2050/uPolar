"""Command line: `upolar-prep run CONFIG`, `upolar-prep demo OUTDIR`, `upolar-prep plot CSV`,
`upolar-prep families CSV`."""
from __future__ import annotations

import shutil
import subprocess
from pathlib import Path

import typer

app = typer.Typer(add_completion=False, help="Preprocess time-lapse microscopy into uPolar CSVs.")


@app.command()
def run(config: Path = typer.Argument(..., help="YAML run configuration")):
    """Run the full pipeline described by CONFIG."""
    from .config import load_config
    from .pipeline import run as run_pipeline
    run_pipeline(load_config(config))


@app.command()
def demo(outdir: Path = typer.Argument(Path("upolar_demo")),
         backend: str = typer.Option("auto", help="auto | cellpose | musam2 | instanseg | stardist")):
    """Write synthetic yeast-trap and mammalian movies with configs, then run both."""
    import imageio.v3 as iio
    import tifffile
    import yaml
    from . import synthetic
    from .config import load_config
    from .pipeline import run as run_pipeline

    outdir.mkdir(parents=True, exist_ok=True)
    stack, gt = synthetic.yeast_traps()
    tifffile.imwrite(outdir / "yeast_traps.tif", stack)
    iio.imwrite(outdir / "trap_template.tif", synthetic.trap_template())
    y = yaml.safe_load(open(Path(__file__).parent / "presets" / "yeast_traps.yaml"))
    y["io"]["path"] = "yeast_traps.tif"
    y["roi"]["template_path"] = "trap_template.tif"
    y["segment"]["backend"] = backend
    y["export"]["out_dir"] = "out_yeast"
    (outdir / "yeast_traps.yaml").write_text(yaml.safe_dump(y, sort_keys=False))
    run_pipeline(load_config(outdir / "yeast_traps.yaml"))
    print("ground-truth division frames (1-based):", {k: [f + 1 for f in v] for k, v in gt["divisions"].items()})

    stack, gt = synthetic.mammalian()
    tifffile.imwrite(outdir / "mammalian.tif", stack)
    m = yaml.safe_load(open(Path(__file__).parent / "presets" / "mammalian.yaml"))
    m["io"]["path"] = "mammalian.tif"
    m["segment"]["backend"] = backend
    m["export"]["out_dir"] = "out_mammalian"
    (outdir / "mammalian.yaml").write_text(yaml.safe_dump(m, sort_keys=False))
    run_pipeline(load_config(outdir / "mammalian.yaml"))
    print("ground-truth divisions (frame 1-based, parent):", [(f + 1, p) for f, p in gt["divisions"]])


@app.command()
def plot(csv: Path, out: Path = typer.Option(None, help="HTML output (default: CSV name .html)"),
         area: bool = True, rls: bool = True, track: bool = True,
         ref_line: float = typer.Option(None, help="uPolar refLine"),
         ref_point: str = typer.Option(None, help="uPolar refPoint as 'x,y'"),
         a_adjust: float = 0.3):
    """Render a CSV with the uPolar R package (needs R with uPolar, plotly, htmlwidgets installed)."""
    if not shutil.which("Rscript"):
        raise typer.Exit("Rscript not found")
    out = out or csv.with_suffix(".html")
    rp = f"c({ref_point})" if ref_point else "NULL"
    rl = "NULL" if ref_line is None else str(ref_line)
    r = (f'.libPaths(c("~/R/library", .libPaths())); library(uPolar); df <- read.csv("{csv}"); '
         f'invisible(capture.output(p <- uPolar(df, refPoint={rp}, title="{csv.stem}", refLine={rl}, '
         f'Area={"TRUE" if area else "FALSE"}, aAdjust={a_adjust}, track={"TRUE" if track else "FALSE"}, '
         f'RLS={"TRUE" if rls else "FALSE"}))); '
         f'htmlwidgets::saveWidget(p, "{out.resolve()}", selfcontained=FALSE, libdir="lib")')
    subprocess.run(["Rscript", "-e", r], check=True)
    print(out)



@app.command("families")
def families_cmd(csv: Path = typer.Argument(..., help="uPolar CSV of one ROI from `upolar-prep run`"),
                 out: Path = typer.Option(None, help="output folder (default: <csv name>_families)"),
                 min_span: int = typer.Option(100, help="keep families tracked over at least this many frames"),
                 edge_px: float = typer.Option(40.0, help="a track ending this close to the border left the field"),
                 size: str = typer.Option(None, help="ROI 'height,width' in px for the edge check "
                                                     "(default: from the run's manifest)"),
                 whole_movie: bool = typer.Option(False, help="cover frames 1..T instead of each family's own"),
                 plot: bool = typer.Option(False, help="also draw each family with the uPolar R package")):
    """Split one ROI into cell families (a cell and all its descendants), one uPolar CSV each."""
    import json
    import pandas as pd
    from . import families

    up = pd.read_csv(csv)
    shape = None
    if size:
        shape = tuple(int(v) for v in size.split(","))
    else:
        roi_id = int(up["trap_num"].iloc[0]) if "trap_num" in up and len(up) else None
        for m in sorted(csv.parent.glob("*_manifest.json")):
            for r in json.loads(m.read_text()).get("rois", []):
                if r.get("roi") == roi_id:
                    y0, x0, y1, x1 = r["box_yxyx"]
                    shape = (y1 - y0, x1 - x0)
        if shape is None:
            print("no manifest with this ROI's size: edge exits are not checked (pass --size)")
    out = out or csv.parent / f"{csv.stem}_families"
    fams = families.split(up, min_span, edge_px, shape, whole_movie)
    families.write(fams, out)
    print(f"{len(fams)} families tracked over >= {min_span} frames, "
          f"{sum(d['divisions'] > 0 for d in fams)} with a division -> {out}")
    if plot and fams:
        if not shutil.which("Rscript"):
            raise typer.Exit("Rscript not found")
        subprocess.run(["Rscript", "-e", families.R_PLOT, str(out)], check=True)


if __name__ == "__main__":
    app()
