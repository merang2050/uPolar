"""Command line: `upolar-prep run CONFIG`, `upolar-prep demo OUTDIR`, `upolar-prep plot CSV`."""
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


if __name__ == "__main__":
    app()
