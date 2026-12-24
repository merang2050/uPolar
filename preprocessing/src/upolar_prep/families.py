"""Split a tracked field into cell families, one uPolar CSV each.

uPolar reads best with a few cells around one centre (a yeast mother in its trap). A field of freely
moving cells (e.g. nuclei in a tile of a whole-well scan) has tens of cells per frame and no fixed
centre, so one plot of the whole field is unreadable. A *family* is a track with no parent plus all its
descendants; its uPolar plot follows one cell and its divisions, centred where the founder was first seen.

Each family table keeps the uPolar contract (see export.py): every Time in its range is present, frames
where no member is tracked get the sentinel row X = Y = Area = 0. By default the range is the family's
own frames, so one turn of the circle is that family's life; with whole_movie it is 1..T, so all families
share one clock. RLS is taken from the uPolar table (set by divisions.annotate).
"""
from __future__ import annotations

import json
from pathlib import Path
from typing import Optional

import pandas as pd

COLUMNS = ["Time", "X", "Y", "Area", "RLS", "track_id", "parent_id"]


def split(up: pd.DataFrame, min_span: int = 100, edge_px: float = 40.0,
          shape: Optional[tuple[int, int]] = None, whole_movie: bool = False) -> list[dict]:
    """Families from a uPolar table (one ROI). Returns dicts ordered by first frame.

    min_span: keep families whose members cover at least this many frames (first to last).
    shape: (height, width) of the ROI; a member track that ends within edge_px of its border before the
    last frame is listed in edge_exits (the cell probably left the field). None: no edge check.
    """
    real = up[(up["Area"] > 0) & up["track_id"].notna()].copy()
    if real.empty:
        return []
    real["track_id"] = real["track_id"].astype(int)
    real["parent_id"] = real["parent_id"].fillna(0).astype(int)
    T = int(up["Time"].max())
    by_t = real.sort_values("Time").groupby("track_id")
    first, last = by_t.first(), by_t.last()
    kids: dict[int, list[int]] = {}
    for t, p in first["parent_id"].items():
        if p > 0 and p in first.index:
            kids.setdefault(int(p), []).append(int(t))
    roots = [int(t) for t, p in first["parent_id"].items() if p <= 0 or p not in first.index]

    fams = []
    for r in roots:
        members, todo = [], [r]
        while todo:
            t = todo.pop()
            members.append(t)
            todo += kids.get(t, [])
        f = real[real["track_id"].isin(members)]
        start, end = int(f["Time"].min()), int(f["Time"].max())
        if end - start + 1 < min_span:
            continue
        lo, hi = (1, T) if whole_movie else (start, end)
        empty = sorted(set(range(lo, hi + 1)) - set(f["Time"].astype(int)))
        pad = pd.DataFrame({"Time": empty, "X": 0.0, "Y": 0.0, "Area": 0.0, "RLS": 0,
                            "track_id": pd.NA, "parent_id": pd.NA})
        table = pd.concat([f[COLUMNS], pad], ignore_index=True) if empty else f[COLUMNS].copy()
        table = table.sort_values(["Time", "Y", "X"]).reset_index(drop=True)
        for c in ("track_id", "parent_id"):
            table[c] = pd.array(table[c], dtype="Int64")
        table["RLS"] = table["RLS"].fillna(0).astype(int)
        s = first.loc[r]
        exits = []
        if shape is not None:
            h, w = shape
            for t in members:
                e = last.loc[t]
                if t in kids or int(e["Time"]) >= T:
                    continue
                if min(e["X"], e["Y"], w - 1 - e["X"], h - 1 - e["Y"]) <= edge_px:
                    exits.append(int(e["Time"]))
        fams.append(dict(table=table, ref=(round(float(s["X"]), 1), round(float(s["Y"]), 1)),
                         start=start, end=end, span=end - start + 1, cells=len(members),
                         divisions=int(f.loc[f["RLS"] == 1, "Time"].nunique()),
                         max_cells=int(f.groupby("Time").size().max()), edge_exits=sorted(exits)))
    fams.sort(key=lambda d: (d["start"], d["ref"]))
    for k, d in enumerate(fams, 1):
        d["id"] = f"f{k:03d}"
    return fams


def write(fams: list[dict], dest: Path | str) -> Path:
    """family_fNNN.csv (uPolar input), family_fNNN.ref ('x,y' for refPoint) and families.json."""
    dest = Path(dest)
    dest.mkdir(parents=True, exist_ok=True)
    for d in fams:
        d["table"].to_csv(dest / f"family_{d['id']}.csv", index=False)
        (dest / f"family_{d['id']}.ref").write_text(f"{d['ref'][0]},{d['ref'][1]}\n")
    index = [{k: v for k, v in d.items() if k != "table"} for d in fams]
    (dest / "families.json").write_text(json.dumps(index, indent=1))
    return dest


R_PLOT = """
.libPaths(c("~/R/library", .libPaths())); library(uPolar)
out <- normalizePath(commandArgs(TRUE)[1])
for (f in Sys.glob(file.path(out, "family_*.csv"))) {
  n <- sub("\\\\.csv$", "", basename(f)); d <- read.csv(f)
  ref <- as.numeric(strsplit(readLines(sub("\\\\.csv$", ".ref", f)), ",")[[1]])
  invisible(capture.output(p <- uPolar(d, refPoint=ref, title=n, refLine=40, Area=TRUE, aAdjust=0.012,
                                       track=TRUE, RLS=TRUE)))
  htmlwidgets::saveWidget(p, file.path(out, paste0(n, ".html")), selfcontained=FALSE, libdir="lib")
}
"""
