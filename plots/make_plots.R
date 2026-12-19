# Regenerate: from the repo root, run  Rscript plots/make_plots.R plots
.libPaths(c("~/R/library", .libPaths()))
library(uPolar)
out <- commandArgs(TRUE)[1]
tp51 <- read.csv("data/BC8_tp51.csv")
tp51 <- data.frame(Time = tp51$time_num, X = tp51$obj_X, Y = tp51$obj_Y, Area = tp51$area)
runs <- list(
  tp10_xy   = list(d=read.csv("data/BC8_tp10_TpTmXY.csv"),        a=list(refLine=40)),
  tp10_area = list(d=read.csv("data/BC8_tp10_TpTmXYArea.csv"),    a=list(refLine=40, Area=TRUE, aAdjust=0.1)),
  tp10_rls  = list(d=read.csv("data/BC8_tp10_TpTmXYAreaRLS.csv"), a=list(refLine=40, Area=TRUE, aAdjust=0.1, track=TRUE, RLS=TRUE)),
  tp51      = list(d=tp51,                                        a=list(refLine=40, Area=TRUE, aAdjust=0.1, track=TRUE)),
  tp98      = list(d=read.csv("data/BC8_tp98_TmXYArea.csv"),      a=list(refLine=40, Area=TRUE, aAdjust=0.1)),
  mouse     = list(d=read.csv("data/mouse_37Im_TmXYArea.csv"),    a=list(Area=TRUE, aAdjust=0.05, track=TRUE))
)
for (n in names(runs)) {
  invisible(capture.output(p <- do.call(uPolar, c(list(df=runs[[n]]$d, title=n), runs[[n]]$a))))
  htmlwidgets::saveWidget(p, file.path(out, paste0("plot_", n, ".html")), selfcontained=FALSE, libdir="lib")
  cat(n, "ok:", nrow(runs[[n]]$d), "rows,", length(unique(runs[[n]]$d$Time)), "frames\n")
}
