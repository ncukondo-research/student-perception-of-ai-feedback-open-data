# Reproduce the quantitative results of the paper from the data in data/quantitative/.
# Run from the repository root:  Rscript analysis/run_analysis.R
# Required packages: dplyr, readr, tidyr, lmerTest, ggplot2, ordinal (flextable, scales and grid only for the manuscript tables and figures)

Sys.setenv(STUDY4_ROOT = getwd(), STUDY4_DATA_DIR = file.path(getwd(), "data", "quantitative"))
source(file.path("analysis", "study4.R"))

res <- analyse_study4()
cat("Students:", res$n$students, " intervention:", res$n$intervention,
    " control:", res$n$control, "\n")
cat("Raters:", res$n$raters, " ratings:", res$n$ratings, " weekly logs:", res$n$logs, "\n\n")

cat("Difference between the groups in the change from week 1 to week 4 (intervention minus control)\n")
for (o in names(DOMAINS)) cat(sprintf("  %-10s %s\n", o, report(res, o)))
for (o in names(TEXT_MEASURES)) cat(sprintf("  %-26s %s\n", o, report(res, o, "text")))

cat("\nEntry timing: difference in change of the documentation rate, weeks 2 to 4 vs week 1\n")
tm <- entry_timing()
for (w in 2:4) cat(sprintf("  week %d  %s\n", w, timing_diff(tm, w)))
