# Step 1. Draw a PDM sample from a fictional beneficiary frame.
# Two rules are shown: a statistical sample size, and a fixed coverage share
# (for example 95% of paid households) allocated across zones.
source("R/generate-synthetic-data.R")
source("R/sampling.R")
dir.create("data", showWarnings = FALSE); dir.create("outputs", showWarnings = FALSE)

frame <- make_frame()
write.csv(frame, "data/synthetic-beneficiary-frame.csv", row.names = FALSE)

n_stat <- sample_size_proportion(nrow(frame), p = 0.5, margin = 0.05, deff = 1.5, nonresponse = 0.10)
n_cov <- ceiling(0.95 * nrow(frame))
cat("Frame:", nrow(frame), "| statistical sample:", n_stat, "| 95% coverage target:", n_cov, "\n")

sel <- select_stratified(frame, "zone", n_stat, seed = 2026)
write.csv(sel$log, "outputs/sampling-allocation-by-zone.csv", row.names = FALSE)
write.csv(sel$frame[, c("case_id", "site", "zone", "selection", "draw_order")],
          "outputs/sampling-selection-log.csv", row.names = FALSE)
cat("Primary households selected:", sum(sel$frame$selection == "Primary"), "\n")
