# Step 3. Compare two PDM rounds indicator by indicator: difference in percentage
# points with a 95% CI and a two-proportion test.
source("R/generate-synthetic-data.R")
source("R/indicators.R")
dir.create("data", showWarnings = FALSE); dir.create("outputs", showWarnings = FALSE)

frame <- if (file.exists("data/synthetic-beneficiary-frame.csv")) read.csv("data/synthetic-beneficiary-frame.csv") else make_frame()
r1 <- if (file.exists("data/synthetic-pdm-round1.csv")) read.csv("data/synthetic-pdm-round1.csv") else
  make_round(frame[sample(nrow(frame), 400), ], "Round 1", 0, 21)
set.seed(32)
r2 <- make_round(frame[sample(nrow(frame), 380), ], "Round 2", shift = 0.25, seed = 22)
write.csv(r2, "data/synthetic-pdm-round2.csv", row.names = FALSE)
d1 <- derive_indicators(r1); d2 <- derive_indicators(r2)

cmp <- do.call(rbind, lapply(names(indicator_list), function(v) {
  x <- c(sum(d1[[v]], na.rm = TRUE), sum(d2[[v]], na.rm = TRUE))
  n <- c(sum(!is.na(d1[[v]])), sum(!is.na(d2[[v]])))
  t <- suppressWarnings(prop.test(x, n))
  data.frame(indicator = indicator_list[[v]],
             round1_pct = round(100 * x[1] / n[1], 1), round2_pct = round(100 * x[2] / n[2], 1),
             change_pp = round(100 * (x[2] / n[2] - x[1] / n[1]), 1),
             ci_lower_pp = round(-100 * t$conf.int[2], 1), ci_upper_pp = round(-100 * t$conf.int[1], 1),
             p_value = signif(t$p.value, 3))
}))
write.csv(cmp, "outputs/round-comparison.csv", row.names = FALSE)

png("outputs/figure-round-comparison.png", width = 1300, height = 800, res = 130)
par(mar = c(4, 24, 2, 1))
m <- t(as.matrix(cmp[, c("round1_pct", "round2_pct")])); colnames(m) <- cmp$indicator
barplot(m[, ncol(m):1], beside = TRUE, horiz = TRUE, las = 1, cex.names = 0.7, xlim = c(0, 100),
        col = c("#9ab6ae", "#176b67"), xlab = "Percent of respondents", main = "Synthetic demo: round 1 and round 2")
legend("bottomright", legend = c("Round 1", "Round 2"), fill = c("#9ab6ae", "#176b67"), bty = "n")
invisible(dev.off())
cat("Round comparison written to outputs/round-comparison.csv\n")
