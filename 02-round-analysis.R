# Step 2. Analyse one PDM round: indicators with exact 95% CIs overall, by site and
# by respondent sex, and adjusted prevalence ratios for two outcomes.
source("R/generate-synthetic-data.R")
source("R/indicators.R")
dir.create("data", showWarnings = FALSE); dir.create("outputs", showWarnings = FALSE)

frame <- if (file.exists("data/synthetic-beneficiary-frame.csv")) read.csv("data/synthetic-beneficiary-frame.csv") else make_frame()
set.seed(31)
r1 <- make_round(frame[sample(nrow(frame), 400), ], "Round 1", shift = 0, seed = 21)
write.csv(r1, "data/synthetic-pdm-round1.csv", row.names = FALSE)
d <- derive_indicators(r1)

write.csv(indicator_table(d), "outputs/round1-indicators-overall.csv", row.names = FALSE)
write.csv(indicator_table(d, "site"), "outputs/round1-indicators-by-site.csv", row.names = FALSE)
write.csv(indicator_table(d, "respondent_sex"), "outputs/round1-indicators-by-sex.csv", row.names = FALSE)

d$female <- as.integer(d$respondent_sex == "Female")
pr <- rbind(
  cbind(outcome = "Acceptable food consumption",
        robust_poisson(acceptable_fcs ~ female + head_has_disability + hh_size + site, d)),
  cbind(outcome = "Used negative coping",
        robust_poisson(used_negative_coping ~ female + head_has_disability + hh_size + site, d)))
write.csv(pr, "outputs/round1-prevalence-ratios.csv", row.names = FALSE)

# Data quality checks reported alongside the results.
dqa <- data.frame(
  check = c("Duplicate case IDs", "Amount received above amount expected", "Missing food consumption days",
            "Satisfaction outside 1-5"),
  records = c(sum(duplicated(d$case_id)), sum(d$amount_received > d$amount_expected),
              sum(!complete.cases(d[, names(fcs_weights)])),
              sum(!d$satisfaction_amount %in% 1:5 | !d$satisfaction_timing %in% 1:5)))
write.csv(dqa, "outputs/round1-data-quality-checks.csv", row.names = FALSE)
cat("Round 1 analysed:", nrow(d), "interviews\n")
