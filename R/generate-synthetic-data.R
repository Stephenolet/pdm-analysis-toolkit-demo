# Fictional beneficiary frame and two rounds of post-distribution monitoring (PDM)
# responses for a basic-needs cash programme. No value describes a real person or place.

make_frame <- function(n = 1200, seed = 11) {
  set.seed(seed)
  site <- sample(c("Site A", "Site B", "Site C", "Site D"), n, TRUE, c(0.35, 0.25, 0.22, 0.18))
  zone <- paste(site, paste0("Zone ", sample(1:5, n, TRUE)), sep = " / ")
  data.frame(case_id = sprintf("C%05d", seq_len(n)), site = site, zone = zone,
             hh_size = pmax(1, rpois(n, 5)), stringsAsFactors = FALSE)
}

make_round <- function(frame, round_label, shift = 0, seed = 21) {
  set.seed(seed)
  n <- nrow(frame)
  ok <- function(p) rbinom(n, 1, plogis(qlogis(p) + shift))
  amount_due <- frame$hh_size * 50
  full <- ok(0.90)
  lik <- function(p) sample(1:5, n, TRUE, prob = p)
  lcs_code <- function(p_used) sample(c(10, 20, 30, 9999), n, TRUE,
                                      prob = c(1 - p_used - 0.08, 0.05, p_used, 0.03))
  days <- function(base) pmin(pmax(round(rnorm(n, base + 0.4 * shift, 1.5)), 0), 7)
  data.frame(
    round = round_label, case_id = frame$case_id, site = frame$site, hh_size = frame$hh_size,
    respondent_sex = sample(c("Female", "Male"), n, TRUE, c(0.62, 0.38)),
    head_has_disability = rbinom(n, 1, 0.12),
    received_cash = ok(0.97), received_full_amount = full,
    amount_expected = amount_due, amount_received = ifelse(full == 1, amount_due, round(amount_due * runif(n, 0.4, 0.9))),
    paid_fee_to_access = ok(0.04),
    use_food = ok(0.88), use_health = ok(0.35), use_education = ok(0.30), use_rent = ok(0.10), use_debt = ok(0.22),
    fcs_staples = days(6), fcs_pulses = days(3.4), fcs_veg = days(4), fcs_fruit = days(1.2),
    fcs_meat = days(1.1), fcs_milk = days(0.9), fcs_sugar = days(3), fcs_oil = days(4.5),
    lcs_sold_assets = lcs_code(0.25), lcs_reduced_health = lcs_code(0.14), lcs_begging = lcs_code(0.05),
    safe_registration = ok(0.95), safe_collection = ok(0.92), safe_after = ok(0.90),
    knows_feedback_channel = ok(0.70), treated_with_respect = ok(0.94),
    satisfaction_amount = lik(c(0.06, 0.12, 0.18, 0.44, 0.20)),
    satisfaction_timing = lik(c(0.05, 0.10, 0.15, 0.45, 0.25)),
    cash_met_needs = lik(c(0.10, 0.25, 0.30, 0.25, 0.10)),
    stringsAsFactors = FALSE)
}
