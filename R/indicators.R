# Indicator calculations shared by the round analysis and the round comparison.

fcs_weights <- c(fcs_staples = 2, fcs_pulses = 3, fcs_veg = 1, fcs_fruit = 1,
                 fcs_meat = 4, fcs_milk = 4, fcs_sugar = 0.5, fcs_oil = 0.5)

derive_indicators <- function(d) {
  d$fcs_score <- as.numeric(as.matrix(d[, names(fcs_weights)]) %*% fcs_weights)
  d$acceptable_fcs <- as.integer(d$fcs_score > 35)
  lcs <- d[, c("lcs_sold_assets", "lcs_reduced_health", "lcs_begging")]
  d$used_negative_coping <- as.integer(rowSums(lcs == 30) > 0)
  d$safe_all_stages <- as.integer(d$safe_registration == 1 & d$safe_collection == 1 & d$safe_after == 1)
  d$satisfied_amount <- as.integer(d$satisfaction_amount >= 4)
  d$satisfied_timing <- as.integer(d$satisfaction_timing >= 4)
  d$needs_mostly_met <- as.integer(d$cash_met_needs >= 4)
  d
}

indicator_list <- c(
  received_full_amount = "Received the full transfer amount",
  paid_fee_to_access = "Paid a fee or favour to access cash",
  use_food = "Spent part of the cash on food",
  acceptable_fcs = "Acceptable food consumption score",
  used_negative_coping = "Used a stress, crisis or emergency coping strategy",
  safe_all_stages = "Felt safe at registration, collection and afterwards",
  knows_feedback_channel = "Knows how to give feedback or complain",
  treated_with_respect = "Treated with respect by staff",
  satisfied_amount = "Satisfied with the amount",
  satisfied_timing = "Satisfied with the timing",
  needs_mostly_met = "Cash met most or all basic needs")

prop_ci <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(c(n = 0, pct = NA, lo = NA, hi = NA))
  ci <- binom.test(sum(x), length(x))$conf.int
  c(n = length(x), pct = round(100 * mean(x), 1), lo = round(100 * ci[1], 1), hi = round(100 * ci[2], 1))
}

indicator_table <- function(d, by = NULL) {
  groups <- if (is.null(by)) list(All = d) else split(d, d[[by]])
  do.call(rbind, lapply(names(groups), function(g) do.call(rbind, lapply(names(indicator_list), function(v) {
    r <- prop_ci(groups[[g]][[v]])
    data.frame(group = g, indicator = indicator_list[[v]], n = r[["n"]], percent = r[["pct"]],
               ci_lower = r[["lo"]], ci_upper = r[["hi"]])
  }))))
}

# Modified Poisson regression with a robust (HC0) variance, written in base R so
# that the demo needs no extra packages. Returns adjusted prevalence ratios.
robust_poisson <- function(formula, data) {
  fit <- glm(formula, data = data, family = poisson(link = "log"))
  X <- model.matrix(fit)
  r <- residuals(fit, type = "response")
  bread <- solve(crossprod(X, X * fit$fitted.values))
  meat <- crossprod(X * r)
  se <- sqrt(diag(bread %*% meat %*% bread))
  b <- coef(fit)
  data.frame(term = names(b), prevalence_ratio = round(exp(b), 2),
             ci_lower = round(exp(b - 1.96 * se), 2), ci_upper = round(exp(b + 1.96 * se), 2),
             p_value = signif(2 * pnorm(-abs(b / se)), 3), row.names = NULL)[-1, ]
}
