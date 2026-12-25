# Sampling helpers for PDM rounds.

# Classical sample size for a proportion with finite population correction,
# a design effect and an allowance for non-response.
sample_size_proportion <- function(N, p = 0.5, margin = 0.05, conf = 0.95, deff = 1, nonresponse = 0.10) {
  z <- qnorm(1 - (1 - conf) / 2)
  n0 <- z^2 * p * (1 - p) / margin^2
  n_fpc <- n0 / (1 + (n0 - 1) / N)
  ceiling(n_fpc * deff / (1 - nonresponse))
}

# Proportionate allocation of a total sample to strata, rounded with the
# largest remainder method so that the stratum sizes add up exactly.
allocate_proportionate <- function(stratum_sizes, total) {
  raw <- stratum_sizes / sum(stratum_sizes) * total
  base <- floor(raw)
  short <- total - sum(base)
  if (short > 0) {
    extra <- order(raw - base, decreasing = TRUE)[seq_len(short)]
    base[extra] <- base[extra] + 1
  }
  pmin(base, stratum_sizes)
}

# Stratified random selection. Returns the frame with a selection flag and the
# order in which reserve households should be approached.
select_stratified <- function(frame, stratum, total, seed = 2026) {
  set.seed(seed)
  sizes <- table(frame[[stratum]])
  alloc <- allocate_proportionate(as.numeric(sizes), total)
  names(alloc) <- names(sizes)
  frame$draw_order <- NA_integer_
  frame$selection <- "Reserve"
  for (s in names(alloc)) {
    idx <- which(frame[[stratum]] == s)
    ord <- idx[sample.int(length(idx))]
    frame$draw_order[ord] <- seq_along(ord)
    frame$selection[ord[seq_len(alloc[[s]])]] <- "Primary"
  }
  log <- data.frame(stratum = names(alloc), frame_size = as.numeric(sizes), allocated = as.numeric(alloc))
  list(frame = frame, log = log)
}
