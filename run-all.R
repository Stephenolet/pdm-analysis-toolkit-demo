# Run the three steps in order.
for (f in c("01-sampling.R", "02-round-analysis.R", "03-compare-rounds.R")) source(f, local = new.env())
