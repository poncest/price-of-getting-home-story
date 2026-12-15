# =============================================================================
# PGH · canonical passenger-weighted quantile (C21)
# -----------------------------------------------------------------------------
# The ONE weighted-quantile implementation for PGH from Phase 0B S9 onward.
# Identical in definition to the verified Phase 0A function in
# R/00_phase0a_spike.R (kept there unchanged as frozen 0A evidence):
#   the smallest x whose cumulative weight share reaches p (tolerance 1e-12).
# NA values and non-positive weights are dropped. Input need not be sorted.
# =============================================================================

wquantile <- function(x, w, probs) {
  keep <- !is.na(x) & !is.na(w) & w > 0
  x <- x[keep]; w <- w[keep]
  if (length(x) == 0) return(rep(NA_real_, length(probs)))
  o  <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
  vapply(probs, \(p) x[which(cw >= p - 1e-12)[1]], numeric(1))
}

wmedian <- function(x, w) wquantile(x, w, 0.5)

# Weighted median of PRE-SORTED x with weights w (no NA, w >= 0). Same rule as
# wquantile; used by the bootstrap after one sort per cell (C22).
wmedian_sorted <- function(x_sorted, w) {
  tot <- sum(w)
  if (tot <= 0) return(NA_real_)
  x_sorted[which(cumsum(w) / tot >= 0.5 - 1e-12)[1]]
}
