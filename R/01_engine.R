# The authors' calculation, step by step. No package needed.

rmean <- function(m) { x <- rowMeans(m, na.rm = TRUE); x[is.nan(x)] <- NA; x }
by_max <- function(m) sweep(m, 2, apply(m, 2, max, na.rm = TRUE), "/")

# Average Equalization: find the exponent that gives every column the same mean
equalize <- function(m, target = mean(colMeans(m, na.rm = TRUE))) {
  t <- apply(m, 2, function(x) uniroot(function(t) mean(x^t, na.rm = TRUE) - target,
                                       c(0.01, 60), tol = 1e-13)$root)
  structure(sweep(m, 2, t, "^"), exponents = t, target = target)
}

# 90 sub-indicators -> 64 indicators
make_indicators <- function(sub) {
  s <- by_max(sub)
  out <- sapply(ind_sub, function(i) if (length(i) == 1) s[, i] else rmean(s[, i]))
  out[, 30] <- s[, 34] * s[, 35]                       # buying capacity: users x market size
  first_blank  <- c(32, 33, 53:58, 59:61, 63, 64)      # blank when the per-capita figure is blank
  for (k in first_blank) out[is.na(s[, ind_sub[[k]][1]]), k] <- NA
  out[is.na(s[, 46]), 37] <- NA
  for (k in 49:51) {                                   # blank when both halves are equal (0 = 0)
    p <- s[, ind_sub[[k]]]; out[which(p[, 1] == p[, 2]), k] <- NA
  }
  multi <- lengths(ind_sub) > 1
  out[, multi] <- by_max(out[, multi]); out
}

# 64 indicators -> 24 variables. `w` holds 64 indicator weights and 4 agent-group weights;
# the authors' choice is equal weights, i.e. all ones. Blanks pass their weight to the others.
wmean <- function(m, w) {
  w <- matrix(w, nrow(m), ncol(m), byrow = TRUE); w[is.na(m)] <- 0; m[is.na(m)] <- 0
  x <- rowSums(m * w) / rowSums(w); x[is.nan(x)] <- NA; x
}
make_variables <- function(ind, w = rep(1, 68)) {
  one <- function(i) wmean(ind[, i, drop = FALSE], w[i])
  by_max(sapply(var_ind, function(g) if (is.list(g)) wmean(by_max(sapply(g, one)), w[65:68]) else one(g)))
}

# 24 variables -> 12 unpenalised pillars -> 12 penalised pillars -> index
make_pillars <- function(v) {
  de <- seq(1, 23, 2); p <- v[, de] * v[, de + 1]
  p[, 10:12][which(p[, 10:12] == 0)] <- NA
  p <- by_max(p); colnames(p) <- pillars$code; equalize(p)
}
penalise <- function(p) { m <- apply(p, 1, min, na.rm = TRUE); m + 1 - exp(-(p - m)) }
sub_indices <- function(h) sapply(unique(pillars$sub), function(s) 100 * rmean(h[, pillars$sub == s]))
index <- function(h) rmean(sub_indices(h))

avg_r <- function(m) { r <- cor(m, use = "pairwise"); mean(r[upper.tri(r)]) }
pc1   <- function(m) { e <- eigen(cor(m, use = "pairwise"), only.values = TRUE)$values; e[1] / sum(e) }

# ---- The added step: equalize at each level -----------------------------------
# Usual score = average score of all countries at the same level, all years together.
# 1. sort the countries into bands of 20 points by their average on the OTHER pillars
# 2. average the pillar within each band: a table with one row per band
# 3. between two rows, read the value on the straight line that joins them
bands <- seq(0, 1, .2)          # width chosen on countries that were not used for the table, see 03_level_step.R
level <- function(p) rowMeans(p, na.rm = TRUE)
read_off <- function(l, x, y) { n <- length(x); i <- pmin(pmax(findInterval(l, x), 1), n - 1)
  y[i] + (l - x[i]) * (y[i + 1] - y[i]) / (x[i + 1] - x[i]) }
usual_table <- function(p, breaks = bands) {
  one <- function(j) { l <- level(p[, -j, drop = FALSE]); k <- !is.na(p[, j]); b <- cut(l[k], breaks, include.lowest = TRUE)
    cbind(tapply(l[k], b, mean), tapply(p[k, j], b, mean)) }
  a <- lapply(seq_len(ncol(p)), one); list(x = sapply(a, function(m) m[, 1]), y = sapply(a, function(m) m[, 2]))
}
usual <- function(p, tab = usual_table(p)) {
  u <- sapply(seq_len(ncol(p)), function(j) read_off(level(p[, -j, drop = FALSE]), tab$x[, j], tab$y[, j]))
  dim(u) <- dim(p); dimnames(u) <- dimnames(p); u[is.na(p)] <- NA; u
}
# Level-adjusted pillar = the country's level + the distance of the pillar from its usual score.
# share = 1 is the proposal, 0 leaves the pillars as published.
adjust <- function(p, share = 1, u = usual(p)) p + share * (level(p) - u)
# Points lost to the penalty. strength = 1 is the published penalty (then z - lost(z) = penalise(z)), 0 is none.
lost <- function(z, strength = 1) {
  d <- z - apply(z, 1, min, na.rm = TRUE)
  if (strength == 0) return(0 * d)
  d - (1 - exp(-strength * d)) / strength
}
weakest <- function(m) max.col(-ifelse(is.na(m), 99, m), "first")
lead_of <- function(m) 100 * apply(m, 1, function(x) diff(sort(x)[1:2]))     # how clearly the weakest is the weakest
