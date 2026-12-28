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

# ---- Three rules for a weakness ------------------------------------------------
# Under every rule each pillar has a weight: the points that the index gains when the pillar rises by one point.
# The weights of a country add up to 1. The rules differ only in how they share them out.
#   pfb   the published penalty: what a pillar loses goes to the weakest pillar
#   soft  the soft minimum: every pillar counts, and a lower one counts more
#   map   the dependency map: what a pillar loses goes to the weakest pillar it relies on
groups <- unique(pillars$sub); of <- match(pillars$sub, groups)
arrows <- list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4))     # from, to: section 3.3 of the 2026 report. An arrow a -> b: the pillars of b rely on those of a
relies <- function(a = arrows) { m <- matrix(FALSE, 12, 12); for (e in a) m[of == e[2], of == e[1]] <- TRUE; m }   # row relies on column
half <- .20                                                             # soft minimum: a pillar 20 points lower counts twice as much

# Weights without any penalty: a quarter for each sub-index, shared by its pillars with data
plain <- function(z) { a <- sapply(1:12, function(j) !is.na(z[, j])) / sapply(1:12, function(j) rowSums(!is.na(z[, of == of[j], drop = FALSE]))); dim(a) <- dim(z); a[!is.finite(a)] <- 0; a / rowSums(a) }
soft_min <- function(z, a, t) { m <- apply(z, 1, min, na.rm = TRUE); e <- a * exp(-t * (z - m)); e[is.na(e)] <- 0; m - log(rowSums(e) / rowSums(a)) / t }
combine <- function(z, strength = 1, rule = "pfb", need = relies()) {
  a <- plain(z); k <- strength; n <- nrow(z); zi <- ifelse(is.na(z), Inf, z)
  if (rule == "soft") { h <- z; t <- k * log(2) / half; if (k == 0) return(list(h = z, sub = sub_indices(z), dee = index(z), w = a))
    e <- a * exp(-t * (zi - apply(zi, 1, min))); sub <- sapply(1:4, function(g) 100 * soft_min(z[, of == g, drop = FALSE], a[, of == g, drop = FALSE], t)); colnames(sub) <- groups; sub[!is.finite(sub)] <- NA
    return(list(h = h, sub = sub, dee = 100 * soft_min(z, a, t), w = e / rowSums(e))) }
  ref <- if (rule == "pfb") matrix(max.col(-zi, "first"), n, 12) else sapply(1:12, function(j) if (any(need[j, ])) which(need[j, ])[max.col(-zi[, need[j, ], drop = FALSE], "first")] else rep(j, n)); dim(ref) <- c(n, 12)
  d <- pmax(z - matrix(zi[cbind(rep(1:n, 12), c(ref))], n), 0)            # how far ahead of the pillar it is compared with
  h <- if (k == 0) z else z - (d - (1 - exp(-k * d)) / k); keep <- exp(-k * d); keep[is.na(keep)] <- 0; w <- a * keep; for (j in 1:12) { i <- cbind(1:n, ref[, j]); w[i] <- w[i] + a[, j] * (1 - keep[, j]) }
  list(h = h, sub = sub_indices(h), dee = index(h), w = w, ref = ref, lost = z - h)
}
# The bottleneck: the pillar whose weight is largest compared with its plain weight. NA when no pillar holds another back.
bottleneck <- function(q, z) { a <- plain(z); x <- ifelse(a > 0, q$w / a, 0); b <- max.col(x, "first"); b[apply(x, 1, max) < 1 + 1e-9] <- NA; b }
