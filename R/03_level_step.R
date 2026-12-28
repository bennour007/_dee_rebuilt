# Diagnose the correlation, add the step, test the result. Reference year: 2024.
source("R/00_structure.R"); source("R/01_engine.R"); library(parallel)
list2env(readRDS("outputs/base.rds"), globalenv()); cores <- 6; nm <- pillars$name
ex <- attr(p, "exponents"); target <- 100 * attr(p, "target"); attr(p, "exponents") <- attr(p, "target") <- NULL
y <- meta$year == 2024; M <- meta[y, ]; P <- p[y, ]; H <- h[y, ]; I <- ind[y, ]; at <- function(a) which(meta$year == a)[match(M$iso, meta$iso[meta$year == a])]
stopifnot(sum(y) == 173, max(abs(p - lost(p) - h), na.rm = TRUE) < 1e-12)          # penalty = pillar minus points lost

# --- The added step, all years
tab <- usual_table(p); U <- usual(p, tab); S <- p - U; Z <- adjust(p, 1, U); HZ <- penalise(Z); dee_new <- index(HZ); G <- level(p)
stopifnot(!anyNA(tab$y), all(diff(tab$y) > 0), identical(weakest(Z), weakest(S)))   # rises with the level; lowest adjusted = furthest below usual
w_old <- weakest(p); w_new <- weakest(S); lead <- lead_of(S[y, ]); lead0 <- lead_of(P); clear <- lead >= 3

# --- Are the pillars equal at each level? Range of the twelve averages within each band of the country's level
band <- cut(G, bands, include.lowest = TRUE); by_band <- function(m) 100 * t(sapply(split(as.data.frame(m), band), colMeans, na.rm = TRUE))
range_of <- function(m) apply(by_band(m), 1, function(x) diff(range(x)))
quad <- sapply(1:12, function(j) { l <- level(p[, -j]); k <- coef(lm(p[, j] ~ l + I(l^2))); k[1] + k[2] * l + k[3] * l^2 })
raw <- sweep(p, 2, 1 / ex, "^")
eq <- list(target = target, pooled = 100 * colMeans(p, na.rm = TRUE), pooled_z = 100 * colMeans(Z, na.rm = TRUE), before = avg_r(raw[y, ]), after = avg_r(P),
  gap_p = range_of(p), gap_z = range_of(Z), gap_quad = range_of(p + G - quad), now_p = by_band(p), now_z = by_band(Z), n = table(band),
  complete_r = avg_r(P[complete.cases(P), ]), complete_n = sum(complete.cases(P)))

# --- The fair test: make the table from one half of the countries, apply it to the other half (200 random halves).
# error = typical distance of a pillar from the score expected for it; gap = typical distance of a pillar's average from the level, within a band
L <- sapply(1:12, function(j) level(p[, -j])); L[is.na(p)] <- NA; ids <- unique(meta$iso); rms <- function(x) 100 * sqrt(mean(x^2, na.rm = TRUE))
curve <- function(k, o, d) sapply(1:12, function(j) { v <- data.frame(x = p[k, j], l = L[k, j]); w <- data.frame(l = L[o, j]); predict(if (d == 1) lm(x ~ l, v) else lm(x ~ l + I(l^2), v), w) })
mean_by <- function(m, o) t(sapply(split(as.data.frame(m), band[o]), colMeans, na.rm = TRUE))
expected <- function(k, o) list(`No added step` = L[o, ], `Bands of 5 points` = usual(p[o, ], usual_table(p[k, ], c(0, .15, seq(.2, .8, .05), 1))), `Bands of 10 points` = usual(p[o, ], usual_table(p[k, ], c(seq(0, .8, .1), 1))),
  `Bands of 20 points (proposed)` = usual(p[o, ], usual_table(p[k, ])), `Straight line (regression)` = curve(k, o, 1), `Curve (quadratic regression)` = curve(k, o, 2))
trial <- function(i) { set.seed(i); k <- meta$iso %in% sample(ids, length(ids) %/% 2); u <- expected(k, !k)
  list(error = sapply(u, function(v) rms(p[!k, ] - v)), gap = sapply(u, function(v) rms(mean_by(p[!k, ] - v, !k))), agree = cor(c(mean_by(p[k, ] - L[k, ], k)), c(mean_by(p[!k, ] - L[!k, ], !k)))) }
trials <- mclapply(1:200, trial, mc.cores = cores); er <- sapply(trials, `[[`, "error"); ga <- sapply(trials, `[[`, "gap")
fair <- list(table = data.frame(what = rownames(er), error = rowMeans(er), gap = rowMeans(ga), better = rowMeans(ga < ga[rep(1, nrow(ga)), ]), row.names = NULL), agree = mean(sapply(trials, `[[`, "agree")))
print(fair)
own <- unlist(mclapply(which(y), function(i) weakest(p[i, , drop = FALSE] - usual(p[i, , drop = FALSE], usual_table(p[meta$iso != meta$iso[i], ]))), mc.cores = cores)); fair$own <- mean(own == w_new[y]); fair$own_clear <- mean((own == w_new[y])[clear])
cells <- function(k) { t <- usual_table(p[k, ]); 100 * (t$y - t$x) }; rowsof <- split(seq_len(nrow(p)), meta$iso)
boot <- simplify2array(mclapply(1:500, function(i) { set.seed(i); cells(unlist(rowsof[sample(ids, replace = TRUE)])) }, mc.cores = cores)); fair$firm <- mean(abs(cells(TRUE) / apply(boot, 1:2, sd)) > 2)
str(fair[-1]); print(round(t(cells(TRUE))))

# --- How far can weights go? (equalization exponents held at the published values)
de <- seq(1, 23, 2); pil <- function(I, w) { V <- make_variables(I, w); sapply(1:12, function(j) (V[, de[j]] * V[, de[j] + 1])^ex[j]) }
tune <- function(I, b) exp(optim(rep(0, 68), function(t) avg_r(pil(I, exp(t))), method = "L-BFGS-B", lower = -log(b), upper = log(b), control = list(maxit = 40))$par)
years <- 2017:2024; draw <- function(i) { set.seed(i); exp(runif(68, -log(2), log(2))) }; no_ai <- rep(1, 68); no_ai[45] <- 0
w2 <- tune(I, 2); per_year <- function(m) sapply(years, function(a) avg_r(m[meta$year == a, colSums(!is.na(m[meta$year == a, ])) > 0]))
random <- do.call(rbind, mclapply(1:1000, function(i) per_year(pil(ind, draw(i))), mc.cores = cores))
lg <- log(meta$gdp); gdp_dist <- p * NA
for (a in years) for (j in 1:12) { k <- meta$year == a; if (!all(is.na(p[k, j]))) gdp_dist[k, j] <- resid(lm(p[k, j] ~ lg[k] + I(lg[k]^2), na.action = na.exclude)) }
Q <- pil(ind, w2); N <- pil(ind, no_ai)
held <- do.call(rbind, mclapply(1:6, function(i) { set.seed(i); k <- sample(173) <= 86
  data.frame(tuned = avg_r(pil(I[!k, ], tune(I[k, ], 2))), equal = avg_r(pil(I[!k, ], rep(1, 68)))) }, mc.cores = cores))
link <- sapply(1:64, function(k) cor(I[, k], level(P), use = "pairwise"))
off <- function(m) { r <- cor(m, use = "pairwise"); r[upper.tri(r)] }
row <- function(name, m) { m <- m[y, ]; data.frame(what = name, mean_r = mean(off(m)), mean_abs_r = mean(abs(off(m))), low = min(off(m)), high = max(off(m)), pc1 = pc1(m)) }
sets <- list(penalised = h, unpenalised = p, no_ai = N, tuned = Q, gdp = gdp_dist, distance = S, adjusted = Z, adjusted_penalised = HZ)
cors <- do.call(rbind, Map(row, names(sets), sets)); rownames(cors) <- names(sets); print(round(cors[-1], 3))
approaches <- list(years = years, value = sapply(sets, per_year), random = apply(random, 2, quantile, c(0, .5, 1)))

# --- Does the diagnosis depend on our choices? Each row changes one of them.
fit_with <- function(f) sapply(1:12, function(j) { l <- level(p[, -j]); k <- !is.na(p[, j]); o <- rep(NA, nrow(p)); o[k] <- f(l[k], p[k, j], meta$iso[k], meta$year[k]); o })
lev_with <- function(L) sapply(1:12, function(j) { l <- L(p[, -j], j); k <- !is.na(p[, j]); b <- cut(l[k], quantile(l[k], c(0, table(band) |> cumsum() / nrow(p))), include.lowest = TRUE, labels = FALSE)
  o <- rep(NA, nrow(p)); o[k] <- read_off(l[k], tapply(l[k], b, mean), tapply(p[k, j], b, mean)); o })
pct <- apply(p, 2, function(x) rank(x, na.last = "keep") / sum(!is.na(x))); med <- function(m) apply(m, 1, median, na.rm = TRUE)
pc_level <- function(m, j) { z <- scale(m); w <- eigen(cor(z, use = "p"))$vectors[, 1]; w <- w / sum(w); g <- level(z); z[is.na(z)] <- rep(g, 11)[is.na(z)]; drop(z %*% w) }
nearest <- function(l, x, iso, yr) unlist(mclapply(seq_along(l), function(i) { d <- abs(l - l[i]); d[iso == iso[i]] <- Inf; mean(x[order(d)[1:100]]) }, mc.cores = cores))
tests <- list(`Level: median of the other pillars` = p - lev_with(function(m, j) med(m)), `Level: average rank on the other pillars` = p - lev_with(function(m, j) level(pct[, -j])),
  `Level: common factor of the other pillars` = p - lev_with(pc_level),
  `Bands of 5 points` = p - usual(p, usual_table(p, c(seq(0, .85, .05), 1))), `Bands of 10 points` = p - usual(p, usual_table(p, c(seq(0, .8, .1), 1))),
  `Average of the 100 nearest observations` = p - fit_with(nearest), `Fitted curve (quadratic regression)` = p - quad,
  `A new table every year` = { o <- p * NA; for (a in years) { k <- meta$year == a; j <- colSums(!is.na(p[k, ])) > 0; o[k, j] <- p[k, j] - usual(p[k, j], usual_table(p[k, j])) }; o },
  `Without Average Equalization` = raw - usual(raw), `Same GDP per capita instead of same level` = gdp_dist)
second <- t(apply(S[y, ], 1, function(x) order(x)[1:2]))
choices <- do.call(rbind, lapply(names(tests), function(n) { s <- tests[[n]]; w <- weakest(s)[y]; ok <- rowSums(!is.na(s[y, ])) > 0; base <- if (grepl("^Without", n)) raw else p; i <- index(penalise(base + level(base) - (base - s)))[y]
  data.frame(what = n, same = mean((w == w_new[y])[ok]), clear = mean((w == w_new[y])[ok & clear]), two = mean((w == second[, 1] | w == second[, 2])[ok]), r = avg_r(s[y, ]), rho = cor(i, dee[y], method = "s", use = "c")) }))
print(cbind(choices[1], round(choices[-1], 3)))

# --- Stress test: does the weakest pillar survive other reasonable indicator weights?
stress <- mclapply(1:500, function(i) { q <- make_pillars(make_variables(ind, draw(i))); cbind(old = weakest(q[y, ]) == w_old[y], new = weakest((q - usual(q))[y, ]) == w_new[y]) }, mc.cores = cores)
keep_old <- rowMeans(sapply(stress, function(x) x[, "old"])); keep_new <- rowMeans(sapply(stress, function(x) x[, "new"]))

f <- list(eq = eq, tab = tab, fair = fair, replication = audit, cors = cors, approaches = approaches, choices = choices, held = held,
  link_up = mean(link[w2[1:64] > 1.8]), link_down = mean(link[w2[1:64] < 1/1.8]), n_up = sum(w2[1:64] > 1.8), n_down = sum(w2[1:64] < 1/1.8), ai = cor(I[, 45], I[, 64], use = "p"),
  rho = cor(dee_new[y], dee[y], method = "s"), shift = rank(-dee[y]) - rank(-dee_new[y]), same = mean(w_old[y] == w_new[y]),
  keep_old = keep_old, keep_new = keep_new, spread = 100 * apply(S[y, ], 2, sd, na.rm = TRUE), gdp_n = sum(!is.na(M$gdp)),
  outside = c(cells = mean(Z[y, ] < 0 | Z[y, ] > 1, na.rm = TRUE), low = 100 * min(Z[y, ], na.rm = TRUE), high = 100 * max(Z[y, ], na.rm = TRUE)),
  stab17 = sapply((1:12)[-8], function(j) cor(S[at(2017), j], S[y, ][, j], use = "p")), stab20 = sapply(1:12, function(j) cor(S[at(2020), j], S[y, ][, j], use = "p")),
  persist_old = mean(w_old[at(2023)] == w_old[y]), persist_new = mean(w_new[at(2023)] == w_new[y]), now = 100 * colMeans(S[y, ], na.rm = TRUE), then = 100 * colMeans(S[at(2017), ], na.rm = TRUE))
str(f[-c(1:8)], give.attr = FALSE); print(round(rbind(eq$gap_p, eq$gap_z, eq$gap_quad), 1))
cat("top five same:", identical(M$iso[order(-dee_new[y])][1:5], M$iso[order(-dee[y])][1:5]), "| clear change", sum(w_old[y] != w_new[y] & clear), "\n")
for (i in c("IND", "SVK", "QAT", "CHE", "BIH", "ROU", "BRA", "DEU", "PAN", "ZAF")) { k <- which(M$iso == i); a <- w_old[y][k]; b <- w_new[y][k]
  cat(sprintf("%s level %.0f | lowest %s %.0f (usual %.0f) lead %.1f | furthest %s %.0f (usual %.0f) lead %.1f | DEE %.1f -> %.1f\n", i, 100 * G[y][k], nm[a], 100 * P[k, a], 100 * U[y, ][k, a], lead0[k], nm[b], 100 * P[k, b], 100 * U[y, ][k, b], lead[k], dee[y][k], dee_new[y][k])) }
print(table(M$income, nm[w_old[y]])); print(table(M$income, nm[w_new[y]]))

wide <- function(m, tag) { m <- round(100 * m, 2); colnames(m) <- paste0(tag, ": ", nm); m }
write.csv(data.frame(meta[c("iso", "country", "year", "region", "income")], check.names = FALSE, `DEE published` = round(dee, 2), `DEE proposed` = round(dee_new, 2), Level = round(100 * G, 2),
  `Weakest pillar (published)` = nm[w_old], `Weakest pillar (proposed)` = nm[w_new], wide(p, "Pillar"), wide(U, "Usual score"), wide(S, "Distance from usual"), wide(Z, "Level-adjusted"), wide(HZ, "Penalised, proposed")),
  "outputs/dee_level_adjusted_2017_2024.csv", row.names = FALSE, na = "")
write.csv(data.frame(Level = paste(head(100 * bands, -1), "to", tail(100 * bands, -1)), setNames(as.data.frame(round(100 * tab$y, 2)), nm), check.names = FALSE), "outputs/usual_scores.csv", row.names = FALSE)
saveRDS(list(f = f, M = M, P = P, H = H, U = U[y, ], S = S[y, ], Z = Z[y, ], HZ = HZ[y, ], old = dee[y], new = dee_new[y], w_old = w_old[y], w_new = w_new[y], lead = lead, lead0 = lead0), "outputs/results.rds")
