# Two alternatives to the penalty, compared with the published rule: properties, and what the data say.
source("R/00_structure.R"); source("R/01_engine.R"); library(parallel); cores <- 6
list2env(readRDS("outputs/base.rds"), globalenv()); r <- readRDS("outputs/results.rds"); attr(p, "exponents") <- attr(p, "target") <- NULL
tab <- r$f$tab; Z <- adjust(p, 1, usual(p, tab)); y <- meta$year == 2024; M <- meta[y, ]; at <- function(a) which(meta$year == a)[match(M$iso, meta$iso[meta$year == a])]; id <- paste(meta$iso, meta$year)
rules <- c("pfb", "soft", "map"); A <- lapply(setNames(rules, rules), function(u) combine(Z, 1, u)); A$published <- combine(p, 1, "pfb")

# --- Checks. The rules agree with the published formula, the weights are true effects, and the soft minimum adds up over the levels
stopifnot(max(abs(A$published$dee - dee)) < 1e-9, max(abs(A$pfb$dee[y] - r$new)) < 1e-9, identical(bottleneck(A$pfb, Z), weakest(Z)), identical(bottleneck(A$soft, Z), weakest(Z)))
for (u in rules) { q <- A[[u]]; stopifnot(max(abs(rowSums(q$w) - 1)) < 1e-12)
  for (j in 1:12) { k <- which(y & !is.na(Z[, j])); X <- Z[k, ]; X[, j] <- X[, j] + 1e-7; g <- (combine(X, 1, u)$dee - q$dee[k]) / 1e-5; stopifnot(max(abs(g - q$w[k, j])) < 1e-4) } }
nested <- { s <- A$soft$sub / 100; t <- log(2) / half; -100 * log(rowMeans(exp(-t * s), na.rm = TRUE)) / t }; stopifnot(max(abs(nested - A$soft$dee)) < 1e-9)

# --- The three rules side by side, 2024
P <- p[y, ]; zy <- Z[y, ]; old <- r$old; B <- sapply(A, function(q) bottleneck(q, if (identical(q, A$published)) p else Z)); stopifnot(!anyNA(B))
falls <- function(share, u, k = 1) { f0 <- function(X) combine(adjust(X, share, usual(X, tab)), k, u)$dee; b0 <- f0(P); mean(sapply(1:12, function(j) { X <- P; X[, j] <- X[, j] + .01; ifelse(is.na(P[, j]), NA, f0(X) - b0) }) < -1e-10, na.rm = TRUE) }
top <- function(w, k) apply(w, 1, function(x) sort(x, decreasing = TRUE)[k]); close <- r$lead < 3; o2 <- t(apply(ifelse(is.na(zy), 9, zy), 1, order))[, 1:2]; wt <- function(u, k) mean(A[[u]]$w[y, ][cbind(1:173, o2[, k])][close])
side <- do.call(rbind, lapply(c("published", rules), function(u) { q <- A[[u]]; z <- if (u == "published") p else Z; pen <- (index(z) - q$dee)[y]; mv <- abs(rank(-q$dee[y]) - rank(-old))
  data.frame(rule = u, penalty = mean(pen), largest = max(pen), rho = cor(q$dee[y], old, method = "s"), move = mean(mv), max_move = max(mv), falls = falls(u != "published", if (u == "published") "pfb" else u), same = mean(B[y, u] == B[y, "pfb"]), persist = mean(B[at(2023), u] == B[y, u]), top = mean(top(q$w[y, ], 1))) }))
rownames(side) <- side$rule; print(cbind(side[1], round(side[-1], 3)), row.names = FALSE); by_group <- sapply(c("published", rules), function(u) table(factor(of[B[y, u]], 1:4)) / 173); rownames(by_group) <- groups; print(round(by_group, 2))
near <- c(pfb1 = wt("pfb", 1), pfb2 = wt("pfb", 2), soft1 = wt("soft", 1), soft2 = wt("soft", 2)); print(round(near, 3))

# How much room is left? Improvements that lower the index in any year, and the largest strength without one in 2024
harm <- function(X0, k, u) { f0 <- function(X) combine(adjust(X, 1, usual(X, tab)), k, u)$dee; b0 <- f0(X0); g <- sapply(1:12, function(j) { X <- X0; X[, j] <- X[, j] + .01; ifelse(is.na(X0[, j]), NA, f0(X) - b0) }); c(n = sum(g < -1e-10, na.rm = TRUE), of = sum(!is.na(g)), worst = min(g, na.rm = TRUE)) }
room <- sapply(rules, function(u) { a <- harm(p, 1, u); ks <- seq(1, 2.6, .05); n <- unlist(mclapply(ks, function(k) harm(P, k, u)["n"], mc.cores = cores)); c(a, upto = ks[max(which(cumsum(n) == 0))]) }); print(round(room, 3))

# --- Choices inside the two rules
other <- lapply(c(10, 40), function(h) { half <<- h / 100; q <- combine(Z, 1, "soft"); half <<- .20; data.frame(half = h, penalty = mean((index(Z) - q$dee)[y]), rho = cor(q$dee[y], old, method = "s")) }); other <- do.call(rbind, other); print(other)
vary <- c(setNames(lapply(1:6, function(i) arrows[-i]), sapply(arrows, function(e) paste("Without", groups[e[1]], "\u2192", groups[e[2]]))), setNames(list(c(arrows, list(c(4, 1)))), "With a return arrow, DTE \u2192 DTI"))
choice <- do.call(rbind, lapply(names(vary), function(n) { q <- combine(Z, 1, "map", relies(vary[[n]])); b <- bottleneck(q, Z)[y]; data.frame(what = n, same = mean(!is.na(b) & b == B[y, "map"]), penalty = mean((index(Z) - q$dee)[y]), rho = cor(q$dee[y], old, method = "s")) })); print(choice)
# Two known penalties based on the spread of the pillars, set to the same average penalty: do some improvements lower the index?
spread <- list(Variance = function(z, t) t * rmean((z - rmean(z))^2), `Mazziotta-Pareto` = function(z, t) t * rmean((z - rmean(z))^2) / rmean(z)); goal <- side["pfb", "penalty"] / 100
spread_falls <- sapply(spread, function(g) { t <- goal / mean(g(zy, 1)); f0 <- function(X) { z <- adjust(X, 1, usual(X, tab)); rmean(z) - g(z, t) }; b0 <- f0(P); mean(sapply(1:12, function(j) { X <- P; X[, j] <- X[, j] + .01; ifelse(is.na(P[, j]), NA, f0(X) - b0) }) < -1e-12, na.rm = TRUE) }); print(spread_falls)

# --- What the data say. Matchmaking is left out here: it starts in 2020 and contains GDP
q11 <- p; q11[, 8] <- NA; z11 <- Z; z11[, 8] <- NA; G <- rmean(p[, -8]); G100 <- 100 * G; lg <- log(meta$gdp)
idx <- c(list(none = index(z11)), lapply(setNames(rules, rules), function(u) combine(z11, 1, u)$dee)); idx$published <- combine(q11, 1, "pfb")$dee; ids <- unique(meta$iso)
pens <- lapply(idx[-1], function(v) idx$none - v); pens$published <- index(q11) - idx$published
# 1. GDP per capita of countries that were not used for the fit: ten groups of countries, 40 random divisions
r2 <- function(v, seed) { set.seed(seed); g <- sample(rep(1:10, length.out = length(ids)))[match(meta$iso, ids)]; d <- data.frame(lg, v, yr = factor(meta$year)); e <- unlist(lapply(1:10, function(i) { o <- lm(lg ~ v + I(v^2) + yr, d[g != i, ]); d$lg[g == i] - predict(o, d[g == i, ]) })); 1 - mean(e^2, na.rm = TRUE) / var(lg, na.rm = TRUE) }
income <- sapply(idx, function(v) mean(unlist(mclapply(1:40, function(s) r2(v, s), mc.cores = cores)))); print(round(income, 4))
# 2. Later growth of the pillars, for countries at the same level: points per standard deviation of the penalty; t values allow for repeated countries
ols <- function(X, Y, g) { k <- complete.cases(X, Y); X <- X[k, ]; Y <- Y[k]; Q <- solve(crossprod(X)); b <- Q %*% crossprod(X, Y); V <- Q %*% crossprod(rowsum(X * drop(Y - X %*% b), g[k])) %*% Q; c(b = b[1], t = b[1] / sqrt(V[1, 1]), n = sum(k)) }
grow <- do.call(rbind, lapply(c(1, 3, 5), function(h) { D <- G100[match(paste(meta$iso, meta$year + h), id)] - G100; do.call(rbind, lapply(names(pens), function(n) data.frame(years = h, rule = n, t(ols(cbind(v = c(scale(pens[[n]])), G, G^2, sapply(sort(unique(meta$year)), function(a) +(meta$year == a))[, 1:(8 - h)]), D, meta$iso))))) })); print(grow)
# 3. Is the order of the map visible in the data? A pillar far ahead of what it relies on should then grow more slowly. All 24 orders of the four groups
orders <- as.matrix(expand.grid(1:4, 1:4, 1:4, 1:4)); orders <- orders[apply(orders, 1, function(o) !anyDuplicated(o)), ]; ours <- which(apply(orders, 1, function(o) all(o == 1:4)))
order_test <- function(o, h) { pos <- o[of]; d <- do.call(rbind, lapply(1:12, function(j) { i <- which(pos < pos[j]); if (!length(i)) return(NULL); w <- suppressWarnings(apply(Z[, i, drop = FALSE], 1, min, na.rm = TRUE)); D <- 100 * (p[match(paste(meta$iso, meta$year + h), id), j] - p[, j]); z <- 100 * Z[, j]
  X <- cbind(v = 100 * pmax(Z[, j] - w, 0), z, z^2, G, G^2); k <- complete.cases(X, D); X <- X[k, ]; D <- D[k]; yr <- meta$year[k]; data.frame(apply(cbind(X, D), 2, function(x) x - ave(x, yr)), iso = meta$iso[k]) })); ols(as.matrix(d[1:5]), d[[6]], d$iso) }
order_all <- do.call(rbind, mclapply(c(1, 3, 5), function(h) { a <- t(apply(orders, 1, order_test, h = h)); data.frame(years = h, b = a[ours, 1], t = a[ours, 2], place = rank(a[, 1])[ours], low = min(a[, 1]), high = max(a[, 1]), negative = sum(a[, 2] < -2)) }, mc.cores = 3)); print(order_all)
# 4. Could the links be learned from the data? The 20 strongest of 132 in one half of the countries, looked up in the other half, 60 times
D3 <- 100 * (p[match(paste(meta$iso, meta$year + 3), id), ] - p); S <- p - usual(p, tab)
links <- function(k) sapply(1:12, function(j) sapply(1:12, function(i) if (i == j) NA else { yr <- meta$year[k]; X <- cbind(v = S[k, i], Z[k, j], Z[k, j]^2, G[k], G[k]^2); Y <- D3[k, j]; c0 <- complete.cases(X, Y); X <- apply(X[c0, ], 2, function(x) x - ave(x, yr[c0])); Y <- Y[c0] - ave(Y[c0], yr[c0]); Q <- solve(crossprod(X)); b <- Q %*% crossprod(X, Y); b[1] / sqrt(Q[1, 1] * sum((Y - X %*% b)^2) / (length(Y) - 5)) }))
again <- mean(unlist(mclapply(1:60, function(i) { set.seed(i); k <- meta$iso %in% sample(ids, 86); a <- links(k); b <- links(!k); mean((rank(-b, na.last = "keep") <= 20)[which(rank(-a, na.last = "keep") <= 20)]) }, mc.cores = cores))); cat("links found again:", again, "by chance", 20 / 132, "\n")

# --- Five versions side by side, 2024: from the plain average to the index, and who is named as the weakest pillar
five <- list(none = combine(p, 0, "pfb"), published = A$published, proposed = A$pfb, soft = A$soft, map = A$map)
start <- sapply(names(five), function(n) index(if (n %in% c("none", "published")) p else Z)[y]); dees <- sapply(five, function(q) q$dee[y]); ranks <- apply(-dees, 2, rank)
W5 <- lapply(five, function(q) q$w[y, ]); path <- B[y, c("published", "pfb", "map")]; all3 <- path[, 1] == path[, 2] & path[, 2] == path[, 3]
trail <- c(all = mean(all3), first = mean(path[, 1] != path[, 2]), second = mean(path[, 2] != path[, 3]), back = mean(path[, 1] != path[, 2] & path[, 1] == path[, 3]), three = mean(apply(path, 1, function(x) length(unique(x))) == 3)); print(round(trail, 3))
named <- sapply(1:3, function(k) tabulate(path[, k], 12)); dimnames(named) <- list(pillars$name, c("published", "proposed", "map")); print(named); print(table(proposed = groups[of[path[, 2]]], map = groups[of[path[, 3]]]))
cat("spread of the five index values within a country: average", mean(apply(dees[, -1], 1, function(x) diff(range(x)))), "\n"); print(cor(dees, method = "s")[, 1:2])
for (i in c("IND", "HUN", "CHE", "PAN", "USA")) { k <- which(M$iso == i); print(round(rbind(start = start[k, ], dee = dees[k, ], rank = ranks[k, ]), 1)); print(pillars$name[path[k, ]]) }

one <- function(u) list(w = A[[u]]$w[y, ], dee = A[[u]]$dee[y], sub = A[[u]]$sub[y, ], lost = if (u != "soft") A[[u]]$lost[y, ], ref = if (u != "soft") A[[u]]$ref[y, ], b = B[y, u])
saveRDS(list(five = list(start = start, dee = dees, rank = ranks, w = W5, path = path, trail = trail, named = named), side = side, room = room, by_group = by_group, near = near, close = mean(close), other = other, choice = choice, spread = spread_falls, income = income, grow = grow, order = order_all, again = again, now = lapply(setNames(rules, rules), one)), "outputs/rules.rds")
w <- round(100 * A$soft$w, 1); w[is.na(p)] <- NA; colnames(w) <- paste0("Weight, soft minimum: ", pillars$name); d <- sapply(A[c("published", rules)], function(q) round(q$dee, 2)); colnames(d) <- c("DEE published", "DEE proposed", "DEE soft minimum", "DEE dependency map"); b <- apply(B[, c("published", rules)], 2, function(i) pillars$name[i]); colnames(b) <- paste("Weakest pillar,", c("published", "proposed", "soft minimum", "dependency map"))
write.csv(data.frame(meta[c("iso", "country", "year", "region", "income")], d, b, w, check.names = FALSE), "outputs/penalty_rules_2017_2024.csv", row.names = FALSE, na = "")
for (i in c("IND", "HUN", "CHE", "PAN", "KEN", "USA")) { k <- which(M$iso == i); cat(i, "| published", pillars$name[B[y, "published"][k]], "| soft", pillars$name[B[y, "soft"][k]], "| map", pillars$name[B[y, "map"][k]], "| DEE", round(sapply(A, function(q) q$dee[y][k]), 1), "| w pfb/soft", round(100 * A$pfb$w[y, ][k, o2[k, ]], 1), round(100 * A$soft$w[y, ][k, o2[k, ]], 1), "\n") }
