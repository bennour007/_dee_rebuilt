# The versions of the index, set by two dials, and the data for the interactive figures.
#   share    0 = pillars as published, 1 = the added step (level-adjusted pillars)
#   strength 1 = published penalty, 0 = none
#   rule     pfb = published penalty, soft = soft minimum, map = dependency map
source("R/00_structure.R"); source("R/01_engine.R"); library(readxl); library(jsonlite); library(parallel)
list2env(readRDS("outputs/base.rds"), globalenv()); r <- readRDS("outputs/results.rds"); attr(p, "exponents") <- attr(p, "target") <- NULL
wb <- "../RAW_DATA/DEE_2017_2024_V4_11_07_2026.xlsm"

# Published DE and EE: average-equalized variables -> four actors -> two ecosystems
vz <- v; ag <- c(20, 22, 24); vz[, ag][which(vz[, ag] == 0)] <- NA; ve <- equalize(vz); attr(ve, "exponents") <- attr(ve, "target") <- NULL
actor <- list(inf = c(1, 3, 5, 19, 21, 23), user = c(7, 9, 11, 13, 15, 17), inst = c(2, 4, 6, 8, 10, 12), agent = c(14, 16, 18, 20, 22, 24))
side <- function(m, a, b) 100 * rmean(cbind(rmean(m[, actor[[a]]]), rmean(m[, actor[[b]]])))
pub <- as.matrix(read_excel(wb, "database", "QW8:QX1391", col_names = FALSE, col_types = "numeric", .name_repair = "minimal"))
stopifnot(max(abs(cbind(side(ve, "inf", "user"), side(ve, "inst", "agent")) - pub)) < 1e-4)

y <- meta$year == 2024; P <- p[y, ]; Vy <- ve[y, ]; tp <- usual_table(p); tv <- usual_table(ve); stopifnot(!anyNA(tv$y))
adj <- function(X, share) adjust(X, share, usual(X, tp))
version <- function(share, strength) { z <- adj(P, share); h <- z - lost(z, strength); list(z = z, h = h, sub = sub_indices(h), dee = index(h)) }
# Option: the same step and penalty on the twelve variables of each side
penal_side <- function(a, b, share, strength) { k <- c(actor[[a]], actor[[b]]); z <- adjust(Vy, share, usual(Vy, tv)); z[, k] <- z[, k] - lost(z[, k], strength); side(z, a, b) }

# If one pillar rises by a point (table of usual scores held fixed), does the index ever fall?
gains <- function(share, strength) { base <- version(share, strength)$dee
  g <- sapply(1:12, function(j) { X <- P; X[, j] <- X[, j] + .01; z <- adj(X, share); index(z - lost(z, strength)) - base }); g[is.na(P)] <- NA; g }
old <- version(0, 1); r0 <- rank(-old$dee); lev <- level(P)
one <- function(share, strength) { q <- version(share, strength); g <- gains(share, strength); mv <- abs(rank(-q$dee) - r0); pen <- index(q$z) - q$dee
  data.frame(share, strength, r_before = avg_r(q$z), r_after = avg_r(q$h), r_sub = avg_r(q$sub), rho = cor(q$dee, old$dee, method = "s"), move = mean(mv), max_move = max(mv), sd = sd(q$dee), mean = mean(q$dee),
    penalty = mean(pen), penalty_level = if (strength) cor(pen, lev, method = "s") else NA, changed = mean(weakest(q$z) != weakest(P)), falls = mean(g < -1e-12, na.rm = TRUE)) }
grid <- do.call(rbind, Map(one, rep(c(0, .5, 1), 5), rep(c(0, 1, 2, 3, 4), each = 3))); print(round(grid, 3))
# Why the adjusted scores are not capped at 0 and 100: with a cap, some improvements would lower the index
capped <- function(X) { z <- pmin(pmax(adj(X, 1), 0), 1); index(z - lost(z)) }; c0 <- capped(P)
cap <- sapply(1:12, function(j) { X <- P; X[, j] <- X[, j] + .01; capped(X) - c0 }); cap[is.na(P)] <- NA; cap <- mean(cap < -1e-12, na.rm = TRUE); cat("with a cap", cap, "\n")
ks <- seq(1, 2, .1); safe <- sapply(ks, function(k) mean(gains(1, k) < -1e-12, na.rm = TRUE)); names(safe) <- ks; print(round(100 * safe, 2))

metrics <- function(share, strength, sides) { q <- version(share, strength); s <- if (sides) c(share, strength) else c(0, 0)
  cbind(DEE = q$dee, q$sub, DE = penal_side("inf", "user", s[1], s[2]), EE = penal_side("inst", "agent", s[1], s[2])) }
m <- list(none = metrics(0, 0, FALSE), published = metrics(0, 1, FALSE), proposed = metrics(1, 1, FALSE), stronger = metrics(1, 2, FALSE), halfway = metrics(.5, 1, FALSE), pub_sides = metrics(0, 1, TRUE), prop_sides = metrics(1, 1, TRUE))
stopifnot(max(abs(m$proposed[, "DEE"] - r$new)) < 1e-9, max(abs(m$published[, "DEE"] - r$old)) < 1e-9)
# The two other rules: with all six arrows, with one removed and one added, at two strengths
by_rule <- function(share, strength, rule, a = arrows) { q <- combine(adj(P, share), strength, rule, relies(a)); w <- q$w; colnames(w) <- paste0("w", 1:12); cbind(DEE = q$dee, q$sub, w) }
m <- c(m, list(soft = by_rule(1, 1, "soft"), soft_strong = by_rule(.5, 2.5, "soft"), map = by_rule(1, 1, "map"), map_strong = by_rule(.5, 2.5, "map"), map_changed = by_rule(1, 1, "map", c(arrows[-2], list(c(4, 1)))), pfb_weights = by_rule(1, 1, "pfb")))
# Share of one-point improvements that lower the index, for every setting of the dials and each rule
falls <- lapply(c("pfb", "soft", "map"), function(u) mclapply(seq(.25, 4, .25), function(k) sapply(seq(0, 1, .1), function(s) { f0 <- function(X) combine(adj(X, s), k, u)$dee; b0 <- f0(P)
  round(mean(sapply(1:12, function(j) { X <- P; X[, j] <- X[, j] + .01; ifelse(is.na(P[, j]), NA, f0(X) - b0) }) < -1e-10, na.rm = TRUE), 5) }), mc.cores = 6))
limit <- sapply(falls, function(f) { k <- which(sapply(f, function(x) x[11]) > 0); if (length(k)) .25 * (min(k) - 1) else 4 }); names(limit) <- c("pfb", "soft", "map"); cat("no harmful improvement up to strength", limit, "\n"); print(sapply(falls, function(f) f[[16]][11]))
saveRDS(list(grid = grid, m = m, safe = safe, cap = cap, limit = limit, falls4 = sapply(falls, function(f) f[[16]][11])), "outputs/versions.rds")

workbook <- unlist(read_excel(wb, "database", "QR8:QR1391", col_names = FALSE, col_types = "numeric", .name_repair = "minimal"), use.names = FALSE)
inc <- c("Low income", "Lower middle income", "Upper middle income", "High income"); a <- r$f$approaches; tr <- function(t) list(x = unname(t(t$x)), y = unname(t(t$y)))
write_json(list(iso = meta$iso, country = meta$country, year = meta$year, income = match(meta$income, inc) - 1, pillars = pillars$name, subs = unique(pillars$sub), falls = falls,
  workbook = round(workbook, 4), x = round(unname(p[, ]), 7), v = round(unname(ve[, ]), 7), tp = tr(tp), tv = tr(tv), target = r$f$eq$target,
  approaches = list(value = as.list(as.data.frame(round(a$value, 4))), random = unname(round(a$random, 4)))), "explorer/data.json", digits = 9, na = "null")
write_json(lapply(m, as.data.frame), "explorer/reference.json", digits = 9)
