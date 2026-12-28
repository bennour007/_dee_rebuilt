# Static figures for the Word version. The web version draws the same figures from explorer/.
source("R/00_structure.R"); source("R/01_engine.R"); library(ggplot2); library(patchwork); library(ggrepel)
r <- readRDS("outputs/results.rds"); f <- r$f; M <- r$M; nm <- pillars$name; G <- 100 * level(r$P)
blue <- "#257de0"; orange <- "#f47230"; ink <- "#191919"; grey <- "#666666"; pale <- "#c9c9c9"; inc <- c("Low income", "Lower middle income", "Upper middle income", "High income")
short <- c("Openness","Competition","Security","Literacy","Privacy","Rights","Networking","Matchmaking","Finance","Absorption","Startup","Scaleup")
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), text = element_text(colour = ink),
  panel.grid.major = element_line(colour = "#ececec", linewidth = .3), axis.text = element_text(colour = grey), strip.text = element_text(face = "bold", hjust = 0, size = 11), plot.background = element_rect(fill = "white", colour = NA)))
save <- function(name, g, w, h) ggsave(file.path("figures", name), g, width = w, height = h, dpi = 220)
at <- function(iso) which(M$iso == iso); i <- at("IND")

# 1. The penalty for one country
x <- 100 * r$P[i, ]; h <- 100 * r$H[i, ]; d <- data.frame(p = factor(short, rev(short)), x, h, lost = x - h, dist = x - min(x), low = x == min(x))
a <- ggplot(d, aes(y = p)) + geom_col(aes(x), fill = "#fbd0b8", width = .65) + geom_col(aes(h, fill = low), width = .65) + geom_text(aes(x + 2, label = ifelse(low, sprintf("%.0f: the weakest", x), sprintf("%.0f \u2212 %.1f", x, lost))), hjust = 0, size = 3) +
  scale_fill_manual(values = c(blue, orange), guide = "none") + scale_x_continuous(limits = c(0, 112), breaks = c(0, 25, 50, 75, 100)) + labs(x = "Pillar score (pale: points lost)", y = NULL) + theme(axis.text.y = element_text(colour = ink))
b <- ggplot(d, aes(dist, lost)) + geom_function(fun = function(d) 100 * (d / 100 - 1 + exp(-d / 100)), colour = blue, linewidth = .8) + geom_point(aes(colour = low), size = 2.6) + geom_text_repel(data = d[d$lost == max(d$lost) | d$low, ], aes(label = p), size = 3.2, seed = 1, nudge_x = -3, nudge_y = .6) + scale_colour_manual(values = c(blue, orange), guide = "none") + labs(x = "Distance to the weakest pillar", y = "Points lost")
save("fig1_penalty.png", a + b, 9, 4)

# 2. Correlation in three pictures
long <- function(m, tag) { R <- cor(m, use = "pairwise"); d <- expand.grid(a = 1:12, b = 1:12); d$r <- as.vector(R); d$tag <- sprintf("%s\naverage %.2f", tag, avg_r(m)); d[d$a > d$b, ] }
d <- rbind(long(r$P, "Before the penalty"), long(r$H, "After the penalty"), long(r$S, "Distance from usual")); d$tag <- factor(d$tag, unique(d$tag))
g <- ggplot(d, aes(factor(b, 1:12), factor(a, 12:1), fill = r)) + geom_tile(colour = "white", linewidth = .6) + facet_wrap(~tag) + scale_fill_gradient2(low = orange, mid = "#f2f2f2", high = blue, limits = c(-1, 1), name = "Correlation   ") +
  scale_x_discrete(labels = short) + scale_y_discrete(labels = rev(short)[-12]) + labs(x = NULL, y = NULL) + coord_equal() + theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = .5), panel.grid = element_blank(), legend.position = "bottom", legend.key.width = unit(1.2, "cm"), legend.key.height = unit(.25, "cm"))
save("fig2_correlation.png", g, 9.6, 4.6)

# 3. What each approach achieves
v <- f$approaches$value[8, ]; q <- f$approaches$random[, 8]; w <- c("Published, after the penalty", "Published, before the penalty", "AI firms left out of Digital Absorption", "1,000 random sets of weights", "Weights tuned to lower the correlation", "Distance from usual at the same GDP per capita", "Distance from usual at the same level")
b <- data.frame(what = factor(w, rev(w)), r = c(v["penalised"], v["unpenalised"], v["no_ai"], q[2], v["tuned"], v["gdp"], v["distance"]), kind = factor(c("As published", "As published", rep("Change the weights", 3), rep("Change what a pillar is compared with", 2)), c("As published", "Change the weights", "Change what a pillar is compared with")))
g <- ggplot(b, aes(r, what)) + geom_vline(xintercept = 0, colour = grey, linewidth = .4) + geom_segment(aes(x = 0, xend = r, yend = what), colour = pale, linewidth = .8) + annotate("segment", x = q[1], xend = q[3], y = 4, yend = 4, colour = orange, linewidth = 2.4) + geom_point(aes(colour = kind), size = 4) +
  geom_text(aes(label = sub("-", "\u2212", sprintf("%.2f", r)), hjust = ifelse(r < 0, 1.6, -.6)), size = 3.6, colour = ink) + scale_colour_manual(values = c(grey, orange, blue), name = NULL) + scale_x_continuous(limits = c(-.2, 1), breaks = seq(0, 1, .25)) + labs(x = "Average correlation between the twelve pillars, 2024", y = NULL) + theme(legend.position = "top", panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink, size = 10))
save("fig3_approaches.png", g, 8.6, 3.7)

# 4. The usual score, one pillar
j <- 4; s <- data.frame(l = 100 * level(r$P[, -j]), x = 100 * r$P[, j], u = 100 * r$U[, j], iso = M$iso, c = M$country); k <- s[s$iso %in% c("IND", "HUN", "CHE", "PAN"), ]; k$lab <- sub("-", "\u2212", sprintf("%s (%+.0f)", k$c, k$x - k$u)); tb <- data.frame(l = 100 * f$tab$x[, j], x = 100 * f$tab$y[, j])
g <- ggplot(s, aes(l, x)) + geom_point(colour = pale, size = 1.8) + geom_line(aes(y = u), colour = ink, linewidth = .8) + geom_point(data = tb, shape = 15, size = 2.6, colour = ink) + geom_segment(data = k, aes(xend = l, yend = u), colour = orange, linewidth = .8) + geom_point(data = k, colour = orange, size = 3) +
  geom_text_repel(data = k, aes(label = lab), size = 3.5, colour = ink, nudge_x = 9, nudge_y = -6, min.segment.length = 2, seed = 1) + annotate("text", x = 2, y = 48, label = "Usual score: average of all\ncountries in each band", size = 3.4, colour = ink, hjust = 0) + scale_x_continuous(limits = c(0, 100)) + labs(x = "Level of the country: average of its other eleven pillars", y = "Digital Literacy, after equalization")
save("fig4_usual.png", g, 6.8, 4.1)

# 5. Equal on average, and equal at each level
b7 <- 3; e <- f$eq; tg <- c("All countries,\nafter Average Equalization", "Countries at level 40 to 60,\nafter Average Equalization", "Countries at level 40 to 60,\nwith the added step")
d <- data.frame(pillar = factor(rep(nm, 3), rev(nm)), v = c(e$pooled, e$now_p[b7, ], e$now_z[b7, ]), tag = factor(rep(tg, each = 12), tg)); d$ref <- ave(d$v, d$tag)
g <- ggplot(d, aes(v, pillar)) + geom_vline(aes(xintercept = ref), colour = ink, linewidth = .5) + geom_segment(aes(x = ref, xend = v, yend = pillar), colour = pale, linewidth = 1.1) + geom_point(aes(colour = tag == tg[3]), size = 2.6) + geom_text(aes(label = sprintf("%.0f", v), hjust = ifelse(v < ref - .5, 1.7, -.7)), size = 3, colour = ink) + facet_wrap(~tag) +
  scale_colour_manual(values = c(blue, orange), guide = "none") + scale_x_continuous(limits = c(0, 88), breaks = c(0, 20, 40, 60, 80)) + labs(x = "Average pillar score, 2017\u20132024", y = NULL) + theme(axis.text.y = element_text(colour = ink))
save("fig5_equal.png", g, 9.2, 4.2)

# 6. Taking the level out, two pillars
tg <- c("Level + distance", "Half of the level taken out", "Distance from usual"); d <- do.call(rbind, lapply(1:3, function(k) { z <- 100 * r$S + (1 - (k - 1) / 2) * G; data.frame(a = z[, 4], b = z[, 12], inc = factor(M$income, inc), tag = sprintf("%s\ncorrelation %s", tg[k], sub("-", "\u2212", sprintf("%.2f", cor(z[, 4], z[, 12], use = "p"))))) })); d$tag <- factor(d$tag, unique(d$tag))
g <- ggplot(d[!is.na(d$inc), ], aes(a, b)) + geom_point(aes(colour = inc), size = 1.7) + facet_wrap(~tag) + coord_equal(xlim = c(-50, 105), ylim = c(-50, 105)) + scale_colour_manual(values = c("#a9cdf5", "#6aa7ec", "#257de0", "#0f4a93"), name = NULL) + labs(x = "Digital Literacy", y = "Digital Scaleup Support") + theme(legend.position = "bottom")
save("fig6_level_distance.png", g, 8.8, 4)

# 7. The index step by step, one country, two versions
st <- c("A. Pillar", "B. Level-adjusted", "C. Points lost", "D. Penalised pillar"); vs <- c("Published", "Proposed")
d <- do.call(rbind, lapply(1:2, function(k) { x <- 100 * r$P[i, ]; z <- 100 * (if (k == 1) r$P else r$Z)[i, ]; h <- 100 * (if (k == 1) r$H else r$HZ)[i, ]
  data.frame(version = vs[k], pillar = short, step = rep(st, each = 12), v = c(x, z, z - h, h), low = rep(z == min(z), 4), usual = c(100 * r$U[i, ], rep(NA, 36))) }))
d$version <- factor(d$version, vs); d$step <- factor(d$step, st); d$pillar <- factor(d$pillar, rev(short))
g <- ggplot(d, aes(y = pillar)) + geom_segment(aes(x = 0, xend = v, yend = pillar, colour = low), linewidth = 2.6) + geom_point(aes(v, colour = low), size = 2.2) + geom_point(aes(usual), shape = 124, size = 3.6, colour = ink, na.rm = TRUE) + facet_grid(version ~ step, scales = "free_x") +
  scale_colour_manual(values = c(`FALSE` = blue, `TRUE` = orange), guide = "none") + scale_x_continuous(n.breaks = 4) + labs(x = "Points", y = NULL) + theme(axis.text.y = element_text(colour = ink, size = 8.5), panel.spacing.x = unit(.9, "lines"))
save("fig7_build.png", g, 9, 5.6)

# 8. Four countries
pk <- c("IND", "HUN", "CHE", "PAN"); q <- do.call(rbind, lapply(pk, function(c) { k <- at(c); data.frame(country = sprintf("%s (DEE %.0f)", M$country[k], r$old[k]), pillar = nm, x = 100 * r$P[k, ], u = 100 * r$U[k, ], a = 1:12 == r$w_old[k], b = 1:12 == r$w_new[k]) }))
q$country <- factor(q$country, unique(q$country)); q$pillar <- factor(q$pillar, rev(nm)); q$note <- ifelse(q$a & q$b, "lowest, and furthest\nbelow usual", ifelse(q$a, "lowest score", ifelse(q$b, "furthest below usual", "")))
g <- ggplot(q, aes(y = pillar)) + geom_segment(aes(x = u, xend = x, yend = pillar), colour = pale, linewidth = 1.1) + geom_point(aes(u, colour = "Usual at this level"), shape = 124, size = 4) + geom_point(aes(x, colour = "Country's score"), size = 2.6) + geom_text(aes(x = pmax(x, u) + 3, label = note), hjust = 0, size = 2.9, lineheight = .9, colour = ink, fontface = "bold") +
  facet_wrap(~country) + scale_colour_manual(values = c("Country's score" = blue, "Usual at this level" = ink), name = NULL, guide = guide_legend(override.aes = list(shape = c(16, 124), size = c(2.6, 4)))) + scale_x_continuous(limits = c(15, 128), breaks = c(25, 50, 75, 100)) + labs(x = "Pillar score", y = NULL) + theme(legend.position = "top")
save("fig8_countries.png", g, 8.8, 6.4)

# 9. Weakest pillar by income group
sh <- function(w, tag) { t <- table(factor(w, 1:12), factor(M$income, inc)); d <- as.data.frame(sweep(t, 2, colSums(t), "/")); names(d) <- c("pillar", "income", "share"); d$tag <- tag; d }
d <- rbind(sh(r$w_old, "Published: lowest score"), sh(r$w_new, "Proposed: furthest below usual")); d$tag <- factor(d$tag, unique(d$tag)); n <- table(factor(M$income, inc))
g <- ggplot(d, aes(income, factor(pillar, 12:1), fill = 100 * share)) + geom_tile(colour = "white", linewidth = 1) + geom_text(aes(label = ifelse(share == 0, "", sprintf("%.0f%%", 100 * share)), colour = share > .25), size = 3, show.legend = FALSE) + facet_wrap(~tag) + scale_fill_gradient(low = "#f4f7fb", high = "#1c5fae", guide = "none") + scale_colour_manual(values = c(ink, "white")) +
  scale_x_discrete(labels = sprintf("%s\n(%d)", c("Low", "Lower\nmiddle", "Upper\nmiddle", "High"), n)) + scale_y_discrete(labels = rev(nm)) + labs(x = "Income group (number of countries)", y = NULL) + theme(panel.grid = element_blank(), axis.text = element_text(colour = ink))
save("fig9_income.png", g, 8.4, 4.6)

# 10. Rankings
z <- data.frame(o = rank(-r$old), n = rank(-r$new), c = M$country); big <- abs(z$o - z$n) >= 7
g <- ggplot(z, aes(o, n)) + geom_abline(colour = grey, linewidth = .4) + geom_point(colour = blue, size = 1.6, alpha = .7) + geom_text_repel(data = z[big, ], aes(label = c), size = 3.2, seed = 2, nudge_y = -9, nudge_x = 6) + scale_x_reverse() + scale_y_reverse() + coord_equal() + labs(x = "Rank, published DEE Index", y = "Rank, proposed version")
save("fig10_ranks.png", g, 4.8, 4.6)
