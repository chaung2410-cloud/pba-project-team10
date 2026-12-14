# ==============================================================================
# Minimum wage and job satisfaction: Steps 1, 3, 4, 6, 7, 8, 9
#
# Treatment : first year a state's highest minimum wage (mw_max) is above $7.25
# Outcome   : job satisfaction score (stat)
# Sample A  : state-years with >= 10,000 valid tweets, 2013-2022
# Data      : the "Data" sheet of mw_jobsat_charts.xlsx
#
# Estimators (written out here, so no did / fixest packages are needed):
#   * Callaway-Sant'Anna: never-treated controls, no covariates, universal base
#     period, state-level bootstrap (resampling within each cohort)
#   * TWFE: state + year fixed effects, standard errors clustered by state
#
# HOW TO RUN: open this file in RStudio and click "Source". If the Excel file is
# not in the same folder, a window opens and you pick it (once).
# ==============================================================================

# ---- 0. packages -------------------------------------------------------------
need <- c("readxl", "dplyr", "tidyr", "ggplot2", "sandwich", "MASS")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss) > 0)
  stop("Install these packages first, then run again:\n  install.packages(c(",
       paste0('"', miss, '"', collapse = ", "), "))", call. = FALSE)
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2); library(sandwich)
})

# ---- 1. find the Excel file (any name starting with mw_jobsat_charts) --------
hits <- list.files(pattern = "^mw_jobsat_charts.*\\.xlsx$", ignore.case = TRUE)
file <- if (length(hits) > 0) hits[1] else file.choose()
cat("Using file:", file, "\n")
dir.create("output", showWarnings = FALSE)

B    <- 1000   # bootstrap draws (use 200 for a quick test)
SEED <- 7

# ---- 2. data -----------------------------------------------------------------
raw <- read_excel(file, sheet = "Data")
raw$y <- raw$stat
raw$G <- ifelse(raw$group == "treated", raw$first_cross_year, 0)
raw$G[is.na(raw$G)] <- 0
raw <- as.data.frame(raw)

make_sample <- function(floor = 10000, start = 2013, keep2012 = FALSE) {
  ok <- raw$validtweets >= floor & raw$Year >= start
  if (keep2012) ok <- ok | raw$Year == 2012
  raw[ok & !is.na(raw$y), ]
}
D <- make_sample()
cat("State-years:", nrow(D), "| treated states:", length(unique(D$state[D$G > 0])),
    "| never-treated:", length(unique(D$state[D$G == 0])), "  (expect 295 | 12 | 18)\n")

# ---- 3. Callaway-Sant'Anna ----------------------------------------------------
wmean <- function(x, w) {
  m <- !is.na(x)
  if (!any(m)) return(NA_real_)
  sum(x[m] * w[m]) / sum(w[m])
}

# state x year matrix, state cohorts, weights
make_panel <- function(d, w = NULL) {
  Y  <- tapply(d$y, list(d$state, d$Year), mean)
  st <- rownames(Y)
  G  <- d$G[match(st, d$state)]
  wv <- if (is.null(w)) rep(1, length(st)) else as.numeric(w[st])
  list(Y = Y, G = G, w = wv, years = as.numeric(colnames(Y)), st = st)
}

# ATT(g,t) for every cohort g and year t; base period = last observed year before g
att_cells <- function(Y, G, w, years) {
  out <- list(); k <- 0
  for (g in sort(unique(G[G > 0]))) {
    prior <- which(years < g)
    if (length(prior) == 0) next            # no pre-period (e.g. the 2013 cohort)
    b  <- max(prior)
    ig <- G == g
    for (j in seq_along(years)) {
      if (j == b) next
      dY <- Y[, j] - Y[, b]
      k <- k + 1
      out[[k]] <- data.frame(g = g, t = years[j], e = years[j] - g,
                             att = wmean(dY[ig], w[ig]) - wmean(dY[G == 0], w[G == 0]),
                             ng = sum(w[ig]))
    }
  }
  do.call(rbind, out)
}

# aggregate cells: event study, cohort effects, overall (group) and dynamic overall
EMIN <- -10; EMAX <- 10
aggregate_att <- function(cells, gs) {
  es <- setNames(rep(NA_real_, EMAX - EMIN + 1), paste0("es_", EMIN:EMAX))
  for (e in EMIN:EMAX) {
    c1 <- cells[cells$e == e, ]
    if (nrow(c1) > 0) es[paste0("es_", e)] <- weighted.mean(c1$att, c1$ng)
  }
  grp <- setNames(rep(NA_real_, length(gs)), paste0("grp_", gs))
  ngs <- setNames(rep(NA_real_, length(gs)), paste0("grp_", gs))
  post <- cells[cells$e >= 0, ]
  for (g in gs) {
    c1 <- post[post$g == g, ]
    if (nrow(c1) > 0) { grp[paste0("grp_", g)] <- mean(c1$att); ngs[paste0("grp_", g)] <- c1$ng[1] }
  }
  okg     <- !is.na(grp)
  overall <- if (any(okg)) weighted.mean(grp[okg], ngs[okg]) else NA_real_
  post_es <- es[paste0("es_", 0:EMAX)]
  dyn     <- if (any(!is.na(post_es))) mean(post_es, na.rm = TRUE) else NA_real_
  c(es, grp, overall = overall, dynamic = dyn)
}

# estimate + stratified state bootstrap
cs_estimate <- function(d, w = NULL, B = 1000, seed = SEED) {
  p  <- make_panel(d, w)
  gs <- sort(unique(p$G[p$G > 0]))
  cells <- att_cells(p$Y, p$G, p$w, p$years)
  est   <- aggregate_att(cells, gs)
  set.seed(seed)
  strata <- split(seq_along(p$G), p$G)
  boot <- matrix(NA_real_, B, length(est), dimnames = list(NULL, names(est)))
  for (b in 1:B) {
    idx <- unlist(lapply(strata, function(ix) ix[sample.int(length(ix), length(ix), replace = TRUE)]),
                  use.names = FALSE)
    cb  <- att_cells(p$Y[idx, , drop = FALSE], p$G[idx], p$w[idx], p$years)
    if (!is.null(cb)) boot[b, ] <- aggregate_att(cb, gs)
  }
  se  <- apply(boot, 2, sd, na.rm = TRUE)
  res <- data.frame(name = names(est), est = as.numeric(est), se = as.numeric(se), row.names = NULL)
  res <- res[!is.na(res$est), ]
  res$lo <- res$est - 1.96 * res$se
  res$hi <- res$est + 1.96 * res$se
  res$p  <- 2 * (1 - pnorm(abs(res$est / res$se)))
  list(res = res, cells = cells, boot = boot, p = p)
}

get <- function(res, nm) res[res$name == nm, , drop = FALSE]

# ---- 4. TWFE ------------------------------------------------------------------
twfe_sample <- function(d) {                       # drop treated states with no pre-period
  has_pre <- unique(d$state[d$G > 0 & d$Year < d$G])
  d[d$G == 0 | d$state %in% has_pre, ]
}
cluster_fit <- function(form, d, wt = NULL) {
  m  <- if (is.null(wt)) lm(form, data = d) else lm(form, data = d, weights = wt)
  vc <- vcovCL(m, cluster = d$state)
  list(coef = coef(m), se = sqrt(diag(vc)))
}
twfe_overall <- function(d, w = NULL) {
  d <- twfe_sample(d)
  d$D <- as.numeric(d$G > 0 & d$Year >= d$G)
  wt <- if (is.null(w)) NULL else as.numeric(w[d$state])
  f <- cluster_fit(y ~ D + factor(state) + factor(Year), d, wt)
  b <- f$coef[["D"]]; s <- f$se[["D"]]
  data.frame(est = b, se = s, lo = b - 1.96 * s, hi = b + 1.96 * s,
             p = 2 * (1 - pnorm(abs(b / s))))
}
twfe_event <- function(d, emin = -5, emax = 5, lead_bin = -6, lag_bin = 6) {
  d <- twfe_sample(d)
  rel <- ifelse(d$G > 0, d$Year - d$G, NA)
  lab <- function(e) ifelse(e < 0, paste0("em", abs(e)), paste0("ep", e))   # valid column names
  terms <- character(0)
  for (e in setdiff(emin:emax, -1)) {
    v <- as.numeric(!is.na(rel) & rel == e)
    if (sum(v) > 0) { d[[lab(e)]] <- v; terms <- c(terms, lab(e)) }
  }
  v <- as.numeric(!is.na(rel) & rel <= lead_bin); if (sum(v) > 0) { d$e_lead <- v; terms <- c(terms, "e_lead") }
  v <- as.numeric(!is.na(rel) & rel >= lag_bin);  if (sum(v) > 0) { d$e_lag  <- v; terms <- c(terms, "e_lag") }
  f <- cluster_fit(as.formula(paste("y ~", paste(terms, collapse = " + "), "+ factor(state) + factor(Year)")), d)
  out <- data.frame(e = integer(0), est = numeric(0), se = numeric(0))
  for (e in emin:emax) {
    nm <- lab(e)
    if (e == -1) out <- rbind(out, data.frame(e = e, est = 0, se = 0))
    else if (nm %in% names(f$coef)) out <- rbind(out, data.frame(e = e, est = f$coef[[nm]], se = f$se[[nm]]))
  }
  out$lo <- out$est - 1.96 * out$se; out$hi <- out$est + 1.96 * out$se
  out
}

# ---- 5. run the main estimates ------------------------------------------------
cat("\nRunning the main estimates (bootstrap with", B, "draws)...\n")
main  <- cs_estimate(D, B = B)
res   <- main$res
tw    <- twfe_overall(D)
tw_ev <- twfe_event(D)

# joint test of the leads e = -5..-2 (bootstrap covariance)
lead_names <- paste0("es_", -5:-2); lead_names <- lead_names[lead_names %in% res$name]
bb <- main$boot[, lead_names, drop = FALSE]; bb <- bb[complete.cases(bb), , drop = FALSE]
bv <- res$est[match(lead_names, res$name)]
chi <- as.numeric(t(bv) %*% MASS::ginv(cov(bb)) %*% bv)
pre_p <- 1 - pchisq(chi, length(lead_names))

cohorts <- sort(unique(D$G[D$G > 0]))
cat("\n--- Step 6: overall ATT ---\n")
print(rbind(data.frame(method = "Dynamic (avg of post effects)", get(res, "dynamic")[, -1]),
            data.frame(method = "Group (cohort-weighted)",     get(res, "overall")[, -1])), digits = 3, row.names = FALSE)
cat("\nJoint test of leads e=-5..-2: chi2 =", round(chi, 2), " p =", round(pre_p, 3), "\n")

es_cs <- res[grepl("^es_", res$name), ]
es_cs$e <- as.numeric(sub("es_", "", es_cs$name))
es_cs <- es_cs[es_cs$e >= -5 & es_cs$e <= 5, c("e", "est", "se", "lo", "hi", "p")]
cat("\n--- Step 6: CS event study ---\n"); print(es_cs, digits = 3, row.names = FALSE)
cat("\n--- Step 6: TWFE event study ---\n"); print(tw_ev, digits = 3, row.names = FALSE)

# ---- 6. Step 7: cohort effects; 2013 cohort needs the thin 2012 data ----------
withthin <- cs_estimate(make_sample(keep2012 = TRUE), B = B)$res
g7 <- res[grepl("^grp_", res$name), ]
g7$cohort <- as.numeric(sub("grp_", "", g7$name)); g7$note <- "baseline sample"
x13 <- get(withthin, "grp_2013")
if (nrow(x13) == 1) {
  x13$cohort <- 2013; x13$note <- "uses thin 2012 data as base year"
  g7 <- rbind(g7, x13)
}
g7 <- g7[order(g7$cohort), ]
g7$states <- sapply(g7$cohort, function(g) length(unique(D$state[D$G == g])))
g7$significant <- ifelse(g7$lo > 0 | g7$hi < 0, "Yes", "No")
cat("\n--- Step 7: cohort effects ---\n")
print(g7[, c("cohort", "states", "est", "se", "lo", "hi", "p", "significant", "note")], digits = 3, row.names = FALSE)

# ---- 7. Step 8: overall comparison --------------------------------------------
s8 <- rbind(data.frame(estimator = "CS (group-weighted)", get(res, "overall")[, c("est", "se", "lo", "hi", "p")]),
            data.frame(estimator = "CS (dynamic)",        get(res, "dynamic")[, c("est", "se", "lo", "hi", "p")]),
            data.frame(estimator = "TWFE", tw))
cat("\n--- Step 8: overall ATT ---\n"); print(s8, digits = 3, row.names = FALSE)

# ---- 8. Step 9: robustness -----------------------------------------------------
spec <- function(d, label, w = NULL) {
  r  <- cs_estimate(d, w = w, B = B)$res
  o  <- get(r, "overall")
  t  <- twfe_overall(d, w = w)
  data.frame(spec = label,
             CS = if (nrow(o)) o$est else NA, CS_se = if (nrow(o)) o$se else NA,
             CS_lo = if (nrow(o)) o$lo else NA, CS_hi = if (nrow(o)) o$hi else NA,
             TWFE = t$est, TWFE_se = t$se, TWFE_lo = t$lo, TWFE_hi = t$hi,
             treated = length(unique(d$state[d$G > 0])), never = length(unique(d$state[d$G == 0])))
}
# 9.1 thresholds: first year mw_max is strictly above T (states that never get there drop out)
retime <- function(T) {
  tr <- raw[raw$G > 0 & raw$mw_max > T, ]
  fc <- tapply(tr$Year, tr$state, min)
  d  <- make_sample()
  d  <- d[d$G == 0 | d$state %in% names(fc), ]
  d$G <- ifelse(d$G == 0, 0, as.numeric(fc[d$state]))
  d
}
tr_all <- raw[raw$G > 0, ]
years_tbl <- data.frame(state = sort(unique(tr_all$state)))
for (T in c(7.25, 8, 9)) {
  z <- tapply(tr_all$Year[tr_all$mw_max > T], tr_all$state[tr_all$mw_max > T], min)
  years_tbl[[paste0("above_", T)]] <- as.numeric(z[years_tbl$state])
}
cat("\n--- Step 9.1: treatment year by threshold (NA = never) ---\n"); print(years_tbl, row.names = FALSE)

# 9.3 Sample B: states first treated after 2019 count as never-treated
Bsamp <- D[D$Year <= 2019, ]; Bsamp$G[Bsamp$G > 2019] <- 0
cat("\nRunning robustness checks (this takes a few minutes)...\n")
res9 <- rbind(
  spec(D,                                         "Baseline > $7.25"),
  spec(retime(8),                                 "Alternative > $8.00"),
  spec(retime(9),                                 "Alternative > $9.00"),
  spec(make_sample(floor = 5000),                 "Tweet minimum 5,000"),
  spec(make_sample(floor = 25000),                "Tweet minimum 25,000"),
  spec(make_sample(keep2012 = TRUE),              "Include 2012 (thin)"),
  spec(D, "Weighted by mean valid tweets", w = tapply(D$validtweets, D$state, mean)),
  spec(Bsamp,                                     "B: 2013-2019"),
  spec(D[D$Year != 2020, ],                       "C: excl. 2020"),
  spec(D[!D$Year %in% 2020:2021, ],               "C-alt: excl. 2020-21"),
  spec(D[D$G != 2014, ],                          "Leave out 2014 cohort"),
  spec(D[D$G != 2015, ],                          "Leave out 2015 cohort"),
  spec(D[D$G != 2021, ],                          "Leave out 2021 cohort")
)
cat("\n--- Step 9: robustness (overall ATT) ---\n"); print(res9, digits = 3, row.names = FALSE)

# ---- 9. charts ------------------------------------------------------------------
col_coh <- c("2013" = "#1b9e77", "2014" = "#d95f02", "2015" = "#7570b3", "2021" = "#e7298a", "Never" = "#444444")
theme_set(theme_minimal(base_size = 11))
plots <- list()

# Step 1: heatmap
ord <- raw %>% group_by(state) %>% summarise(G = first(G), w22 = last(mw_max), .groups = "drop") %>%
  mutate(k = ifelse(G == 0, 9999, G)) %>% arrange(k, desc(w22))
# Main version: ggplot2 heatmap (white gridlines, colour legend, boxed first year)
hm <- raw %>% mutate(state = factor(state, levels = rev(ord$state)))
bx <- raw %>% filter(G > 0, Year == G) %>% mutate(state = factor(state, levels = rev(ord$state)))
plots$step1_heatmap <- ggplot(hm, aes(factor(Year), state, fill = mw_max)) +
  geom_tile(colour = "white", linewidth = .3) +
  geom_tile(data = bx, fill = NA, colour = "black", linewidth = .9) +
  scale_fill_viridis_c(option = "plasma", name = "Minimum\nwage ($)") +
  labs(title = "Step 1. State minimum wage by year (boxed = first year above $7.25)",
       x = "Year", y = NULL) +
  theme(panel.grid = element_blank(), axis.text.y = element_text(size = 7))

# Backup version in plain R graphics, used only if ggplot2 cannot draw the one above
draw_base_heatmap <- function(compact = FALSE) {
  yrs <- sort(unique(raw$Year)); sts <- rev(ord$state)
  M <- sapply(yrs, function(y) raw$mw_max[match(paste(sts, y), paste(raw$state, raw$Year))])
  cols <- hcl.colors(50, "plasma"); zl <- c(min(M, na.rm = TRUE), max(M, na.rm = TRUE))
  op <- par(mar = if (compact) c(3, 7, 2, 1) else c(4, 10, 3, 6)); on.exit(par(op))
  image(x = seq_along(yrs), y = seq_along(sts), z = t(M), col = cols, zlim = zl,
        axes = FALSE, xlab = "", ylab = "",
        main = "Step 1. State minimum wage by year (box = first year above $7.25)",
        cex.main = if (compact) .8 else 1.1)
  abline(v = seq(.5, length(yrs) + .5, 1), h = seq(.5, length(sts) + .5, 1), col = "white", lwd = .6)
  axis(1, at = seq_along(yrs), labels = yrs, cex.axis = if (compact) .6 else .9, gap.axis = 0)
  axis(2, at = seq_along(sts), labels = sts, las = 1, cex.axis = if (compact) .45 else .7)
  for (i in seq_along(sts)) {
    g <- raw$G[match(sts[i], raw$state)]
    if (g > 0) rect(match(g, yrs) - .5, i - .5, match(g, yrs) + .5, i + .5, border = "black", lwd = 2)
  }
  if (!compact) {                                   # colour legend on the right
    u <- par("usr"); h <- (u[4] - u[3]) * .5; y0 <- u[3] + (u[4] - u[3]) * .25
    par(xpd = NA)
    for (k in 1:50) rect(u[2] + .6, y0 + (k - 1) * h / 50, u[2] + 1.2, y0 + k * h / 50, col = cols[k], border = NA)
    tk <- pretty(zl, 4); tk <- tk[tk >= zl[1] & tk <= zl[2]]
    text(u[2] + 1.4, y0 + (tk - zl[1]) / diff(zl) * h, tk, adj = 0, cex = .8)
    text(u[2] + .6, y0 + h + (u[4] - u[3]) * .04, "Wage ($)", adj = 0, cex = .8)
    par(xpd = FALSE)
  }
}
step1_ok <- tryCatch({ pdf(NULL); print(plots$step1_heatmap); dev.off(); TRUE },
                     error = function(e) { try(dev.off(), silent = TRUE); FALSE })
if (!step1_ok) { cat("ggplot2 could not draw the heatmap; using the plain-R version instead.\n")
                 plots$step1_heatmap <- NULL }

# Step 3: distribution by year
plots$step3_boxplot <- ggplot(D, aes(factor(Year), y)) +
  geom_boxplot(fill = "lightblue", outlier.colour = "red", outlier.size = 1) +
  labs(title = "Step 3. Distribution of job satisfaction by year (>= 10,000 tweets)",
       x = "Year", y = "Job satisfaction score")
step3_by_year <- D %>% group_by(Year) %>%
  summarise(n = n(), q25 = quantile(y, .25), median = median(y), q75 = quantile(y, .75),
            min = min(y), max = max(y), .groups = "drop")

# Step 4: cohort trends + indexed minimum wage
D$cohort <- ifelse(D$G == 0, "Never", as.character(D$G))
coh <- D %>% group_by(cohort, Year) %>% summarise(m = mean(y), .groups = "drop")
plots$step4_cohort_trends <- ggplot(coh, aes(Year, m, colour = cohort)) +
  geom_line(linewidth = 1) + geom_point(size = 1.4) +
  geom_vline(xintercept = c(2013, 2014, 2015, 2021), linetype = "dashed",
             colour = unname(col_coh[c("2013", "2014", "2015", "2021")]), alpha = .6) +
  scale_colour_manual(values = col_coh) + scale_x_continuous(breaks = 2013:2022) +
  labs(title = "Step 4. Average job satisfaction by treatment cohort",
       x = "Year", y = "Mean job satisfaction", colour = "Cohort")
mwi <- raw %>% mutate(cohort = ifelse(G == 0, "Never", as.character(G))) %>%
  group_by(cohort, Year) %>% summarise(mw = mean(mw_max), .groups = "drop") %>%
  group_by(cohort) %>% mutate(index = mw / mw[Year == 2011] * 100) %>% ungroup()
plots$step4b_indexed_mw <- ggplot(mwi, aes(Year, index, colour = cohort)) + geom_line(linewidth = 1) +
  scale_colour_manual(values = col_coh) +
  labs(title = "Step 4 (additional). Minimum wage, indexed (2011 = 100)", y = "Index")

# Step 6: event study, CS vs TWFE
ev <- rbind(data.frame(es_cs[, c("e", "est", "se")], estimator = "CS"),
            data.frame(e = -1, est = 0, se = 0, estimator = "CS"),
            data.frame(tw_ev[, c("e", "est", "se")], estimator = "TWFE"))
ev$lo <- ev$est - 1.96 * ev$se; ev$hi <- ev$est + 1.96 * ev$se
plots$step6_event_study <- ggplot(ev, aes(e, est, colour = estimator, shape = estimator)) +
  geom_hline(yintercept = 0) + geom_vline(xintercept = -.5, linetype = "dashed") +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = .35)) +
  scale_x_continuous(breaks = -5:5) +
  scale_colour_manual(values = c(CS = "#1f4e79", TWFE = "#d95f02")) +
  labs(title = "Step 6. Event study: CS vs. TWFE (reference e = -1)",
       x = "Years relative to first year above $7.25", y = "Effect on job satisfaction (95% CI)")

# Step 7: cohort effects
plots$step7_group_att <- ggplot(g7, aes(est, factor(cohort), colour = significant)) +
  geom_vline(xintercept = 0) + geom_pointrange(aes(xmin = lo, xmax = hi)) +
  scale_colour_manual(values = c(Yes = "#1b9e77", No = "grey55"), guide = "none") +
  labs(title = "Step 7. Group-specific ATT by cohort (CS)", x = "ATT (95% CI)", y = "Cohort")

# Step 8: overall ATT
plots$step8_overall_att <- ggplot(s8, aes(est, estimator)) + geom_vline(xintercept = 0) +
  geom_pointrange(aes(xmin = lo, xmax = hi), colour = "#1f4e79") +
  labs(title = "Step 8. Overall ATT: CS vs. TWFE", x = "ATT (95% CI)", y = NULL)

# Step 9: robustness
r9 <- rbind(data.frame(spec = res9$spec, estimator = "CS",   est = res9$CS,   lo = res9$CS_lo,   hi = res9$CS_hi),
            data.frame(spec = res9$spec, estimator = "TWFE", est = res9$TWFE, lo = res9$TWFE_lo, hi = res9$TWFE_hi))
r9$spec <- factor(r9$spec, levels = rev(res9$spec))
plots$step9_robustness <- ggplot(r9, aes(est, spec, colour = estimator, shape = estimator)) +
  geom_vline(xintercept = 0) +
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = .5)) +
  scale_colour_manual(values = c(CS = "#1f4e79", TWFE = "#d95f02")) +
  labs(title = "Step 9. Robustness of the overall ATT", x = "ATT (95% CI)", y = NULL)

# ---- 10. save everything --------------------------------------------------------
# Each chart is saved on its own. If ggsave() fails (some ggplot2 4.x installs do),
# we try again with R's basic png() device, and if that fails we just report it.
save_plot <- function(p, file, w, h) {
  ok <- tryCatch({ ggsave(file, p, width = w, height = h, dpi = 170); TRUE }, error = function(e) FALSE)
  if (!ok) ok <- tryCatch({ png(file, width = w, height = h, units = "in", res = 170); print(p); dev.off(); TRUE },
                          error = function(e) { try(dev.off(), silent = TRUE); FALSE })
  if (!ok) cat("  Could not draw:", basename(file), "\n")
  invisible(ok)
}
for (n in names(plots))
  save_plot(plots[[n]], file.path("output", paste0(n, ".png")), 9, ifelse(n == "step1_heatmap", 8, 5))
if (!step1_ok) { png("output/step1_heatmap.png", width = 9, height = 8, units = "in", res = 170); draw_base_heatmap(); invisible(dev.off()) }
write.csv(step3_by_year, "output/step3_by_year.csv", row.names = FALSE)
write.csv(es_cs,         "output/step6_cs_event_study.csv", row.names = FALSE)
write.csv(tw_ev,         "output/step6_twfe_event_study.csv", row.names = FALSE)
write.csv(g7,            "output/step7_cohort_effects.csv", row.names = FALSE)
write.csv(s8,            "output/step8_overall.csv", row.names = FALSE)
write.csv(years_tbl,     "output/step9_treatment_years.csv", row.names = FALSE)
write.csv(res9,          "output/step9_robustness.csv", row.names = FALSE)
cat("\nDone. Tables are in:", normalizePath("output"), "\n")
cat("ggplot2 version:", as.character(packageVersion("ggplot2")), "\n")

# show the charts in the RStudio Plots tab (use the arrows); a failing chart is skipped
if (!step1_ok) tryCatch(draw_base_heatmap(compact = TRUE),
         error = function(e) cat("  Heatmap is saved in output/step1_heatmap.png (the Plots pane is too small to show it).\n"))
for (n in names(plots)) tryCatch(print(plots[[n]]), error = function(e) cat("  Could not show:", n, "\n"))
