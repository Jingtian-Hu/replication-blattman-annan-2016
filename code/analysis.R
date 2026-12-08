# Replication and extension of Blattman & Annan (2016, APSR 110(1): 1-17)
#
# Inputs  (all read from disk; no data are typed into this script)
#   data/analysis_final.dta        authors' replication data (Harvard Dataverse, doi:10.7910/DVN/11R0LX)
#   data/LMA final.do              authors' Stata code; the covariate and outcome lists are parsed from it
#   data/published_estimates.csv   estimates printed in Tables 3 and 4 of the article, used only to check the replication
# Outputs
#   results/results.rds            every number, table and figure input used by replication.Rmd
#   results/session_info.txt       R and package versions of the run
# Usage   (from the project root)
#   Rscript code/analysis.R        10,000 randomization-inference draws, about 7 minutes
#   SIMS=1000 Rscript code/analysis.R   quick run
# All random draws follow from the single seed below, so repeated runs give identical results.
suppressMessages({library(haven); library(dplyr); library(estimatr); library(randomizr); library(ri2)})
set.seed(20261119)
SIMS <- as.integer(Sys.getenv("SIMS", "10000"))
dta <- "data/analysis_final.dta"; dofile <- "data/LMA final.do"; pubfile <- "data/published_estimates.csv"
if (!all(file.exists(dta, dofile, pubfile))) stop("Run from the project root: Rscript code/analysis.R")
md5 <- c("d72a61c3d9d9fe2dad2d585aa52c0e27", "2e5e6cbb42b7355051f86752b208b791")   # files as downloaded from Dataverse
if (!identical(unname(tools::md5sum(c(dta, dofile))), md5)) warning("Input files differ from the archived Dataverse versions")
dir.create("results", showWarnings = FALSE)

## ---------------- Data and the authors' specification ----------------
d <- read_dta(dta) %>% zap_labels() %>% zap_formats()
S <- grep("^S_", names(d), value = TRUE)
d$block <- apply(as.matrix(d[S]), 1, which.max)           # randomization blocks (68 contain men)
do <- readLines(dofile, warn = FALSE)
gl <- regmatches(do, regexec('^\\s*(gl|global)\\s+(\\w+)\\s+"([^"]*)"', do)); gl <- gl[lengths(gl) == 4]
G <- setNames(sapply(gl, `[`, 4), sapply(gl, `[`, 3))
G_dup <- unique(names(G)[duplicated(names(G))])                # globals the do-file defines more than once
ex <- function(s) { toks <- strsplit(trimws(s), "\\s+")[[1]]   # expand $globals recursively, as Stata does
  unlist(lapply(toks, function(t) { if (!startsWith(t, "$")) return(t); g <- sub("^\\$", "", t)
    if (!g %in% names(G) || g %in% G_dup) stop("Global not uniquely defined in the do-file: ", g); ex(G[[g]]) })) }
ctrl <- ex(G[["controls_main"]])
men <- d %>% filter(female == 0) %>% mutate(dead = sample == 0 & unfound_end == 0, found = sample)
m <- men %>% filter(found == 1)                              # endline sample, n = 1025
Xb <- cbind(model.matrix(~ 0 + factor(block), m), as.matrix(m[ctrl]))
q0 <- qr(Xb); ctrl <- intersect(ctrl, colnames(Xb)[q0$pivot[seq_len(q0$rank)]])   # drop collinear (as Stata does)
Xb <- cbind(model.matrix(~ 0 + factor(block), m), as.matrix(m[ctrl])); qx <- qr(Xb)
# Z: the authors' final-offer indicator (primary). ZA: the initial lottery draw, before places were re-offered (robustness).
Z <- "assigned_final"; ZA <- "assigned_initial"
# Assignment probabilities differ across blocks. Block inverse-probability weights (Gerber and Green 2012, ch. 3-4) are used
# wherever outcomes or covariates are averaged across blocks without block fixed effects.
m <- m %>% group_by(block) %>% mutate(p_blk = mean(.data[[Z]])) %>% ungroup() %>%
  mutate(w_ipw_blk = ifelse(.data[[Z]] == 1, 1 / p_blk, 1 / (1 - p_blk)),
         both_arms = p_blk > 0 & p_blk < 1)                                        # blocks with offered and non-offered men
wmn <- function(x, s) weighted.mean(x[s & m$both_arms], m$w_ipw_blk[s & m$both_arms])   # block-weighted mean over subset s

key <- c(illicit_hrs = "actillicit4whrs_v27d_end", mining_hrs = "actminingact4whrs7d_end",
         farm_hrs = "actownagricultural4whrs7d_end", agri_now = "agrengagednowdum_end",
         income_idx = "economic_index1_end", recruit_z = "mobil_ic_z_end")
labels <- c(illicit_hrs = "Illicit resource extraction (hrs/wk)", mining_hrs = "Mining (hrs/wk)",
            farm_hrs = "Farming and animal-raising (hrs/wk)", agri_now = "Engaged in agriculture now",
            income_idx = "Income index (z)", recruit_z = "Mercenary recruitment index (z)")

reg <- function(y, z, data = m, covs = ctrl, ...) {
  lm_robust(reformulate(c(z, covs), y), data = data, fixed_effects = ~ block, clusters = cluster, se_type = "stata", ...) }
ivreg <- function(y, z, dvar = "treated_1d", data = m, covs = ctrl) {
  iv_robust(as.formula(paste(y, "~", paste(c(dvar, covs), collapse = "+"), "|", paste(c(z, covs), collapse = "+"))),
            data = data, fixed_effects = ~ block, clusters = cluster, se_type = "CR0") }   # CR0 reproduces published TOT SEs
cf <- function(f, v) c(est = unname(coef(f)[v]), se = unname(f$std.error[v]), p = unname(f$p.value[v]))

## ---------------- 1. Exact replication (Tables 3 and 4) ----------------
t3 <- ex("$agriculture1 $occ_choice1 $income1"); t4 <- ex("$fightwar_ic1")
published <- read.csv(pubfile, stringsAsFactors = FALSE)   # cells as printed in the article
rep_all <- bind_rows(lapply(c(t3, t4), function(y) { a <- cf(reg(y, "assigned_final"), "assigned_final"); b <- cf(ivreg(y, "assigned_final"), "treated_1d")
  data.frame(table = ifelse(y %in% t3, "Table 3", "Table 4"), outcome = y, itt = a[1], itt_se = a[2], tot = b[1], tot_se = b[2]) }))
pub_check <- left_join(published, rep_all, by = "outcome")
max_abs_dev <- with(pub_check, max(abs(c(pub_itt - itt, pub_itt_se - itt_se, pub_tot - tot, pub_tot_se - tot_se)), na.rm = TRUE))

## ---------------- 2. Noncompliance: ITT and CACE (Gerber and Green 2012, ch. 5-6) ----------------
fs <- reg("treated_1d", Z)                                    # first stage, ITT_D
# Shares among men in the sample (descriptive): attended without an offer; offered but never attended
shares <- c(always_takers = mean(m$treated_1d[m[[Z]] == 0]), never_takers = 1 - mean(m$treated_1d[m[[Z]] == 1]))
# Never-Taker share in the population of blocks, with block weights (used in the excludability and Complier calculations)
pi_nt <- 1 - wmn(m$treated_1d, m[[Z]] == 1)
main <- bind_rows(lapply(names(key), function(k) { y <- key[[k]]
  a <- cf(reg(y, Z), Z); ca <- cf(ivreg(y, Z), "treated_1d"); b <- cf(reg(y, ZA), ZA); cb <- cf(ivreg(y, ZA), "treated_1d")
  data.frame(key = k, label = labels[[k]], cm = mean(m[[y]][m[[Z]] == 0], na.rm = TRUE),
             itt = a[1], itt_se = a[2], itt_p = a[3], cace = ca[1], cace_se = ca[2],
             itt_alt = b[1], itt_alt_se = b[2], itt_alt_p = b[3], cace_alt = cb[1], cace_alt_se = cb[2]) }))

## ---------------- 3. Randomization inference: p-values and inverted CIs (Gerber and Green 2012, ch. 3) ----------------
# Offers are re-drawn within blocks, holding the number of offers per block at its realized value.
blk_m <- tapply(m[[Z]], m$block, sum); bl <- sort(unique(m$block))
decl <- declare_ra(blocks = m$block, block_m = blk_m[as.character(bl)])
perm <- obtain_permutation_matrix(decl, maximum_permutations = SIMS)
mk_fwl <- function(y) { ok <- !is.na(m[[y]]); qq <- if (all(ok)) qx else qr(Xb[ok, , drop = FALSE]); list(ok = ok, q = qq, ry = qr.resid(qq, m[[y]][ok])) }
ri_null <- list()
ri_rows <- lapply(names(key), function(k) { y <- key[[k]]; F <- mk_fwl(y)
  stat <- function(dat) { rz <- qr.resid(F$q, dat[[Z]][F$ok]); sum(rz * F$ry) / sum(rz^2) }
  ri <- conduct_ri(test_function = stat, declaration = decl, assignment = Z, sharp_hypothesis = 0, data = m, permutation_matrix = perm)
  # CI by test inversion under constant effects: H0 Y_i(1) - Y_i(0) = tau  <=>  Y - tau*Z has no effect
  RZ <- qr.resid(F$q, perm[F$ok, ]); den <- colSums(RZ^2); rz0 <- qr.resid(F$q, m[[Z]][F$ok])
  b0 <- sum(rz0 * F$ry) / sum(rz0^2); se0 <- main$itt_se[main$key == k]
  grid <- seq(b0 - 4 * se0, b0 + 4 * se0, length.out = 161)
  pg <- sapply(grid, function(tau) { ryt <- F$ry - tau * rz0; obs <- sum(rz0 * ryt) / sum(rz0^2)
    null <- colSums(RZ * ryt) / den; mean(abs(null) >= abs(obs)) })
  acc <- grid[pg > 0.05]; ri_null[[k]] <<- colSums(RZ * F$ry) / den
  if (any(range(acc) %in% range(grid)) || any(diff(which(pg > 0.05)) != 1)) stop("RI confidence set for ", k, " is not an interval inside the grid")
  data.frame(key = k, p_cluster = main$itt_p[main$key == k], p_ri = tidy(ri)$p.value,
             ri_lo = min(acc), ri_hi = max(acc), cl_lo = b0 - qt(.975, length(unique(m$cluster)) - 1) * se0, cl_hi = b0 + qt(.975, length(unique(m$cluster)) - 1) * se0) })
ri_tab <- bind_rows(ri_rows)
# The same test and inverted CI for other outcomes, subsets of men, designs and estimators. For an estimator that is linear in the
# outcome, the re-drawn estimate under H0: tau, minus tau, equals b0 - tau * cc, where b0 is the estimate with the observed outcome
# and cc the estimate with the observed assignment as the outcome; the grid search therefore needs no further regressions.
ri_inv <- function(b, b0, cc) { grid <- b + seq(-5, 5, length.out = 401) * sd(b0)
  acc <- which(sapply(grid, function(tau) mean(abs(b0 - tau * cc) >= abs(b - tau))) > 0.05)
  if (min(acc) == 1 || max(acc) == length(grid) || any(diff(acc) != 1)) stop("RI confidence set is not an interval inside the grid")
  data.frame(est_fwl = b, p_ri = mean(abs(b0) >= abs(b)), ri_lo = grid[min(acc)], ri_hi = grid[max(acc)]) }
RZ_all <- qr.resid(qx, perm)
# Regression estimators (FWL): outcome y, subset rows, design matrix X (default: blocks and covariates), assignment z with draws P
ri_ci <- function(y, rows = rep(TRUE, nrow(m)), X = Xb, z = m[[Z]], P = perm) { ok <- rows & !is.na(y)
  full <- all(ok) && identical(X, Xb) && identical(P, perm)
  q <- if (full) qx else { Xs <- X[ok, , drop = FALSE]; qr(Xs[, colSums(abs(Xs)) > 0, drop = FALSE]) }
  RZ <- if (full) RZ_all else qr.resid(q, P[ok, , drop = FALSE]); den <- colSums(RZ^2); stopifnot(all(den > 1e-10))
  ry <- qr.resid(q, y[ok]); rz <- qr.resid(q, z[ok])
  ri_inv(sum(rz * ry) / sum(rz^2), colSums(RZ * ry) / den, colSums(RZ * rz) / den) }
# Treatment-by-moderator interaction under the null of a constant effect tau (Gerber and Green 2012, ch. 9): the statistic is the
# interaction coefficient in a regression on the offer, the interaction, the moderator and block dummies
Bm <- model.matrix(~ 0 + factor(block), m)
ri_int <- function(y, mod, tau, P = perm[, seq_len(min(SIMS, 5000))]) { qh <- qr(cbind(Bm, mod)); y0 <- y - tau * m[[Z]]
  st <- function(z, yy) { RW <- qr.resid(qh, cbind(z, z * mod)); coef(lm.fit(RW, qr.resid(qh, yy)))[2] }
  obs <- st(m[[Z]], y); null <- apply(P, 2, function(z) st(z, y0 + tau * z)); mean(abs(null) >= abs(obs)) }
same <- function(a, b) stopifnot(isTRUE(all.equal(unname(a), unname(b), tolerance = 1e-6)))   # FWL estimate equals the regression estimate

## ---------------- 3b. Randomization check (Gerber and Green 2012, ch. 4): RI F-test of assignment on baseline covariates ----------------
qb0 <- qr(model.matrix(~ 0 + factor(block), m))
balF <- function(z) { ssr0 <- sum(qr.resid(qb0, z)^2); ssr1 <- sum(qr.resid(qx, z)^2); k <- qx$rank - qb0$rank
  ((ssr0 - ssr1) / k) / (ssr1 / (nrow(m) - qx$rank)) }
bal_obs <- balF(m[[Z]]); bal_null <- apply(perm, 2, balF)
balance <- c(F = bal_obs, p_ri = mean(bal_null >= bal_obs), k = qx$rank - qb0$rank)
# The authors' joint test (their footnote 16; do-file, Appendix Table B.1): assignment regressed on all covariates among all
# randomized men, without block dummies, village-clustered Wald F. The same statistic is referred to its randomization
# distribution, re-drawing offers among all men within blocks.
blk_all <- tapply(men[[Z]], men$block, sum)
decl_men <- declare_ra(blocks = men$block, block_m = blk_all[as.character(sort(unique(men$block)))])
rng_state <- .Random.seed; set.seed(20261121)                 # separate random stream, so the draws below this step are unaffected
perm_men <- obtain_permutation_matrix(decl_men, maximum_permutations = min(SIMS, 2000))
assign(".Random.seed", rng_state, envir = globalenv())
stopifnot(!anyNA(men[ctrl]))
XA <- cbind(1, as.matrix(men[ctrl])); qa <- qr(XA); XA <- XA[, sort(qa$pivot[seq_len(qa$rank)])]
XtXi <- solve(crossprod(XA)); kA <- ncol(XA) - 1; nG <- length(unique(men$cluster))
waldF <- function(z) { b <- XtXi %*% crossprod(XA, z); e <- as.vector(z - XA %*% b); Sg <- rowsum(XA * e, men$cluster)
  V <- XtXi %*% crossprod(Sg) %*% XtXi * (nG / (nG - 1)) * ((nrow(XA) - 1) / (nrow(XA) - ncol(XA)))   # Stata's cluster-robust variance
  as.numeric(crossprod(b[-1], solve(V[-1, -1], b[-1]))) / kA }
balA_obs <- waldF(men[[Z]]); balA_null <- apply(perm_men, 2, waldF)
balance_authors <- c(F = balA_obs, p_conv = pf(balA_obs, kA, nG - 1, lower.tail = FALSE), p_ri = mean(balA_null >= balA_obs), k = kA,
                     n = nrow(XA), clusters = nG, null_reject = mean(pf(balA_null, kA, nG - 1, lower.tail = FALSE) < 0.01))

## ---------------- 3c. Excludability (Gerber and Green 2012, ch. 5): direct effect delta of the offer on Never-Takers ----------------
# ITT = ITT_D * CACE + pi_NT * delta  =>  CACE(delta) = (ITT - pi_NT * delta) / ITT_D
itt_d <- unname(coef(fs)[Z])
excl <- bind_rows(lapply(c("illicit_hrs", "mining_hrs", "recruit_z"), function(k) { itt <- main$itt[main$key == k]
  sdy <- sd(m[[key[[k]]]][m[[Z]] == 0], na.rm = TRUE)
  bind_rows(lapply(c(-0.2, -0.1, 0, 0.1, 0.2), function(dl) data.frame(key = k, delta_sd = dl, delta = dl * sdy, cace = (itt - pi_nt * dl * sdy) / itt_d))) }))

## ---------------- 4. Attrition (Gerber and Green 2012, ch. 7) ----------------
mm <- men %>% filter(!dead)
att_rates <- mm %>% group_by(arm = .data[[Z]]) %>% summarise(n = n(), missing = mean(found == 0), .groups = "drop")
att_fit <- cf(lm_robust(reformulate(Z, "found"), fixed_effects = ~ block, data = mm, clusters = cluster, se_type = "stata"), Z)
# The same difference by RI: offers re-drawn among all men within blocks, statistic computed among men alive at endline
qmm <- qr(model.matrix(~ 0 + factor(block), mm)); att_st <- function(z) { rz <- qr.resid(qmm, z); sum(rz * mm$found) / sum(rz^2) }
att_null <- apply(perm_men[!men$dead, ], 2, att_st); att_fit <- c(att_fit, p_ri = mean(abs(att_null) >= abs(att_st(mm[[Z]]))))
# MIPO|X diagnostics: do baseline covariates predict missingness, and differently by arm? (RI F-test)
acov <- c("age_bas", "combatant_bas", "hostility_bas", "illicitdum_bas", "mainmining_bas", "mainrubber_bas", "wealth_index_bas", "educ_bas", "distress_bas", "rel_excom_bas")
fstat <- function(dat) { f1 <- lm(reformulate(c(Z, acov, "factor(block)"), "found"), dat)
  f2 <- lm(reformulate(c(paste0(Z, "*", acov), "factor(block)"), "found"), dat); anova(f1, f2)$F[2] }
decl_mm <- declare_ra(blocks = mm$block, block_m = tapply(mm[[Z]], mm$block, sum)[as.character(sort(unique(mm$block)))])
ri_att <- conduct_ri(test_function = fstat, declaration = decl_mm, assignment = Z, sharp_hypothesis = 0, data = mm, sims = min(SIMS, 2000))
att_F <- c(F = fstat(mm), p_ri = tidy(ri_att)$p.value)
# IPW under MIPO|X: P(found | X) estimated separately by arm (logit), respondents weighted by 1 / p-hat
mm$p_found <- NA
for (a in 0:1) { ii <- mm[[Z]] == a
  mm$p_found[ii] <- predict(glm(reformulate(acov, "found"), family = binomial, data = mm[ii, ]), type = "response") }
m$ipw <- 1 / mm$p_found[mm$found == 1]
# Double sampling: phase-1 non-respondents were split at random; use only the phase-2 half (weight 1 / sampling fraction)
ph1u <- mm$unfound_phase1 == 1
frac <- tapply(mm$phase2[ph1u], mm[[Z]][ph1u], mean)
mm$ds_w <- ifelse(!ph1u, 1, ifelse(mm$phase2 == 1, 1 / frac[as.character(mm[[Z]])], 0))
ds <- mm %>% filter(ds_w > 0)
fillfit <- function(y, data, lo_t, hi_c, w = NULL) { dd <- data; mi <- dd$found == 0
  dd[[y]][mi & dd[[Z]] == 1] <- lo_t; dd[[y]][mi & dd[[Z]] == 0] <- hi_c
  if (!is.null(w)) dd$w__ <- w
  f <- if (is.null(w)) reg(y, Z, data = dd) else reg(y, Z, data = dd, weights = w__); unname(coef(f)[Z]) }
r_arm <- tapply(mm$found, mm[[Z]], mean); hiarm <- as.numeric(names(which.max(r_arm))); qtrim <- (max(r_arm) - min(r_arm)) / max(r_arm)
att_tab <- bind_rows(lapply(names(key), function(k) { y <- key[[k]]; lo <- min(m[[y]], na.rm = TRUE); hi <- max(m[[y]], na.rm = TRUE)
  v <- m[[y]]; arm <- m[[Z]] == hiarm
  # Lee trimming: drop the top / bottom qtrim share of the higher-response arm (ties broken at random, e.g. many zeros)
  idx <- which(arm & !is.na(v)); k_trim <- round(qtrim * length(idx)); rk <- idx[order(v[idx], runif(length(idx)))]
  lee <- sapply(list(tail(rk, k_trim), head(rk, k_trim)), function(dr) { keep <- rep(TRUE, nrow(m)); keep[dr] <- FALSE
    unname(coef(reg(y, Z, data = m[keep, ]))[Z]) })
  data.frame(key = k, itt = main$itt[main$key == k],
             ipw = unname(coef(reg(y, Z, weights = ipw))[Z]),
             ds_point = unname(coef(reg(y, Z, data = ds %>% filter(found == 1), weights = ds_w))[Z]),
             lee_lo = min(lee), lee_hi = max(lee),
             ds_ev_lo = fillfit(y, ds, lo, hi, ds$ds_w), ds_ev_hi = fillfit(y, ds, hi, lo, ds$ds_w),
             ev_lo = fillfit(y, mm, lo, hi), ev_hi = fillfit(y, mm, hi, lo)) }))
miss_full <- mean(mm$found == 0); miss_ds <- weighted.mean(ds$found == 0, ds$ds_w)

## ---------------- 5. Multiple comparisons (Gerber and Green 2012, ch. 9): Bonferroni and simulation-based (Westfall-Young max-T) ----------------
fam <- list(`Table 4 recruitment proxies (16)` = ex("$fight_ic_mod $fight_ic_mild"), `Table 3 economic outcomes` = t3)
mc <- bind_rows(lapply(names(fam), function(nm) { ys <- fam[[nm]]; ys <- ys[sapply(ys, function(y) !anyNA(m[[y]]))]
  RY <- sapply(ys, function(y) qr.resid(qx, m[[y]]))
  tst <- function(z) { rz <- qr.resid(qx, z); b <- colSums(rz * RY) / sum(rz^2); res <- RY - outer(rz, b)
    b / sqrt(colSums(res^2) / (nrow(RY) - qx$rank - 1) / sum(rz^2)) }
  tob <- tst(m[[Z]]); Tall <- abs(apply(perm, 2, tst)); Tmax <- apply(Tall, 2, max)
  data.frame(family = nm, outcome = ys, t = tob, p_ri = rowMeans(Tall >= abs(tob)), p_wy = sapply(abs(tob), function(t) mean(Tmax >= t)),
             p_bonf = pmin(1, length(ys) * rowMeans(Tall >= abs(tob)))) }))

## ---------------- 6. Heterogeneity (Gerber and Green 2012, ch. 9) ----------------
# (a) RI variance-ratio test of constant effects: impute Y(0) = Y - tau_hat Z, re-randomize, compare residual variances
hv_y <- key[c("mining_hrs", "illicit_hrs", "recruit_z")]
qb <- qr(model.matrix(~ 0 + factor(block), m))
var_test <- bind_rows(lapply(names(hv_y), function(k) { y <- hv_y[[k]]; tau <- main$itt[main$key == k]; y0 <- m[[y]] - tau * m[[Z]]
  st <- function(z) { r <- qr.resid(qb, y0 + tau * z); var(r[z == 1]) - var(r[z == 0]) }
  obs <- st(m[[Z]]); null <- apply(perm, 2, st)
  data.frame(key = k, sd_treat = sd(qr.resid(qb, m[[y]])[m[[Z]] == 1]), sd_ctrl = sd(qr.resid(qb, m[[y]])[m[[Z]] == 0]), p_ri = mean(abs(null) >= abs(obs))) }))
# (b) Treatment x baseline occupation (pre-treatment moderators): regression on the offer, the moderator, their interaction and block
#     indicators; RI of the reported interaction coefficient under constant effects
hte_mods <- c(mainmining_bas = "Mining was main income at baseline", illicitdum_bas = "Any illicit work at baseline")
hte <- bind_rows(lapply(names(hte_mods), function(md) bind_rows(lapply(names(hv_y), function(k) { y <- hv_y[[k]]
  dd <- m; dd$X <- dd[[md]]; dd$ZX <- dd[[Z]] * dd$X
  f <- lm_robust(reformulate(c(Z, "ZX", "X"), y), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
  tau <- main$itt[main$key == k]; y0 <- dd[[y]] - tau * dd[[Z]]
  Xh <- cbind(model.matrix(~ 0 + factor(block), dd), X = dd$X); qh <- qr(Xh)
  st <- function(z, yy) { W <- cbind(z, z * dd$X); RW <- qr.resid(qh, W); coef(lm.fit(RW, qr.resid(qh, yy)))[2] }
  obs <- st(dd[[Z]], dd[[y]]); same(obs, coef(f)["ZX"]); null <- apply(perm[, seq_len(min(SIMS, 5000))], 2, function(z) st(z, y0 + tau * z))
  data.frame(moderator = hte_mods[[md]], key = k, n_mod = sum(dd$X), eff_if_0 = coef(f)[Z], eff_if_1 = coef(f)[Z] + coef(f)["ZX"],
             interaction = coef(f)["ZX"], se_int = f$std.error["ZX"], p_cluster = f$p.value["ZX"], p_ri = mean(abs(null) >= abs(obs))) }))))
# Mining-hours effect by baseline occupation (subgroup ITTs, for the figure)
sub <- bind_rows(lapply(0:1, function(g) { dd <- m[m$mainmining_bas == g, ]
  f <- lm_robust(reformulate(Z, key[["mining_hrs"]]), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
  data.frame(group = ifelse(g == 1, "Miners at baseline", "Others"), n = nrow(dd), est = coef(f)[Z], se = f$std.error[Z],
             cm = mean(dd[[key[["mining_hrs"]]]][dd[[Z]] == 0])) }))

## ---------------- 7. Specifications, interference, tracking ----------------
# 7a. Specification curve for the key outcomes
small <- c("age_bas", "illicitdum_bas", "mainmining_bas", "combatant_bas", "wealth_index_bas", "educ_bas", "farmint_very_bas", "rel_excom_bas")
lin_est <- function(y) { dd <- m[complete.cases(m[c(y, small)]), ]; ints <- c()
  for (v in small) { nm <- paste0("Zc_", v); dd[[nm]] <- dd[[Z]] * (dd[[v]] - mean(dd[[v]])); ints <- c(ints, nm) }
  cf(lm_robust(reformulate(c(Z, small, ints), y), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "stata"), Z) }
spec_keys <- c("illicit_hrs", "mining_hrs", "farm_hrs", "recruit_z")
stopifnot(!anyNA(m[c(unname(key[spec_keys]), small)]))
# Re-draws of the initial lottery, holding the number of initial winners per block fixed (separate random stream)
rng_state <- .Random.seed; set.seed(20261122)
perm_A <- obtain_permutation_matrix(declare_ra(blocks = m$block, block_m = tapply(m[[ZA]], m$block, sum)[as.character(bl)]), maximum_permutations = SIMS)
assign(".Random.seed", rng_state, envir = globalenv())
# RI for the Lin estimator: the design matrix depends on the re-drawn offers, so the regression is refitted for every draw
Cs <- scale(as.matrix(m[small]), scale = FALSE); Ysp <- cbind(as.matrix(m[unname(key[spec_keys])]), m[[Z]])
lin_fit <- function(z) coef(lm.fit(cbind(z, z * Cs, Bm, Cs), Ysp))[1, ]
lin_obs <- lin_fit(m[[Z]]); lin_null <- t(apply(perm, 2, lin_fit))
# RI for the block-IPW estimator (difference in weighted means among blocks with both arms); the weights follow the re-drawn offers
nd <- m$both_arms; pb <- m$p_blk[nd]
hajek <- function(Zm, y) colSums(Zm * (y / pb)) / colSums(Zm / pb) - colSums((1 - Zm) * (y / (1 - pb))) / colSums((1 - Zm) / (1 - pb))
spec <- bind_rows(lapply(spec_keys, function(k) { y <- key[[k]]; yy <- m[[y]]; ki <- match(k, spec_keys)
  rows <- list(
    "Final offer, all covariates (paper)" = cf(reg(y, Z), Z),
    "Final offer, blocks only" = cf(reg(y, Z, covs = character(0)), Z),
    "Final offer, 8 prognostic covariates" = cf(reg(y, Z, covs = small), Z),
    "Final offer, Lin (8 covariates)" = lin_est(y),
    "Final offer, block IPW, no covariates" = cf(lm_robust(reformulate(Z, y), data = m %>% filter(both_arms), weights = w_ipw_blk, clusters = cluster, se_type = "stata"), Z),
    "Initial lottery, all covariates" = cf(reg(y, ZA), ZA),
    "Initial lottery, blocks only" = cf(reg(y, ZA, covs = character(0)), ZA))
  ri <- list(ri_ci(yy), ri_ci(yy, X = Bm), ri_ci(yy, X = cbind(Bm, as.matrix(m[small]))),
             ri_inv(lin_obs[ki], lin_null[, ki], lin_null[, ncol(Ysp)]),
             ri_inv(hajek(matrix(m[[Z]][nd]), yy[nd]), hajek(perm[nd, ], yy[nd]), hajek(perm[nd, ], m[[Z]][nd])),
             ri_ci(yy, z = m[[ZA]], P = perm_A), ri_ci(yy, X = Bm, z = m[[ZA]], P = perm_A))
  bind_rows(lapply(seq_along(rows), function(i) { same(ri[[i]]$est_fwl, rows[[i]][1])
    data.frame(key = k, spec = names(rows)[i], est = rows[[i]][1], se = rows[[i]][2], p = rows[[i]][3], ri[[i]][-1]) })) }))

# 7b. Interference (Gerber and Green 2012, ch. 8): among men without offers, does the share of other men in the village offered
#     places predict outcomes? Exposure is computed from the assignment of all men in the village, which is known for everyone,
#     including men not found at endline; outcomes are those of men found at endline. RI re-draws offers among all men within blocks.
sat_of <- function(z) { s1 <- ave(z, men$cluster, FUN = sum); n1 <- ave(z, men$cluster, FUN = length); ifelse(n1 > 1, (s1 - z) / (n1 - 1), NA) }
Bmen <- model.matrix(~ 0 + factor(block), men)
spill_stat <- function(z, y) { sat <- sat_of(z); ok <- z == 0 & !is.na(sat) & !is.na(y)
  X <- cbind(sat = sat[ok], Bmen[ok, colSums(Bmen[ok, , drop = FALSE]) > 0, drop = FALSE]); coef(lm.fit(X, y[ok]))[1] }
spill <- bind_rows(lapply(c("recruit_z", "illicit_hrs", "mining_hrs"), function(k) { y <- ifelse(men$found == 1, men[[key[[k]]]], NA)
  obs <- spill_stat(men[[Z]], y); null <- apply(perm_men, 2, spill_stat, y = y)
  data.frame(key = k, coef = unname(obs), p_ri = mean(abs(null - mean(null)) >= abs(obs - mean(null))),
             sd_sat = sd(sat_of(men[[Z]])[men[[Z]] == 0 & men$found == 1], na.rm = TRUE)) }))
# Block quotas are fixed and most blocks contain one village, so village exposure varies within blocks for few men
sat0 <- sat_of(men[[Z]]); okc <- men[[Z]] == 0 & men$found == 1 & !is.na(sat0)
rs <- qr.resid(qr(Bmen[okc, colSums(Bmen[okc, , drop = FALSE]) > 0, drop = FALSE]), sat0[okc])
spill_n <- c(n = sum(okc), n_var = sum(abs(rs) > 1e-8), sd_within = sd(rs))

# 7c. Tracking phases: the random split of hard-to-find men (double sampling) and whether late respondents respond differently
trk <- mm %>% filter(unfound_phase1 == 1) %>% group_by(Phase = ifelse(phase2 == 1, "Tracked first (phase 2)", "Tracked later (phase 3)")) %>%
  summarise(Men = n(), Found = mean(found), .groups = "drop")
trk_test <- cf(lm_robust(found ~ phase2, data = mm %>% filter(unfound_phase1 == 1), clusters = cluster, se_type = "stata"), "phase2")
# Permutation test of the same difference: the tracking order was random, so the labels are re-drawn (separate random stream)
t1 <- mm %>% filter(unfound_phase1 == 1); trk_st <- function(g) mean(t1$found[g == 1]) - mean(t1$found[g == 0])
rng_state <- .Random.seed; set.seed(20261123)
trk_null <- replicate(min(SIMS, 5000), trk_st(sample(t1$phase2)))
assign(".Random.seed", rng_state, envir = globalenv())
trk_test <- c(trk_test, p_perm = mean(abs(trk_null) >= abs(trk_st(t1$phase2))))
m$late <- as.numeric(m$unfound_phase1 == 1)
late_int <- bind_rows(lapply(c("illicit_hrs", "mining_hrs", "recruit_z"), function(k) { dd <- m; dd$ZL <- dd[[Z]] * dd$late
  f <- lm_robust(reformulate(c(Z, "ZL", "late", ctrl), key[[k]]), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
  data.frame(key = k, itt_early = coef(f)[Z], itt_late = coef(f)[Z] + coef(f)["ZL"], diff = coef(f)["ZL"], p = f$p.value["ZL"],
             p_ri = ri_int(m[[key[[k]]]], m$late, main$itt[main$key == k]), share_late = mean(dd$late)) }))

# 7d. Flow of subjects for the figure: attended / did not attend among those found, and not found or died
flow_detail <- men %>% mutate(Arm = ifelse(.data[[Z]] == 1, "Offered", "Not offered"),
  status = case_when(found == 0 ~ "Not found or died", treated_1d == 1 ~ "Attended", TRUE ~ "Did not attend")) %>% count(Arm, status)

# 7e. Subgroup ITTs by baseline occupation (figure)
sub3 <- bind_rows(lapply(c("mining_hrs", "illicit_hrs", "farm_hrs", "recruit_z"), function(k) bind_rows(lapply(0:1, function(g) { dd <- m[m$mainmining_bas == g, ]
  f <- lm_robust(reformulate(Z, key[[k]]), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
  ri <- ri_ci(m[[key[[k]]]], rows = m$mainmining_bas == g, X = Bm); same(ri$est_fwl, coef(f)[Z])
  data.frame(key = k, group = ifelse(g == 1, "Miners at baseline", "Others"), n = nrow(dd), est = coef(f)[Z], se = f$std.error[Z], ri[-1]) }))))

## ---------------- 8. Design summary, weighted balance, unclustered SEs, outcome distributions ----------------
# Design summary: block size and share assigned to treatment (one point per block)
block_tab <- m %>% group_by(block) %>% summarise(n = n(), share = mean(.data[[Z]]), .groups = "drop")
# Balance under unequal assignment probabilities: IPW-weighted regression of assignment on covariates, RI on the F-statistic
nd <- m$both_arms; pb <- m$p_blk[nd]; Xc <- cbind(1, as.matrix(m[nd, ctrl])); kb <- qr(Xc)$rank - 1   # blocks with both arms
wF <- function(z) { w <- ifelse(z == 1, 1 / pb, 1 / (1 - pb)); sw <- sqrt(w)
  ssr1 <- sum(qr.resid(qr(Xc * sw), z * sw)^2); ssr0 <- sum((sw * (z - weighted.mean(z, w)))^2)
  ((ssr0 - ssr1) / kb) / (ssr1 / (length(z) - kb - 1)) }
balw_obs <- wF(m[[Z]][nd]); balw_null <- apply(perm[nd, ], 2, wF)
balance_ipw <- c(F = balw_obs, p_ri = mean(balw_null >= balw_obs), k = kb)
# IPW-weighted standardized differences for prognostic covariates
bvars <- c(age_bas = "Age", illicitdum_bas = "Any illicit work", mainmining_bas = "Mining main income", combatant_bas = "Ex-combatant",
           wealth_index_bas = "Wealth index", educ_bas = "Years of schooling", farmint_very_bas = "Very interested in farming",
           rel_excom_bas = "Ties to ex-commander", hostility_bas = "Hostility index")
std_diff <- bind_rows(lapply(names(bvars), function(v) { x <- m[[v]][nd]; z <- m[[Z]][nd]; w <- m$w_ipw_blk[nd]
  mt <- weighted.mean(x[z == 1], w[z == 1]); mc <- weighted.mean(x[z == 0], w[z == 0])
  data.frame(var = bvars[[v]], mean_t = mt, mean_c = mc, d = (mt - mc) / sqrt((var(x[z == 1]) + var(x[z == 0])) / 2)) }))
# Clustering: individual assignment, so compare village-clustered SEs with unclustered HC2 SEs
se_cmp <- bind_rows(lapply(names(key), function(k) { y <- key[[k]]
  a <- cf(lm_robust(reformulate(c(Z, ctrl), y), data = m, fixed_effects = ~ block, se_type = "HC2"), Z)
  data.frame(key = k, se_hc2 = a[2], p_hc2 = a[3], se_cl = main$itt_se[main$key == k]) }))
# Outcome distributions by arm (for figures), with block IPW weights
dist_dat <- m %>% filter(both_arms) %>% transmute(z = .data[[Z]], w = w_ipw_blk, illicit_hrs = actillicit4whrs_v27d_end,
                            mining_hrs = actminingact4whrs7d_end, farm_hrs = actownagricultural4whrs7d_end, recruit_z = mobil_ic_z_end)

## ---------------- 9. The replacement step as a randomization check ----------------
# Among men not drawn in the initial lottery (all 1,123 men), were those later offered places a random subset within blocks?
# Permutation F-test of replacement status on eight prognostic covariates, and covariate-by-covariate differences.
C0 <- men %>% filter(assigned_initial == 0) %>% mutate(repl = assigned_final)
Bc <- model.matrix(~ 0 + factor(block), C0); qc0 <- qr(Bc); qc1 <- qr(cbind(Bc, as.matrix(C0[small]))); kc <- qc1$rank - qc0$rank
Fc <- function(z) { s0 <- sum(qr.resid(qc0, z)^2); s1 <- sum(qr.resid(qc1, z)^2); ((s0 - s1) / kc) / (s1 / (nrow(C0) - qc1$rank)) }
shuffle <- function(v) v[sample.int(length(v))]                # permute within a group (safe for groups of size one)
Pc <- replicate(min(SIMS, 5000), ave(C0$repl, C0$block, FUN = shuffle))
repl_F <- c(F = Fc(C0$repl), p = mean(apply(Pc, 2, Fc) >= Fc(C0$repl)), n = nrow(C0), n_repl = sum(C0$repl), n_not_contacted = sum(C0$repl == 1 & C0$offered == 0))
repl_bal <- bind_rows(lapply(small, function(v) { ry <- qr.resid(qc0, C0[[v]]); st <- function(z) { rz <- qr.resid(qc0, z); sum(rz * ry) / sum(rz^2) }
  o <- st(C0$repl); nl <- apply(Pc, 2, st)
  data.frame(var = bvars[[v]], mean_never = mean(C0[[v]][C0$repl == 0]), diff = o, p = mean(abs(nl) >= abs(o) - 1e-12)) }))

## ---------------- 10. Reallocation of work, noncompliance in detail, candidate channels, power, sites ----------------
# 10a. Time budget: ITT on weekly hours by activity (authors' specification)
act <- c(hrsworked4w7d_end = "All work", actillicit4whrs_v27d_end = "Illicit extraction", actminingact4whrs7d_end = "Mining",
         actlogging4whrs7d_end = "Logging", actrubbertap4whrs7d_end = "Rubber tapping", actlegal4whrs_v27d_end = "Legal work",
         actownagricultural4whrs7d_end = "Farming and animal-raising", nonfarm7d_end = "Non-farm labor and business")
tbud <- bind_rows(lapply(names(act), function(y) { a <- cf(reg(y, Z), Z); ri <- ri_ci(m[[y]]); same(ri$est_fwl, a[1])
  data.frame(var = y, label = act[[y]], cm = mean(m[[y]][m[[Z]] == 0]), est = a[1], se = a[2], p = a[3], ri[-1]) }))
# 10b. Where in the distribution: ITT on the share working more than t hours a week
thr <- bind_rows(lapply(c("illicit_hrs", "farm_hrs"), function(k) bind_rows(lapply(c(0, 10, 20, 30, 40, 50), function(t) {
  dd <- m; dd$above <- as.numeric(dd[[key[[k]]]] > t); a <- cf(reg("above", Z, data = dd), Z); ri <- ri_ci(dd$above); same(ri$est_fwl, a[1])
  data.frame(key = k, t = t, cm = mean(dd$above[dd[[Z]] == 0]), est = a[1], se = a[2], p = a[3], ri[-1]) }))))
# 10c. Untreated outcome means by compliance type (one-sided noncompliance; block weights, blocks with both arms):
#      E[Y(0) | Complier] = (E[Y | z = 0] - pi_NT E[Y | z = 1, d = 0]) / (1 - pi_NT)
comp_y0 <- bind_rows(lapply(c(key, all_hrs = "hrsworked4w7d_end"), function(y) {
  y0 <- wmn(m[[y]], m[[Z]] == 0); nt <- wmn(m[[y]], m[[Z]] == 1 & m$treated_1d == 0)
  data.frame(var = y, all = y0, never_takers = nt, compliers = (y0 - pi_nt * nt) / (1 - pi_nt), cace = unname(coef(ivreg(y, Z))["treated_1d"])) }), .id = "key")
takeup_miner <- with(m[m[[Z]] == 1, ], tapply(treated_1d, mainmining_bas, mean))
# 10d. Noncompliance in detail (Gerber and Green 2012, ch. 5): first stage, partial treatment, and who attends when offered
fs_g <- reg("treated_graduate", Z)
first_stage <- data.frame(d = c("Attended at least one day", "Graduated"), itt_d = c(coef(fs)[[Z]], coef(fs_g)[[Z]]), se = c(fs$std.error[[Z]], fs_g$std.error[[Z]]),
                          F = c((coef(fs)[[Z]] / fs$std.error[[Z]])^2, (coef(fs_g)[[Z]] / fs_g$std.error[[Z]])^2))
n_partial <- sum(m$treated_1d == 1 & m$treated_graduate == 0)
# Partial treatment: CACE when partial attenders count as treated (any day) or as untreated (graduates only)
cace_alt <- bind_rows(lapply(names(key), function(k) { a <- cf(ivreg(key[[k]], Z, dvar = "treated_1d"), "treated_1d"); b <- cf(ivreg(key[[k]], Z, dvar = "treated_graduate"), "treated_graduate")
  data.frame(key = k, cace_any = a[1], se_any = a[2], cace_grad = b[1], se_grad = b[2]) }))
# Among offered men: does baseline information predict attendance? (within blocks, village-clustered)
off <- m[m[[Z]] == 1, ]
tk <- lm_robust(reformulate(small, "treated_1d"), data = off, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
takeup <- data.frame(var = small, coef = coef(tk)[small], se = tk$std.error[small], p = tk$p.value[small])
takeup_fit <- c(F = unname(tk$proj_fstatistic["value"]), p = unname(pf(tk$proj_fstatistic["value"], tk$proj_fstatistic["numdf"], tk$proj_fstatistic["dendf"], lower.tail = FALSE)),
                r2 = tk$proj_r.squared, n = nrow(off))
# Complier and Never-Taker baseline means for the same covariates, with block weights:
# E[X | Complier] = (E[XD | z = 1] - E[XD | z = 0]) / (E[D | z = 1] - E[D | z = 0]);  E[X | Never-Taker] = E[X | z = 1, d = 0]
prof8 <- bind_rows(lapply(small, function(v) { x <- m[[v]]; z <- m[[Z]] == 1; dd <- m$treated_1d
  data.frame(v = v, var = bvars[[v]], all = mean(x), compliers = (wmn(x * dd, z) - wmn(x * dd, !z)) / (wmn(dd, z) - wmn(dd, !z)),
             never_takers = wmn(x, z & dd == 0), coef = takeup$coef[takeup$var == v], se = takeup$se[takeup$var == v], p = takeup$p[takeup$var == v]) }))
n_at <- sum(m$treated_1d[m[[Z]] == 0]); n_offered <- sum(m[[Z]]); n_nt <- sum(m[[Z]] == 1 & m$treated_1d == 0)

# 10e. Candidate channels for the recruitment effect: ITT on the authors' summary indices, in control-group SDs, with RI p-values and CIs
chn <- list(Economic = c(economic_index1_end = "Income index", wealth_index_end = "Wealth index", farminterest_z_end = "Interest in farming"),
            `Armed networks` = c(rel_commanders_end = "Ties to commanders", rel_excoms_end = "Ties to ex-combatants"),
            `Peers and community` = c(peergroupindexstd_end = "Peer group quality", participatestd_end = "Community participation",
                                      socialsupport_indexstd_end = "Social support", famrelationship_indexstd_end = "Family relations"),
            `Behavior and attitudes` = c(hostilitystd_end = "Aggressive behavior", violsolutionstd_end = "Approval of violence", stealsintensitystd_end = "Theft"))
chan <- bind_rows(lapply(names(chn), function(g) bind_rows(lapply(names(chn[[g]]), function(y) { f <- reg(y, Z); s <- sd(m[[y]][m[[Z]] == 0], na.rm = TRUE)
  ri <- ri_ci(m[[y]]); same(ri$est_fwl, coef(f)[[Z]])
  data.frame(group = g, var = y, label = chn[[g]][[y]], est = coef(f)[[Z]] / s, lo = ri$ri_lo / s, hi = ri$ri_hi / s, p = ri$p_ri, p_cluster = f$p.value[[Z]]) }))))
chan$p_bonf <- pmin(1, nrow(chan) * chan$p)                 # Bonferroni across the indices (RI p-values)
# 10f. Minimum detectable effect at 80% power, two-sided 5% test: (z_.975 + z_.80) x SE, where SE is the standard deviation of
#      the estimate across re-drawn offers (its randomization distribution under the sharp null)
sd_c <- sapply(key, function(y) sd(m[[y]][m[[Z]] == 0], na.rm = TRUE))
se_ri <- sapply(ri_null[main$key], sd)
mde <- data.frame(key = main$key, cm = main$cm, sd_ctrl = sd_c[main$key], se = se_ri, mde = (qnorm(.975) + qnorm(.80)) * se_ri)
mde$mde_sd <- mde$mde / mde$sd_ctrl
# 10g. The two program sites as separate experiments (blocks and villages are nested in sites): RI within each site, and RI test of equal effects
site_tab <- bind_rows(lapply(names(key), function(k) { y <- key[[k]]; a <- cf(reg(y, Z, data = m[m$satp == 0, ]), Z); b <- cf(reg(y, Z, data = m[m$satp == 1, ]), Z)
  ra <- ri_ci(m[[y]], rows = m$satp == 0); rb <- ri_ci(m[[y]], rows = m$satp == 1); same(ra$est_fwl, a[1]); same(rb$est_fwl, b[1])
  data.frame(key = k, bong = a[1], bong_lo = ra$ri_lo, bong_hi = ra$ri_hi, sinoe = b[1], sinoe_lo = rb$ri_lo, sinoe_hi = rb$ri_hi,
             p_diff = ri_int(m[[y]], m$satp, main$itt[main$key == k])) }))
site_n <- c(bong = sum(m$satp == 0), sinoe = sum(m$satp == 1))

saveRDS(list(SIMS = SIMS, n = nrow(m), n_men = nrow(men), n_blocks = length(bl), n_clusters = length(unique(m$cluster)), n_ctrl = length(ctrl),
             pub_check = pub_check, max_abs_dev = max_abs_dev, main = main, flow_detail = flow_detail, block_tab = block_tab,
             shares = shares, pi_nt = pi_nt, first_stage = first_stage, n_partial = n_partial, cace_alt = cace_alt, comp_y0 = comp_y0,
             takeup = takeup, takeup_fit = takeup_fit, takeup_miner = takeup_miner, prof8 = prof8, n_at = n_at, n_offered = n_offered, n_nt = n_nt, excl = excl,
             ri_tab = ri_tab, ri_null = ri_null, balance = balance, balance_authors = balance_authors, balance_ipw = balance_ipw, std_diff = std_diff, se_cmp = se_cmp,
             att_rates = att_rates, att_fit = att_fit, att_F = att_F, att_tab = att_tab, miss_full = miss_full, miss_ds = miss_ds, trk = trk, trk_test = trk_test, late_int = late_int,
             mc = mc, var_test = var_test, hte = hte, sub = sub, sub3 = sub3, spec = spec, spill = spill, spill_n = spill_n,
             repl_F = repl_F, repl_bal = repl_bal, n_repl_all = sum(men$assigned_initial == 0 & men$assigned_final == 1),
             tbud = tbud, thr = thr, chan = chan, mde = mde, site_tab = site_tab, site_n = site_n, dist_dat = dist_dat),
        "results/results.rds")
writeLines(c(paste("Run finished:", format(Sys.time(), "%Y-%m-%d %H:%M %Z")), paste("SIMS =", SIMS), capture.output(sessionInfo())), "results/session_info.txt")
cat("saved results/results.rds\n")
