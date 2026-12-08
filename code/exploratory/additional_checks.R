# Exploratory analysis, not used in the essay.
# Partial treatment, variance bounds, site-by-site estimates, Bayesian updating, power, and alternative RI test statistics.
# Run from the project root: Rscript code/exploratory/additional_checks.R
suppressMessages({library(haven); library(dplyr); library(estimatr)})
set.seed(20261207)
d <- read_dta("data/analysis_final.dta") %>% zap_labels() %>% zap_formats()
S <- grep("^S_", names(d), value = TRUE); d$block <- apply(as.matrix(d[S]), 1, which.max)
do <- readLines("data/LMA final.do", warn = FALSE)
gl <- regmatches(do, regexec('^\\s*(gl|global)\\s+(\\w+)\\s+"([^"]*)"', do)); gl <- gl[lengths(gl) == 4]
G <- setNames(sapply(gl, `[`, 4), sapply(gl, `[`, 3)); G_dup <- unique(names(G)[duplicated(names(G))])
ex <- function(s) { toks <- strsplit(trimws(s), "\\s+")[[1]]
  unlist(lapply(toks, function(t) { if (!startsWith(t, "$")) return(t); g <- sub("^\\$", "", t)
    if (!g %in% names(G) || g %in% G_dup) stop("Global not uniquely defined in the do-file: ", g); ex(G[[g]]) })) }
ctrl <- ex(G[["controls_main"]])
m <- d %>% filter(female == 0, sample == 1)
Xb <- cbind(model.matrix(~ 0 + factor(block), m), as.matrix(m[ctrl])); q0 <- qr(Xb)
ctrl <- intersect(ctrl, colnames(Xb)[q0$pivot[seq_len(q0$rank)]])
Z <- "assigned_final"
reg <- function(y, z = Z, data = m, covs = ctrl) lm_robust(reformulate(c(z, covs), y), data = data, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
iv <- function(y, dvar, data = m, covs = ctrl) iv_robust(as.formula(paste(y, "~", paste(c(dvar, covs), collapse = "+"), "|", paste(c(Z, covs), collapse = "+"))),
  data = data, fixed_effects = ~ block, clusters = cluster, se_type = "CR0")
cf <- function(f, v) round(c(est = unname(coef(f)[v]), se = unname(f$std.error[v]), p = unname(f$p.value[v])), 3)
key <- c(illicit = "actillicit4whrs_v27d_end", mining = "actminingact4whrs7d_end", farm = "actownagricultural4whrs7d_end",
         agri_now = "agrengagednowdum_end", income = "economic_index1_end", recruit = "mobil_ic_z_end")

cat("\n== A. Partial treatment: CACE under alternative definitions of 'treated' ==\n")
m$days100 <- m$treated_totdays / 100
cat("attended >=1 day:", sum(m$treated_1d), " graduated:", sum(m$treated_graduate), " partial:", sum(m$treated_1d == 1 & m$treated_graduate == 0), "\n")
print(t(sapply(key, function(y) c(any_day = cf(iv(y, "treated_1d"), "treated_1d")[1:2], graduated = cf(iv(y, "treated_graduate"), "treated_graduate")[1:2],
                                  per100days = cf(iv(y, "days100"), "days100")[1:2]))))

cat("\n== B. Untreated mean among Compliers (one-sided noncompliance) ==\n")
p <- ave(m[[Z]], m$block); ok <- p > 0 & p < 1; w <- ifelse(m[[Z]] == 1, 1 / p, 1 / (1 - p))
wm <- function(x, s) weighted.mean(x[s & ok], w[s & ok], na.rm = TRUE)
piC <- wm(m$treated_1d, m[[Z]] == 1) - wm(m$treated_1d, m[[Z]] == 0)
print(t(sapply(key, function(y) { yy <- m[[y]]; y0 <- wm(yy, m[[Z]] == 0); nt <- wm(yy, m[[Z]] == 1 & m$treated_1d == 0)
  c0 <- (y0 - (1 - piC) * nt) / piC; ca <- unname(coef(iv(y, "treated_1d"))["treated_1d"])
  round(c(control_mean = y0, never_taker_mean = nt, complier_Y0 = c0, CACE = ca, pct_of_complier_Y0 = 100 * ca / c0), 2) })))

cat("\n== C. Time budget and downstream ratio ==\n")
tb <- c(total = "hrsworked4w7d_end", illicit = "actillicit4whrs_v27d_end", legal = "actlegal4whrs_v27d_end", farm = "actownagricultural4whrs7d_end",
        nonfarm = "nonfarm7d_end", casual = "actcasual4whrs7d_end")
tb <- tb[tb %in% names(m)]
print(t(sapply(tb, function(y) c(cf(reg(y), Z), ctrl_mean = round(mean(m[[y]][m[[Z]] == 0], na.rm = TRUE), 2)))))
cat("Downstream IV, illicit hours per farm hour (offer as instrument):\n"); print(cf(iv(key[["illicit"]], key[["farm"]]), key[["farm"]]))
cat("Downstream IV, recruitment index per farm hour:\n"); print(cf(iv(key[["recruit"]], key[["farm"]]), key[["farm"]]))
cat("Downstream IV, recruitment index on engaged in agriculture:\n"); print(cf(iv(key[["recruit"]], key[["agri_now"]]), key[["agri_now"]]))

cat("\n== D. ITT on candidate mediators (ruling channels in or out) ==\n")
med <- c("economic_index1_end", "wealth_index_end", "profit2sum4w_end_p99", "farminterest_z_end", "rel_commanders_end", "rel_excoms_end", "peergroupindexstd_end",
         "hostilitystd_end", "antisocial_index_end", "social_index_end", "participatestd_end", "socialsupport_indexstd_end", "migrate_end", "illicit_dummy_v2_end")
med <- med[med %in% names(m)]
print(t(sapply(med, function(y) { f <- reg(y); c(cf(f, Z), sd_ctrl = round(sd(m[[y]][m[[Z]] == 0], na.rm = TRUE), 2),
  ci_lo = round(f$conf.low[Z], 3), ci_hi = round(f$conf.high[Z], 3)) })))

cat("\n== E. Bounds on Var(tau) by sorting (IPW-weighted quantiles) ==\n")
wq <- function(x, w, u) { o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w); x[pmin(findInterval(u, cw) + 1, length(x))] }
u <- (1:999) / 1000
print(t(sapply(key[c("illicit", "mining", "farm", "recruit", "income")], function(y) { s <- ok & !is.na(m[[y]]); t1 <- s & m[[Z]] == 1; t0 <- s & m[[Z]] == 0
  q1 <- wq(m[[y]][t1], w[t1], u); q0 <- wq(m[[y]][t0], w[t0], u)
  round(c(ate = mean(q1) - mean(q0), sd_tau_min = sd(q1 - q0), sd_tau_max = sd(q1 - rev(q0)), sd_Y0 = sd(q0), sd_Y1 = sd(q1)), 2) })))

cat("\n== F. Two sites as two experiments: Bong (satp=0) and Sinoe (satp=1) ==\n")
site <- t(sapply(key, function(y) { a <- cf(reg(y, data = m[m$satp == 0, ]), Z); b <- cf(reg(y, data = m[m$satp == 1, ]), Z)
  wA <- 1 / a[2]^2; wB <- 1 / b[2]^2; pooled <- (wA * a[1] + wB * b[1]) / (wA + wB); se <- sqrt(1 / (wA + wB)); Q <- (a[1] - b[1])^2 / (a[2]^2 + b[2]^2)
  round(c(bong = a[1], bong_se = a[2], sinoe = b[1], sinoe_se = b[2], pooled = pooled, pooled_se = se, p_diff = pchisq(Q, 1, lower.tail = FALSE), full = cf(reg(y), Z)[1]), 3) }))
print(site); cat("n Bong", sum(m$satp == 0), " n Sinoe", sum(m$satp == 1), "\n")
cat("First stage by site:", round(coef(reg("treated_1d", data = m[m$satp == 0, ]))[Z], 3), round(coef(reg("treated_1d", data = m[m$satp == 1, ]))[Z], 3), "\n")
# Bayesian updating with a sceptical prior N(0, (0.25 control SD)^2)
cat("Posterior under sceptical prior N(0,(0.25 SD)^2):\n")
print(t(sapply(key, function(y) { f <- cf(reg(y), Z); s0 <- 0.25 * sd(m[[y]][m[[Z]] == 0], na.rm = TRUE); pv <- 1 / (1 / s0^2 + 1 / f[2]^2); pm <- pv * f[1] / f[2]^2
  round(c(est = f[1], se = f[2], post_mean = pm, post_sd = sqrt(pv), pr_wrong_sign = pnorm(0, abs(pm), sqrt(pv))), 3) })))

cat("\n== G. Minimum detectable effects (80% power, two-sided 5%) ==\n")
print(t(sapply(key, function(y) { f <- cf(reg(y), Z); cm <- mean(m[[y]][m[[Z]] == 0], na.rm = TRUE); s <- sd(m[[y]][m[[Z]] == 0], na.rm = TRUE)
  round(c(se = f[2], mde = 2.8 * f[2], ctrl_mean = cm, mde_pct_mean = 100 * 2.8 * f[2] / cm, mde_sd = 2.8 * f[2] / s), 2) })))

cat("\n== H. Randomization inference with rank and log statistics (blocks only) ==\n")
B <- model.matrix(~ 0 + factor(block), m); qb <- qr(B)
shuffle <- function(v) v[sample.int(length(v))]   # permute within a group (safe for groups of size one)
P <- replicate(5000, ave(m[[Z]], m$block, FUN = shuffle))
stat <- function(yv, z) { e <- qr.resid(qb, z); sum(e * yv) / sum(e^2) }
print(t(sapply(key[c("illicit", "mining", "farm")], function(y) { yy <- m[[y]]; s <- !is.na(yy); out <- sapply(list(raw = yy, rank = rank(yy, na.last = "keep"), log1p = log1p(yy)), function(v) {
    v[!s] <- mean(v, na.rm = TRUE); obs <- stat(v, m[[Z]]); mean(abs(apply(P, 2, function(z) stat(v, z))) >= abs(obs)) })
  c(share_zero = round(mean(yy == 0, na.rm = TRUE), 2), round(out, 3)) })))
