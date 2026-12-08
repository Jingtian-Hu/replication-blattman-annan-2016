# Exploratory analysis, not used in the essay.
# The replacement step as a second lottery; blocks without any replacement; never-contacted men; delivered-offer coding.
# Run from the project root: Rscript code/exploratory/replacement_second_lottery.R
suppressMessages({library(haven); library(dplyr); library(estimatr)})
set.seed(20261206)
d <- read_dta("data/analysis_final.dta") %>% zap_labels() %>% zap_formats()
S <- grep("^S_", names(d), value = TRUE); d$block <- apply(as.matrix(d[S]), 1, which.max)
men <- d %>% filter(female == 0) %>% mutate(W = assigned_initial, R = as.integer(assigned_initial == 0 & assigned_final == 1),
  Rreal = as.integer(R == 1 & offered == 1), Rnot = as.integer(R == 1 & offered == 0), N = as.integer(assigned_final == 0))
m <- men %>% filter(sample == 1)
key <- c(illicit_hrs = "actillicit4whrs_v27d_end", mining_hrs = "actminingact4whrs7d_end", farm_hrs = "actownagricultural4whrs7d_end", agri_now = "agrengagednowdum_end", recruit_z = "mobil_ic_z_end")
small <- c("age_bas", "illicitdum_bas", "mainmining_bas", "combatant_bas", "wealth_index_bas", "educ_bas", "farmint_very_bas", "rel_excom_bas")
cat("endline sample: winners", sum(m$W), " replacements", sum(m$R), "(contacted", sum(m$Rreal), ", not contacted", sum(m$Rnot), ") never offered", sum(m$N), "\n")
cat("attendance: W", round(mean(m$treated_1d[m$W == 1]), 3), " R contacted", round(mean(m$treated_1d[m$Rreal == 1]), 3), " R not contacted", round(mean(m$treated_1d[m$Rnot == 1]), 3), " N", round(mean(m$treated_1d[m$N == 1]), 3), "\n")
shuffle <- function(v) v[sample.int(length(v))]   # permute within a group (safe for groups of size one)
perm_p <- function(dd, y, tr, covs, R = 4000) { dd <- dd[!is.na(dd[[y]]), ]; X <- cbind(model.matrix(~ 0 + factor(block), dd), as.matrix(dd[covs])); q <- qr(X); ry <- qr.resid(q, dd[[y]])
  st <- function(z) { rz <- qr.resid(q, z); if (sum(rz^2) < 1e-10) return(NA); sum(rz * ry) / sum(rz^2) }; o <- st(dd[[tr]]); nl <- replicate(R, st(ave(dd[[tr]], dd$block, FUN = shuffle)))
  c(est = o, p = mean(abs(nl) >= abs(o) - 1e-12, na.rm = TRUE)) }
fit <- function(dd, y, tr, covs) { f <- lm_robust(reformulate(c(tr, covs), y), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "stata"); c(est = unname(coef(f)[tr]), se = unname(f$std.error[tr]), p = unname(f$p.value[tr])) }
iv <- function(dd, y, tr, covs) { f <- iv_robust(as.formula(paste(y, "~", paste(c("treated_1d", covs), collapse = "+"), "|", paste(c(tr, covs), collapse = "+"))), data = dd, fixed_effects = ~ block, clusters = cluster, se_type = "CR0")
  c(est = unname(coef(f)["treated_1d"]), se = unname(f$std.error["treated_1d"])) }

cat("\n(1) Two lotteries. A: winners vs never-offered. B (second lottery): replacements vs never-offered, among men not drawn initially. Block FE + 8 covariates.\n")
A <- m %>% filter(R == 0); B <- m %>% filter(W == 0); Bc <- m %>% filter(W == 0, Rnot == 0)
for (k in names(key)) { y <- key[[k]]; a <- fit(A, y, "W", small); b <- fit(B, y, "R", small); bp <- perm_p(B, y, "R", small); bc <- fit(Bc, y, "Rreal", small)
  ia <- iv(A, y, "W", small); ib <- iv(B, y, "R", small)
  cat(sprintf("%-12s ITT_A %7.3f (%.3f) | ITT_B %7.3f (%.3f) perm p %.3f | ITT_B contacted only %7.3f (%.3f) | CACE_A %7.3f (%.3f) CACE_B %7.3f (%.3f)\n", k, a[1], a[2], b[1], b[2], bp[2], bc[1], bc[2], ia[1], ia[2], ib[1], ib[2])) }
bb <- B %>% group_by(block) %>% summarise(n = n(), r = sum(R)) %>% filter(r > 0, r < n); cat("second lottery is informative in", nrow(bb), "blocks,", sum(bb$n), "men (", sum(bb$r), "replacements )\n")
cat("first stage B: ", round(fit(B, "treated_1d", "R", small), 3), "\n")
# precision-weighted pooling of A and B (they share the never-offered group, so not independent: illustrative)
for (k in names(key)) { y <- key[[k]]; ia <- iv(A, y, "W", small); ib <- iv(B, y, "R", small); w <- 1 / c(ia[2], ib[2])^2; cat(sprintf("%-12s pooled CACE %.3f ; difference B - A %.3f (naive se %.3f)\n", k, sum(w * c(ia[1], ib[1])) / sum(w), ib[1] - ia[1], sqrt(ia[2]^2 + ib[2]^2))) }

cat("\n(2) Placebo-type check: men coded as offered but never contacted (Sinoe), vs never-offered men in the same blocks\n")
P <- m %>% filter(W == 0, Rreal == 0) %>% group_by(block) %>% filter(sum(Rnot) > 0, sum(Rnot) < n()) %>% ungroup(); cat("n", nrow(P), " not contacted", sum(P$Rnot), " blocks", n_distinct(P$block), "\n")
for (k in names(key)) { y <- key[[k]]; pp <- perm_p(P, y, "Rnot", "illicitdum_bas"); cat(sprintf("%-12s diff %7.3f perm p %.3f\n", k, pp[1], pp[2])) }

cat("\n(3) Three codings of assignment, full covariates as in the paper would need ctrl; here block FE + 8 covariates\n")
m$offered_real <- m$offered
for (k in names(key)) { y <- key[[k]]; a <- fit(m, y, "assigned_final", small); b <- fit(m, y, "assigned_initial", small); c3 <- fit(m, y, "offered_real", small)
  cat(sprintf("%-12s final %7.3f (%.3f) | initial %7.3f (%.3f) | delivered offers %7.3f (%.3f)\n", k, a[1], a[2], b[1], b[2], c3[1], c3[2])) }

cat("\n(4) Blocks with no replacement (both codings coincide) vs blocks with replacements\n")
m <- m %>% group_by(block) %>% mutate(anyR = as.integer(sum(R) > 0)) %>% ungroup(); cat("men in blocks without replacement:", sum(m$anyR == 0), " with:", sum(m$anyR == 1), "\n")
for (k in names(key)) { y <- key[[k]]; a <- fit(m %>% filter(anyR == 0), y, "assigned_final", small); b <- fit(m %>% filter(anyR == 1), y, "assigned_final", small)
  m$ZxR <- m$assigned_final * m$anyR; f <- lm_robust(reformulate(c("assigned_final", "ZxR", small), y), data = m, fixed_effects = ~ block, clusters = cluster, se_type = "stata")
  cat(sprintf("%-12s no-replacement blocks %7.3f (%.3f) | replacement blocks %7.3f (%.3f) | difference p %.3f\n", k, a[1], a[2], b[1], b[2], f$p.value["ZxR"])) }
