# Exploratory analysis, not used in the essay.
# Were the men offered places after others declined a random subset of the men not drawn at first?
# Run from the project root: Rscript code/exploratory/replacement_balance.R
suppressMessages({library(haven); library(dplyr)})
set.seed(20261202)
d <- read_dta("data/analysis_final.dta") %>% zap_labels() %>% zap_formats()
S <- grep("^S_", names(d), value = TRUE); d$block <- apply(as.matrix(d[S]), 1, which.max)
men <- d %>% filter(female == 0)
C <- men %>% filter(assigned_initial == 0) %>% mutate(repl = assigned_final, repl_real = as.integer(assigned_final == 1 & offered == 1), notlooked = as.integer(assigned_final == 1 & offered == 0))
small <- c("age_bas", "illicitdum_bas", "mainmining_bas", "combatant_bas", "wealth_index_bas", "educ_bas", "farmint_very_bas", "rel_excom_bas")
shuffle <- function(v) v[sample.int(length(v))]   # permute within a group (safe for groups of size one)
run <- function(dat, tr, g, lab) { dat$g <- dat[[g]]; cat("\n==", lab, "| grouping:", g, "| n", nrow(dat), " treated", sum(dat[[tr]]), "\n")
  B <- model.matrix(~ 0 + factor(g), dat); q0 <- qr(B); X <- cbind(B, as.matrix(dat[small])); q1 <- qr(X); k <- q1$rank - q0$rank; z <- dat[[tr]]
  Fs <- function(z) { s0 <- sum(qr.resid(q0, z)^2); s1 <- sum(qr.resid(q1, z)^2); ((s0 - s1) / k) / (s1 / (nrow(dat) - q1$rank)) }
  P <- replicate(4000, ave(z, dat$g, FUN = shuffle)); obs <- Fs(z); cat(sprintf("joint F = %.2f, permutation p = %.3f\n", obs, mean(apply(P, 2, Fs) >= obs)))
  for (v in small) { ry <- qr.resid(q0, dat[[v]]); st <- function(z) { rz <- qr.resid(q0, z); sum(rz * ry) / sum(rz^2) }; o <- st(z); nl <- apply(P, 2, st)
    cat(sprintf("  %-18s diff %7.3f  p %.3f\n", v, o, mean(abs(nl) >= abs(o) - 1e-12))) } }
run(C, "repl", "block", "all replacements")
run(C, "repl", "stratum_adm", "all replacements")
run(C %>% filter(notlooked == 0), "repl_real", "stratum_adm", "offered at pickup only")
run(C %>% filter(satp == 0), "repl", "stratum_adm", "Bong site")
run(C %>% filter(satp == 1), "repl", "stratum_adm", "Sinoe site, all replacements")
x <- C %>% group_by(stratum_adm) %>% summarise(block = first(block), satp = first(satp), n = n(), r = sum(repl), ill = mean(illicitdum_bas)) %>% filter(r > 0)
print(as.data.frame(x))
# endline: replacements vs never-offered outcomes are post-treatment; skip. Compare winners to all initial controls on illicit baseline as reference
cat("\nreference: initial lottery balance on illicitdum_bas within block:", round(coef(lm(illicitdum_bas ~ assigned_initial + factor(block), men))[2], 3), "\n")
