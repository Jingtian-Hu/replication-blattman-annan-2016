# Exploratory analysis, not used in the essay.
# Spillovers among offered and non-offered men and across villages in the same block, using village saturation.
# Assignment is the authors' final offer (assigned_final), as in the essay.
# Run from the project root: Rscript code/exploratory/spillover_within_and_across_villages.R
suppressMessages({library(haven); library(dplyr); library(estimatr); library(randomizr)})
set.seed(20261201)
d <- read_dta("data/analysis_final.dta") %>% zap_labels() %>% zap_formats()
S <- grep("^S_", names(d), value = TRUE); d$block <- apply(as.matrix(d[S]), 1, which.max)
men <- d %>% filter(female == 0) %>% mutate(found = sample)
cat("men:", nrow(men), " cluster NA:", sum(is.na(men$cluster)), " found:", sum(men$found), "\n")
cat("cluster vs stratum_adm: clusters", n_distinct(men$cluster), "strata_adm", n_distinct(men$stratum_adm), "blocks", n_distinct(men$block), "\n")
bc <- men %>% group_by(block) %>% summarise(ncl = n_distinct(cluster), n = n(), m1 = sum(assigned_final))
cat("blocks by #villages:\n"); print(table(bc$ncl))
cat("men in multi-village blocks:", sum(bc$n[bc$ncl > 1]), "of", sum(bc$n), "\n")
men <- men %>% left_join(bc %>% select(block, ncl), by = "block")
z <- men$assigned_final
sat_of <- function(z) { s1 <- ave(z, men$cluster, FUN = sum); n1 <- ave(z, men$cluster, FUN = length); ifelse(n1 > 1, (s1 - z) / (n1 - 1), NA) }
# other villages in the same block (leave-own-village-out)
osat_of <- function(z) { sb <- ave(z, men$block, FUN = sum); nb <- ave(z, men$block, FUN = length)
  sc <- ave(z, men$cluster, men$block, FUN = sum); nc <- ave(z, men$cluster, men$block, FUN = length); ifelse(nb > nc, (sb - sc) / (nb - nc), NA) }
men$sat <- sat_of(z); men$osat <- osat_of(z)
B <- model.matrix(~ 0 + factor(block), men)
res_sat <- function(v, idx) { ok <- idx & !is.na(v); X <- B[ok, colSums(B[ok, , drop = FALSE]) > 0, drop = FALSE]; r <- rep(NA, length(v)); r[ok] <- qr.resid(qr(X), v[ok]); r }
cat("SD of village saturation net of block FE: not offered", sd(res_sat(men$sat, z == 0 & men$found == 1), na.rm = TRUE), " offered", sd(res_sat(men$sat, z == 1 & men$found == 1), na.rm = TRUE), "\n")
cat("  raw SD sat: ", sd(men$sat, na.rm = TRUE), "\n")
eff <- function(idx) { r <- res_sat(men$sat, idx); sum(abs(r) > 1e-8, na.rm = TRUE) }
cat("men with within-block variation in saturation: not offered", eff(z == 0 & men$found == 1), "of", sum(z == 0 & men$found == 1), "; offered", eff(z == 1 & men$found == 1), "of", sum(z == 1 & men$found == 1), "\n")

key <- c(recruit_z = "mobil_ic_z_end", illicit_hrs = "actillicit4whrs_v27d_end", mining_hrs = "actminingact4whrs7d_end", farm_hrs = "actownagricultural4whrs7d_end")
decl <- declare_ra(blocks = men$block, block_m = tapply(z, men$block, sum)[as.character(sort(unique(men$block)))])
perm <- obtain_permutation_matrix(decl, maximum_permutations = 3000)
stat <- function(zz, y, arm, f) { v <- f(zz); ok <- zz == arm & !is.na(v) & !is.na(y)
  X <- cbind(v[ok], B[ok, colSums(B[ok, , drop = FALSE]) > 0, drop = FALSE]); q <- qr(X); if (q$rank < ncol(X) && !(1 %in% q$pivot[seq_len(q$rank)])) return(NA); coef(lm.fit(X, y[ok]))[1] }
out <- list()
for (k in names(key)) { y <- men[[key[[k]]]]; y[men$found == 0] <- NA
  tau <- coef(lm_robust(y ~ z, fixed_effects = ~ men$block))[1]; y0 <- y - tau * z       # constant direct effect removed
  for (arm in 0:1) for (nm in c("village", "other villages in block")) { f <- if (nm == "village") sat_of else osat_of
    obs <- stat(z, y0, arm, f); null <- apply(perm, 2, stat, y = y0, arm = arm, f = f)
    # clustered SE version
    v <- f(z); dd <- data.frame(y = y, v = v, block = men$block, cl = men$cluster)[z == arm & !is.na(v) & !is.na(y), ]
    fit <- tryCatch(lm_robust(y ~ v, fixed_effects = ~ block, clusters = cl, data = dd, se_type = "stata"), error = function(e) NULL)
    out[[length(out) + 1]] <- data.frame(outcome = k, arm = ifelse(arm == 1, "offered", "not offered"), exposure = nm, coef = unname(obs),
      se_cl = if (is.null(fit)) NA else fit$std.error["v"], p_ri = mean(abs(null - mean(null, na.rm = TRUE)) >= abs(obs - mean(null, na.rm = TRUE)), na.rm = TRUE), n = nrow(dd)) } }
res <- bind_rows(out); print(res, digits = 3, row.names = FALSE)

# take-up among offered men vs village saturation (descriptive, clustered SE)
w <- men %>% filter(assigned_final == 1, !is.na(sat))
print(summary(lm_robust(treated_1d ~ sat, fixed_effects = ~ block, clusters = cluster, data = w, se_type = "stata"))$coefficients, digits = 3)
print(summary(lm_robust(treated_totdays ~ sat, fixed_effects = ~ block, clusters = cluster, data = w, se_type = "stata"))$coefficients, digits = 3)
# ITT by tercile-free split: high vs low saturation relative to block mean (pooled interaction)
m <- men %>% filter(found == 1, !is.na(sat)) %>% group_by(block) %>% mutate(satc = sat - mean(sat)) %>% ungroup()
for (k in names(key)) { f <- lm_robust(reformulate(c("assigned_final*satc"), key[[k]]), fixed_effects = ~ block, clusters = cluster, data = m, se_type = "stata")
  cat(k, ": Z", round(coef(f)[1], 3), " sat", round(coef(f)[2], 3), "(p", round(f$p.value[2], 3), ")  Z x sat", round(coef(f)[3], 3), "(p", round(f$p.value[3], 3), ")\n") }
