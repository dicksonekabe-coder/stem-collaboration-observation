# =============================================================================
# STEM Collaboration Project
# STEP 6: How many factors?
# -----------------------------------------------------------------------------
# Rationale: Eigenvalues greater than 1 overestimate the number of factors.
# Parallel analysis keeps a factor only if its eigenvalue beats the 95th
# percentile of eigenvalues from random data of the same size; Velicer's MAP
# test keeps factors until the remaining partial correlations stop shrinking.
# Two independent rules agreeing gives a defensible decision.
#
# Expected results:
#   6.2  observed eigenvalues 3.49, 2.64, 2.02, 1.15, 0.71
#   6.3  95th percentile random: 1.39, 1.30, 1.23, 1.17 -> 3 factors
#   6.4  MAP minimum at 3 factors (.046)
# =============================================================================


# -----------------------------------------------------------------------------
# 6.1  Packages and data
# -----------------------------------------------------------------------------
library(psych)

s5 <- readRDS("data/clean/step05_matrices.rds")
R  <- s5$R
n  <- s5$n
p  <- ncol(R)


# -----------------------------------------------------------------------------
# 6.2  Observed eigenvalues
# -----------------------------------------------------------------------------
eig_obs <- eigen(R, only.values = TRUE)$values
round(eig_obs, 3)


# -----------------------------------------------------------------------------
# 6.3  Parallel analysis: 95th percentile of 1,000 random data sets
#      (psych::fa.parallel reports the mean, so the percentile is
#       simulated here directly)
# -----------------------------------------------------------------------------
parallel_95 <- function(n, p, reps = 1000, seed = 2026) {
  set.seed(seed)
  sims <- replicate(reps, eigen(cor(matrix(rnorm(n * p), n, p)),
                                only.values = TRUE)$values)
  apply(sims, 1, quantile, probs = 0.95)
}
eig_rand <- parallel_95(n, p)

pa_table <- data.frame(factor = 1:p, observed = round(eig_obs, 3),
                       random_95 = round(eig_rand, 3),
                       retain = eig_obs > eig_rand)
pa_table[1:6, ]
n_pa <- which(!pa_table$retain)[1] - 1
n_pa                                             # Expected: 3


# -----------------------------------------------------------------------------
# 6.4  Velicer's MAP test
# -----------------------------------------------------------------------------
map <- VSS(R, n = 8, n.obs = n, plot = FALSE)$map
round(map, 4)
n_map <- which.min(map)
n_map                                            # Expected: 3


# -----------------------------------------------------------------------------
# 6.5  Decision and save
# -----------------------------------------------------------------------------
n_factors <- 3
saveRDS(list(pa_table = pa_table, map = map, n_pa = n_pa, n_map = n_map,
             n_factors = n_factors, parallel_95 = parallel_95),
        "data/clean/step06_nfactors.rds")
