# =============================================================================
# STEM Collaboration Project
# STEP 5: Item distributions and factorability
# -----------------------------------------------------------------------------
# Rationale: Before extracting factors, check that the items share enough
# common variance (KMO, Bartlett) and decide which correlation type fits the
# data. Rare behaviors leave some rating categories almost empty, which makes
# polychoric correlations unstable; Pearson correlations are then the main
# analysis and polychoric correlations a robustness check.
#
# Expected results:
#   5.2  skew: q6 2.21, q7 2.71, q10 2.97 (kurtosis 8.57)
#   5.3  rating 4 rarely used for q4, q5, q6, q7, q9, q10, q12
#   5.4  Pearson KMO = .74; Bartlett chi-square(78) = 2096.5
#   5.5  polychoric KMO = .12 (near-singular; determinant near 0)
# =============================================================================


# -----------------------------------------------------------------------------
# 5.1  Packages and data
# -----------------------------------------------------------------------------
library(dplyr)
library(psych)

s4 <- readRDS("data/clean/step04_imputed.rds")
X  <- as.data.frame(s4$student[, s4$q_items])
n  <- nrow(X)                                    # 378


# -----------------------------------------------------------------------------
# 5.2  Item descriptives (observed data)
# -----------------------------------------------------------------------------
desc <- describe(X)[, c("n", "mean", "sd", "skew", "kurtosis")]
desc$item <- s4$q_labels
round(desc[, 1:5], 2)


# -----------------------------------------------------------------------------
# 5.3  How often was each rating used?
# -----------------------------------------------------------------------------
freq <- t(sapply(X, function(x) table(factor(x, levels = 1:4))))
freq


# -----------------------------------------------------------------------------
# 5.4  Factorability of the pooled Pearson matrix
# -----------------------------------------------------------------------------
R <- s4$R_pooled
kmo_pearson <- KMO(R)
kmo_pearson$MSA                                  # Expected: .74
round(kmo_pearson$MSAi, 2)                       # every item should be >= .50
bartlett <- cortest.bartlett(R, n = n)
bartlett                                         # Expected: chi-square(78) = 2096.5


# -----------------------------------------------------------------------------
# 5.5  Polychoric check (first imputed data set)
# -----------------------------------------------------------------------------
poly <- polychoric(s4$completed[[1]])$rho
KMO(poly)$MSA                                    # Expected: about .12 (far below .50)
det(poly)                                        # near zero = near-singular


# -----------------------------------------------------------------------------
# 5.6  Save
# -----------------------------------------------------------------------------
saveRDS(list(R = R, n = n, desc = desc, freq = freq,
             kmo = kmo_pearson, bartlett = bartlett, poly = poly),
        "data/clean/step05_matrices.rds")
