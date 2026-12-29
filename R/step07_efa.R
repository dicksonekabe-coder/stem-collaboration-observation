# =============================================================================
# STEM Collaboration Project
# STEP 7: Student-level exploratory factor analysis
# -----------------------------------------------------------------------------
# Rationale: Principal axis factoring makes no normality assumption, which
# suits skewed ratings; promax rotation lets factors correlate. Items are
# kept if they load >= .40 on one factor, beat every other loading by >= .15,
# and have sampling adequacy (MSA) >= .50. Items are removed one at a time,
# re-estimating after each removal. Robustness is checked with Tucker's
# congruence across missing-data methods and correlation types.
#
# Expected results:
#   7.2  4-factor solution: a fourth factor defined only by q12 -> rejected
#   7.3  3 factors: q12 (persists) loads .37, h2 .19 -> removed
#   7.4  q5 (superficial) cross-loads .41 / .30 -> removed
#   7.5  final 11 items, 57.9% of variance
#        Engagement: q2 .89, q1 .78, q3 .65, q4 .62, q13 .62
#        Anti-social: q6 .87, q7 .83, q10 .74
#        Not knowing: q9 .80, q8 .78, q11 .47
#   7.6  congruence 1.00 for pairwise, complete-case (n = 355), polychoric
# =============================================================================


# -----------------------------------------------------------------------------
# 7.1  Packages, data and helpers
# -----------------------------------------------------------------------------
library(psych)

s4 <- readRDS("data/clean/step04_imputed.rds")
s5 <- readRDS("data/clean/step05_matrices.rds")
R  <- s5$R
n  <- s5$n
labels <- setNames(s4$q_labels, s4$q_items)

run_efa <- function(R, items, nf, n) {
  fa(R[items, items], nfactors = nf, n.obs = n, fm = "pa", rotate = "promax")
}

# Retention check: highest loading, gap to the next loading, MSA
check_items <- function(fit, R, items) {
  L <- abs(unclass(fit$loadings))
  srt <- t(apply(L, 1, sort, decreasing = TRUE))
  data.frame(item  = labels[items],
             max   = round(srt[, 1], 2),
             gap   = round(srt[, 1] - srt[, 2], 2),
             h2    = round(fit$communality, 2),
             MSA   = round(KMO(R[items, items])$MSAi, 2),
             keep  = srt[, 1] >= .40 & (srt[, 1] - srt[, 2]) >= .15 &
                     KMO(R[items, items])$MSAi >= .50)
}


# -----------------------------------------------------------------------------
# 7.2  Four-factor solution (one more than parallel analysis) for comparison
# -----------------------------------------------------------------------------
all_items <- s4$q_items
fit4 <- run_efa(R, all_items, 4, n)
print(fit4$loadings, cutoff = .30, sort = TRUE)


# -----------------------------------------------------------------------------
# 7.3  Three factors, all 13 items
# -----------------------------------------------------------------------------
fit3a <- run_efa(R, all_items, 3, n)
print(fit3a$loadings, cutoff = .30, sort = TRUE)
check_items(fit3a, R, all_items)                 # q12 fails: weakest item


# -----------------------------------------------------------------------------
# 7.4  Remove q12 (persist when challenged) and re-estimate
# -----------------------------------------------------------------------------
items_b <- setdiff(all_items, "q12")
fit3b <- run_efa(R, items_b, 3, n)
check_items(fit3b, R, items_b)                   # q5 fails: cross-loading


# -----------------------------------------------------------------------------
# 7.5  Remove q5 (superficial responses): final solution
# -----------------------------------------------------------------------------
final_items <- setdiff(items_b, "q5")
fit_final <- run_efa(R, final_items, 3, n)
print(fit_final$loadings, cutoff = .30, sort = TRUE)
check_items(fit_final, R, final_items)           # all TRUE
round(fit_final$Vaccounted, 3)                   # cumulative: .579
round(fit_final$Phi, 2)                          # factor correlations


# -----------------------------------------------------------------------------
# 7.6  Robustness: same solution under other analytic choices?
#      Tucker's congruence >= .95 means the factors are essentially equal.
# -----------------------------------------------------------------------------
X <- as.data.frame(s4$student[, s4$q_items])

R_pairwise <- cor(X, use = "pairwise.complete.obs")
R_complete <- cor(na.omit(X[, final_items]))     # complete on the 11 retained items
nrow(na.omit(X[, final_items]))                  # Expected: 355

# Polychoric: merge categories used fewer than 10 times into their neighbor
merge_sparse <- function(x, min_n = 10) {
  repeat {
    tab <- table(x)
    if (length(tab) < 3 || all(tab >= min_n)) break
    small <- as.numeric(names(tab)[which.min(tab)])
    vals  <- as.numeric(names(tab))
    nb    <- vals[vals != small][which.min(abs(vals[vals != small] - small))]
    x[x == small] <- nb
  }
  x
}
R_poly <- polychoric(as.data.frame(lapply(s4$completed[[1]], merge_sparse)))$rho

congruence <- sapply(list(pairwise = R_pairwise, complete = R_complete,
                          polychoric = R_poly), function(Rx) {
  alt <- run_efa(Rx, final_items, 3, n)
  apply(abs(factor.congruence(fit_final, alt)), 1, max)
})
round(congruence, 2)                             # Expected: all 1.00


# -----------------------------------------------------------------------------
# 7.7  Scales and save
# -----------------------------------------------------------------------------
student_scales <- list(engagement  = c("q1", "q2", "q3", "q4", "q13"),
                       antisocial  = c("q6", "q7", "q10"),
                       not_knowing = c("q8", "q9", "q11"))

saveRDS(list(fit4 = fit4, fit_final = fit_final, final_items = final_items,
             student_scales = student_scales, congruence = congruence,
             run_efa = run_efa),
        "data/clean/step07_efa.rds")
