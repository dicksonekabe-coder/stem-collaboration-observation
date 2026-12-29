# =============================================================================
# STEM Collaboration Project
# STEP 9: Sources of variance and within-student structure
# -----------------------------------------------------------------------------
# Rationale: Ratings are nested: the same students were rated in many
# sessions, within groups. A multilevel model splits each scale's variance
# into student, group, session and residual parts, showing whether a behavior
# is trait-like (student), climate-like (group/session) or situational
# (residual). Repeating the EFA on person-mean-centered data tests whether
# the structure also holds within students over time.
#
# Expected results (session / student / group / residual):
#   9.2  engagement   1.6 / 56.1 /  2.6 / 39.7
#        anti-social  8.9 / 32.5 / 27.0 / 31.6
#        not knowing 10.8 / 27.3 /  2.4 / 59.6
#   9.3  within-student congruence 1.00 / .98 / .99
# =============================================================================


# -----------------------------------------------------------------------------
# 9.1  Packages and data
# -----------------------------------------------------------------------------
library(dplyr)
library(lme4)
library(psych)

s4 <- readRDS("data/clean/step04_imputed.rds")
s7 <- readRDS("data/clean/step07_efa.rds")
scales <- s7$student_scales

# Scale score = mean of the scale's observed items
scale_scores <- function(d) {
  for (s in names(scales)) d[[s]] <- rowMeans(d[, scales[[s]]], na.rm = TRUE)
  d
}
student <- scale_scores(s4$student)              # 378 ratings with scale scores


# -----------------------------------------------------------------------------
# 9.2  Variance decomposition (crossed random intercepts)
#      excel_row identifies the session
# -----------------------------------------------------------------------------
variance_shares <- function(score) {
  fit <- lmer(reformulate("1 + (1 | group_team) + (1 | student_id) + (1 | excel_row)",
                          response = score), data = student, REML = TRUE)
  vc <- as.data.frame(VarCorr(fit))
  v <- setNames(vc$vcov, vc$grp)
  round(100 * c(session  = v[["excel_row"]], student = v[["student_id"]],
                group    = v[["group_team"]], residual = v[["Residual"]]) / sum(v), 1)
}
var_table <- t(sapply(names(scales), variance_shares))
var_table


# -----------------------------------------------------------------------------
# 9.3  Within-student EFA
#      Center each student's ratings on that student's own mean (in every
#      imputed data set), pool the correlations, and refit the 3 factors.
# -----------------------------------------------------------------------------
items <- s7$final_items
centered <- lapply(s4$completed, function(d) {
  d <- d[, items]
  as.data.frame(lapply(d, function(x) x - ave(x, student$student_id)))
})
R_within <- s4$pool_cor(centered)

fit_within <- s7$run_efa(R_within, items, 3, nrow(student))
print(fit_within$loadings, cutoff = .30, sort = TRUE)
within_congruence <- apply(abs(factor.congruence(s7$fit_final, fit_within)), 1, max)
round(within_congruence, 2)


# -----------------------------------------------------------------------------
# 9.4  Save
# -----------------------------------------------------------------------------
saveRDS(list(var_table = var_table, fit_within = fit_within,
             within_congruence = within_congruence),
        "data/clean/step09_multilevel.rds")
