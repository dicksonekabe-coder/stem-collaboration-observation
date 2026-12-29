# =============================================================================
# STEM Collaboration Project
# STEP 4: Missing data and multiple imputation
# -----------------------------------------------------------------------------
# Rationale: Factor analysis needs a complete correlation matrix. Ratings with
# fewer than 7 of 13 items rated carry too little information and are
# excluded. The remaining gaps are tested for randomness (Little's MCAR) and
# filled by multiple imputation, which keeps every student in the analysis
# and reflects uncertainty about the missing values. The 20 correlation
# matrices are averaged on Fisher's z scale.
#
# Expected results:
#   4.2  383 primary ratings: 342 complete, 41 partial
#   4.3  5 ratings with fewer than 7 items excluded -> 378
#   4.4  44 missing cells (0.9%)
#   4.5  Little's MCAR: chi-square(150) = 165.3, p = .183, 14 patterns
#   4.6  imputed values range 1-4
# =============================================================================


# -----------------------------------------------------------------------------
# 4.1  Packages and data
# -----------------------------------------------------------------------------
library(dplyr)
library(naniar)
library(mice)

s3 <- readRDS("data/clean/step03_clean.rds")
q_items <- s3$q_items


# -----------------------------------------------------------------------------
# 4.2  Primary ratings with any item rated
# -----------------------------------------------------------------------------
primary <- filter(s3$clean, rating_type == "primary", n_items > 0)
count(primary, complete = n_items == 13)


# -----------------------------------------------------------------------------
# 4.3  Minimum-information rule: at least 7 of 13 items rated
# -----------------------------------------------------------------------------
sum(primary$n_items < 7)                         # Expected: 5
student <- filter(primary, n_items >= 7)
nrow(student)                                    # Expected: 378


# -----------------------------------------------------------------------------
# 4.4  How much is missing, and where?
# -----------------------------------------------------------------------------
X <- as.data.frame(student[, q_items])
c(missing_cells = sum(is.na(X)),                 # Expected: 44
  percent       = round(100 * mean(is.na(X)), 1))# Expected: 0.9
colSums(is.na(X))


# -----------------------------------------------------------------------------
# 4.5  Little's MCAR test
#      Non-significant p: no evidence that missingness depends on the
#      observed ratings.
# -----------------------------------------------------------------------------
mcar <- mcar_test(X)
mcar


# -----------------------------------------------------------------------------
# 4.6  Multiple imputation
#      Predictive mean matching borrows observed values from similar cases,
#      so imputed ratings stay on the 1-4 scale.
# -----------------------------------------------------------------------------
imp <- mice(X, m = 20, method = "pmm", seed = 2026, printFlag = FALSE)
completed <- lapply(1:20, function(i) mice::complete(imp, i))
range(unlist(completed))                         # Expected: 1 4


# -----------------------------------------------------------------------------
# 4.7  Pool the 20 correlation matrices (Fisher's z)
# -----------------------------------------------------------------------------
pool_cor <- function(data_list) {
  z <- lapply(data_list, function(d) { r <- cor(d); diag(r) <- 0; atanh(r) })
  r <- tanh(Reduce(`+`, z) / length(z))
  diag(r) <- 1
  r
}
R_pooled <- pool_cor(completed)
round(R_pooled, 2)


# -----------------------------------------------------------------------------
# 4.8  Save
# -----------------------------------------------------------------------------
saveRDS(list(student = student, completed = completed, R_pooled = R_pooled,
             mcar = mcar, pool_cor = pool_cor,
             q_items = q_items, q_labels = s3$q_labels),
        "data/clean/step04_imputed.rds")
