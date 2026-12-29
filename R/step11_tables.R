# =============================================================================
# STEM Collaboration Project
# STEP 11: Manuscript tables and session information
# -----------------------------------------------------------------------------
# Rationale: Every number in the manuscript tables is written from the saved
# results of Steps 5-10, so tables can be regenerated exactly after any change.
#
# Output: output/paper1_tables.xlsx (Tables 1-6), output/session_info.txt
# =============================================================================


# -----------------------------------------------------------------------------
# 11.1  Packages and saved results
# -----------------------------------------------------------------------------
library(dplyr)
library(writexl)

s3  <- readRDS("data/clean/step03_clean.rds")
s5  <- readRDS("data/clean/step05_matrices.rds")
s7  <- readRDS("data/clean/step07_efa.rds")
s8  <- readRDS("data/clean/step08_reliability.rds")
s9  <- readRDS("data/clean/step09_multilevel.rds")
s10 <- readRDS("data/clean/step10_session.rds")
r10 <- readRDS("data/clean/step10_rq5.rds")

q_labels <- setNames(s3$q_labels, s3$q_items)
g_labels <- setNames(s3$g_labels, s3$g_items)
r2 <- function(d) mutate(d, across(where(is.numeric), ~ round(.x, 2)))

loading_table <- function(fit, labels) {
  L <- unclass(fit$loadings)
  data.frame(item = labels[rownames(L)], round(L, 2),
             h2 = round(fit$communality, 2), row.names = NULL)
}


# -----------------------------------------------------------------------------
# 11.2  Tables
# -----------------------------------------------------------------------------
table1 <- data.frame(item = q_labels, round(s5$desc[, 1:5], 2),
                     s5$freq, row.names = NULL, check.names = FALSE)

table2 <- loading_table(s7$fit_final, q_labels)
table3 <- loading_table(s10$fit_session, g_labels)

table4 <- bind_rows(
  data.frame(level = "student", scale = rownames(s8$internal), s8$internal),
  data.frame(level = "session", scale = rownames(s10$session_internal),
             s10$session_internal)) |> r2()

table4b <- r2(s8$irr_table)

table5 <- data.frame(scale = rownames(s9$var_table), s9$var_table,
                     row.names = NULL)

table6 <- r2(r10$rq5)


# -----------------------------------------------------------------------------
# 11.3  Write
# -----------------------------------------------------------------------------
dir.create("output", showWarnings = FALSE)
write_xlsx(list(`Table1 Items`          = table1,
                `Table2 Student EFA`    = table2,
                `Table3 Session EFA`    = table3,
                `Table4 Reliability`    = table4,
                `Table4b Inter-rater`   = table4b,
                `Table5 Variance`       = table5,
                `Table6 RQ5`            = table6),
           "output/paper1_tables.xlsx")

writeLines(capture.output(sessionInfo()), "output/session_info.txt")
