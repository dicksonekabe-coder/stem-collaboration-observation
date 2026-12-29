# =============================================================================
# STEM Collaboration Project
# STEP 8: Reliability - internal consistency and inter-rater agreement
# -----------------------------------------------------------------------------
# Rationale: Alpha and omega show whether a scale's items hang together within
# one observer's ratings. Inter-rater reliability shows whether a second
# observer rating the same students in the same session gives the same
# scores. ICC(2,1) (two-way random, absolute agreement, single rater) is the
# main index because the analysis uses one observer's score per session.
# Because the ICC collapses when students barely differ, the percentage of
# pairs within half a point is reported alongside it. ICC(1,1) is a check,
# since the second observer was not the same person in every session.
#
# Expected results:
#   8.2  alpha / omega: engagement .82/.84, anti-social .86/.86,
#        not knowing .70/.73
#   8.3  79 pairs in 16 sessions (F1 19, H2 60)
#   8.4  ICC(2,1) all pairs .44 / -.01 / .31; within 0.5: 52% / 62% / 56%
#        F1 .87 / .45 / .67 (84% / 100% / 74%); H2 .28 / .00 / .22
#   8.5  H2 mean anti-social score by observer: 1.00, 1.13, 2.07
# =============================================================================


# -----------------------------------------------------------------------------
# 8.1  Packages and data
# -----------------------------------------------------------------------------
library(dplyr)
library(psych)
library(irr)

s3 <- readRDS("data/clean/step03_clean.rds")
s4 <- readRDS("data/clean/step04_imputed.rds")
s7 <- readRDS("data/clean/step07_efa.rds")
scales <- s7$student_scales


# -----------------------------------------------------------------------------
# 8.2  Internal consistency
#      alpha : from the observed ratings
#      omega : one-factor model on the pooled correlations,
#              omega = (sum of loadings)^2 / ((sum)^2 + sum of uniquenesses)
# -----------------------------------------------------------------------------
omega_1f <- function(R) {
  l <- as.numeric(fa(R, nfactors = 1, fm = "pa")$loadings)
  sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
}

internal <- t(sapply(scales, function(items) {
  c(items = length(items),
    alpha = alpha(as.data.frame(s4$student[, items]))$total$raw_alpha,
    omega = omega_1f(s4$R_pooled[items, items]))
}))
round(internal, 2)


# -----------------------------------------------------------------------------
# 8.3  Pair each reliability rating with the primary rating of the same
#      student in the same session (session = group + module)
# -----------------------------------------------------------------------------
scale_scores <- function(d) {
  for (s in names(scales)) d[[s]] <- rowMeans(d[, scales[[s]]], na.rm = TRUE)
  d
}
rated <- s3$clean |> filter(n_items > 0) |> scale_scores()

pairs <- inner_join(
  filter(rated, rating_type == "reliability"),
  filter(rated, rating_type == "primary"),
  by = c("group_team", "module_num", "student_id"),
  suffix = c("_rel", "_pri"))

c(pairs = nrow(pairs),                                         # Expected: 79
  sessions = nrow(distinct(pairs, group_team, module_num)))    # Expected: 16
count(pairs, group_team)                                       # F1 19, H2 60


# -----------------------------------------------------------------------------
# 8.4  ICC(2,1), ICC(1,1) and percentage within half a point
# -----------------------------------------------------------------------------
agreement <- function(d, s) {
  m <- na.omit(cbind(d[[paste0(s, "_pri")]], d[[paste0(s, "_rel")]]))
  i21 <- icc(m, model = "twoway", type = "agreement", unit = "single")
  i11 <- icc(m, model = "oneway", unit = "single")
  data.frame(scale = s, n_pairs = nrow(m),
             ICC21 = i21$value, lower = i21$lbound, upper = i21$ubound,
             ICC11 = i11$value,
             within_half = mean(abs(m[, 1] - m[, 2]) <= 0.5 + 1e-8))
}

irr_table <- bind_rows(lapply(c("All", "F1", "H2"), function(g) {
  d <- if (g == "All") pairs else filter(pairs, group_team == g)
  bind_rows(lapply(names(scales), agreement, d = d)) |> mutate(group = g)
}))
irr_table |> mutate(across(where(is.numeric), ~ round(.x, 2)))


# -----------------------------------------------------------------------------
# 8.5  Observer level: mean scores by observer in the double-rated sessions
#      (shows systematic differences in rating level)
# -----------------------------------------------------------------------------
double_rated <- rated |> semi_join(distinct(pairs, group_team, module_num),
                                   by = c("group_team", "module_num"))
double_rated |>
  group_by(group_team, observer_code) |>
  summarise(n = n(), across(all_of(names(scales)), ~ round(mean(.x, na.rm = TRUE), 2)),
            .groups = "drop")


# -----------------------------------------------------------------------------
# 8.6  Save
# -----------------------------------------------------------------------------
saveRDS(list(internal = internal, pairs = pairs, irr_table = irr_table,
             scales = scales),
        "data/clean/step08_reliability.rds")
