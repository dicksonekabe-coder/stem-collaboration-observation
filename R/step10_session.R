# =============================================================================
# STEM Collaboration Project
# STEP 10: Session-level EFA and links between group climate and students
# -----------------------------------------------------------------------------
# Rationale: Group items describe the whole session, so they are analyzed
# with one row per session (primary ratings only). The same factor-analytic
# rules as Step 7 apply. Then each student scale is regressed on the session
# scales in multilevel models (RQ5): does a student behave differently in
# more inclusive or more discordant sessions?
#
# Expected results:
#   10.2  104 sessions; bullying (g8) = 1 in 100 of 103 sessions -> dropped
#   10.3  12 items: KMO = .716; Bartlett chi-square(66) = 337.8
#   10.4  parallel analysis and MAP: 2 factors
#   10.5  removed in turn: g11 (MSA .42), g12 (loading .26), g2 (.41/.38)
#   10.6  final 9 items, 44.3% of variance; r = -.31
#         Inclusive: g1 .83, g4 .82, g3 .67, g5 .57, g6 .46, g9 .45
#         Discord:   g10 .76, g7 .74, g13 .44
#   10.7  alpha / omega: inclusive .78/.80, discord .68/.70
#   10.8  n = 374; engagement <- inclusive .12 [.04, .20];
#         anti-social <- inclusive -.11 [-.19, -.03];
#         anti-social <- discord .19 [.11, .28];
#         not knowing <- discord .13 [.03, .24];
#         not knowing <- inclusive .06 [-.05, .17] (not significant)
# =============================================================================


# -----------------------------------------------------------------------------
# 10.1  Packages and data
# -----------------------------------------------------------------------------
library(dplyr)
library(psych)
library(lme4)

s3 <- readRDS("data/clean/step03_clean.rds")
s4 <- readRDS("data/clean/step04_imputed.rds")
s6 <- readRDS("data/clean/step06_nfactors.rds")
s7 <- readRDS("data/clean/step07_efa.rds")
g_labels <- setNames(s3$g_labels, s3$g_items)


# -----------------------------------------------------------------------------
# 10.2  One row per primary session; at least 2 group items rated
# -----------------------------------------------------------------------------
sessions <- s3$clean |>
  filter(rating_type == "primary") |>
  distinct(excel_row, group_team, .keep_all = TRUE) |>
  select(excel_row, group_team, all_of(s3$g_items))
sessions$n_group <- rowSums(!is.na(sessions[, s3$g_items]))
nrow(sessions)                                   # 105
sessions <- filter(sessions, n_group >= 2)
nrow(sessions)                                   # Expected: 104

table(sessions$g8, useNA = "ifany")              # Expected: 1 in 100 of 103
items <- setdiff(s3$g_items, "g8")


# -----------------------------------------------------------------------------
# 10.3  Factorability (pairwise Pearson; under 1% missing)
# -----------------------------------------------------------------------------
G  <- as.data.frame(sessions[, items])
Rg <- cor(G, use = "pairwise.complete.obs")
ng <- nrow(G)
KMO(Rg)$MSA                                      # Expected: .716
cortest.bartlett(Rg, n = ng)                     # Expected: chi-square(66) = 337.8


# -----------------------------------------------------------------------------
# 10.4  Number of factors
# -----------------------------------------------------------------------------
eig_obs  <- eigen(Rg, only.values = TRUE)$values
eig_rand <- s6$parallel_95(ng, length(items))
round(cbind(observed = eig_obs, random_95 = eig_rand)[1:5, ], 3)
which.min(VSS(Rg, n = 6, n.obs = ng, plot = FALSE)$map)          # Expected: 2


# -----------------------------------------------------------------------------
# 10.5  Item removal, one at a time
# -----------------------------------------------------------------------------
efa2 <- function(items) fa(Rg[items, items], nfactors = 2, n.obs = ng,
                           fm = "pa", rotate = "promax")
show <- function(fit, items) {
  L <- abs(unclass(fit$loadings)); srt <- t(apply(L, 1, sort, decreasing = TRUE))
  data.frame(item = g_labels[items], max = round(srt[, 1], 2),
             gap = round(srt[, 1] - srt[, 2], 2),
             MSA = round(KMO(Rg[items, items])$MSAi, 2))
}

show(efa2(items), items)                         # g11: MSA below .50
items <- setdiff(items, "g11")
show(efa2(items), items)                         # g12: highest loading .26
items <- setdiff(items, "g12")
show(efa2(items), items)                         # g2: cross-loads .41 / .38
items <- setdiff(items, "g2")


# -----------------------------------------------------------------------------
# 10.6  Final session-level solution
# -----------------------------------------------------------------------------
fit_session <- efa2(items)
print(fit_session$loadings, cutoff = .30, sort = TRUE)
show(fit_session, items)
round(fit_session$Vaccounted, 3)                 # cumulative: .443
round(fit_session$Phi, 2)                        # Expected: -.31

session_scales <- list(inclusive = c("g1", "g3", "g4", "g5", "g6", "g9"),
                       discord   = c("g7", "g10", "g13"))


# -----------------------------------------------------------------------------
# 10.7  Internal consistency of the session scales
# -----------------------------------------------------------------------------
omega_1f <- function(R) {
  l <- as.numeric(fa(R, nfactors = 1, fm = "pa")$loadings)
  sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
}
session_internal <- t(sapply(session_scales, function(it) {
  c(items = length(it),
    alpha = alpha(G[, it])$total$raw_alpha,
    omega = omega_1f(Rg[it, it]))
}))
round(session_internal, 2)

for (s in names(session_scales)) {
  sessions[[s]] <- rowMeans(sessions[, session_scales[[s]]], na.rm = TRUE)
}
saveRDS(list(sessions = sessions, fit_session = fit_session,
             session_items = items, session_scales = session_scales,
             session_internal = session_internal),
        "data/clean/step10_session.rds")


# -----------------------------------------------------------------------------
# 10.8  RQ5: student scales regressed on session scales
#       All variables standardized, so coefficients are standardized betas.
#       Random intercepts for student and group; 95% Wald intervals.
# -----------------------------------------------------------------------------
scales <- s7$student_scales
student <- s4$student
for (s in names(scales)) student[[s]] <- rowMeans(student[, scales[[s]]], na.rm = TRUE)

rq5_data <- student |>
  inner_join(select(sessions, excel_row, inclusive, discord), by = "excel_row") |>
  mutate(across(c(all_of(names(scales)), inclusive, discord),
                ~ as.numeric(scale(.x)), .names = "z_{.col}"))
nrow(rq5_data)                                   # Expected: 374

rq5 <- bind_rows(lapply(names(scales), function(y) {
  fit <- lmer(reformulate(c("z_inclusive", "z_discord",
                            "(1 | student_id)", "(1 | group_team)"),
                          response = paste0("z_", y)), data = rq5_data)
  ci <- confint(fit, parm = c("z_inclusive", "z_discord"), method = "Wald")
  data.frame(outcome = y, predictor = c("inclusive", "discord"),
             beta = fixef(fit)[c("z_inclusive", "z_discord")],
             lower = ci[, 1], upper = ci[, 2])
}))
rownames(rq5) <- NULL
rq5 |> mutate(across(where(is.numeric), ~ round(.x, 2)))

# Raw correlations for comparison
round(cor(rq5_data[, c(names(scales), "inclusive", "discord")],
          use = "pairwise.complete.obs")[names(scales), c("inclusive", "discord")], 2)

saveRDS(list(rq5 = rq5, rq5_data = rq5_data), "data/clean/step10_rq5.rds")
