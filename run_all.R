# =============================================================================
# STEM Collaboration Project: run the full pipeline (Steps 1-11)
# -----------------------------------------------------------------------------
# Run from the project root (the folder that contains this file).
# Each step reads the .rds file saved by the previous step from data/clean/
# and saves its own, so steps can also be run one at a time.
#
# Requires the raw data in data/raw/ and the private lookup files in
# data/private/ (see data/README.md). Neither is included in this repository.
# =============================================================================

# 0.1  Packages (install once if missing)
pkgs <- c("readxl", "dplyr", "tidyr", "psych", "naniar",
          "mice", "lme4", "irr", "writexl")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

# 0.2  Check that the data are in place
raw_file <- "data/raw/STEM-collaborative-zoom-observation_February_16_2026_111.xlsx"
if (!file.exists(raw_file)) {
  stop("Raw data not found. See data/README.md for the expected files.")
}
if (!all(file.exists(c("data/private/observer_key.csv", "data/private/initials_key.csv")))) {
  stop("Private lookup files not found in data/private/. See data/README.md.")
}

# 0.3  Run every step script in order (R/step01_*.R ... R/step11_*.R)
steps <- sort(list.files("R", pattern = "^step[0-9]{2}_.*\\.R$", full.names = TRUE))
for (s in steps) {
  message("\n==================== Running ", basename(s), " ====================")
  set.seed(2026)
  source(s, echo = TRUE, max.deparse.length = Inf)
}

# 0.4  Record the software environment used for the run
writeLines(capture.output(sessionInfo()), "output/session_info.txt")
message("\nDone. Tables: output/paper1_tables.xlsx")
