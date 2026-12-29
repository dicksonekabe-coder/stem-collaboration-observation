# =============================================================================
# STEM Collaboration Project
# STEP 1: Import the raw Qualtrics export and map its structure
# -----------------------------------------------------------------------------
# Rationale: Start from the untouched Qualtrics export so every cleaning
# decision is recorded in code. Before changing anything, learn the file's
# layout, locate each block of ratings, and identify which sessions contain data.
#
# Expected results:
#   1.4  149 rows x 121 columns
#   1.5  13 columns in each rating block
#   1.6  131 rated sessions, 18 empty; one session with group code "H"
# =============================================================================


# -----------------------------------------------------------------------------
# 1.1  Options
#      Print plain decimals instead of scientific notation.
# -----------------------------------------------------------------------------
options(scipen = 999)


# -----------------------------------------------------------------------------
# 1.2  Packages
#      readxl reads .xlsx files; dplyr provides filter/mutate/count.
#      Install once (uncomment the line below if not yet installed).
# -----------------------------------------------------------------------------
# install.packages(c("readxl", "dplyr"))
library(readxl)
library(dplyr)


# -----------------------------------------------------------------------------
# 1.3  File location check
#      Must print TRUE. If FALSE, open the stem-collaboration project
#      (File > Open Project) or move the file into data/raw/.
# -----------------------------------------------------------------------------
raw_file <- "data/raw/STEM-collaborative-zoom-observation_February_16_2026_111.xlsx"
file.exists(raw_file)


# -----------------------------------------------------------------------------
# 1.4  Import the raw export
#      sheet = 1     : the Qualtrics export only (other sheets were hand-made)
#      guess_max     : scan all rows before guessing column types
#      Expected      : 149 rows x 121 columns (one row per Zoom session)
# -----------------------------------------------------------------------------
raw <- read_excel(raw_file, sheet = 1, guess_max = 10000)
dim(raw)


# -----------------------------------------------------------------------------
# 1.5  Map the column blocks
#      Qualtrics stores Student1's ratings LAST (cols 81-93), after Students 2-5.
#      Mapping positions now prevents attaching ratings to the wrong student
#      in Step 2.
#      Expected      : 13 columns in each "Ratings" block and in "Group ratings"
# -----------------------------------------------------------------------------
col_map <- tibble(position = seq_along(raw), name = names(raw)) |>
  mutate(block = case_when(
    position <= 17  ~ "1 Qualtrics metadata",
    position <= 23  ~ "2 Session info (observer, group, module)",
    position <= 28  ~ "3 Student initials (Student1-5)",
    position <= 41  ~ "4 Ratings: Student2",
    position <= 54  ~ "5 Ratings: Student3",
    position <= 67  ~ "6 Ratings: Student4",
    position <= 80  ~ "7 Ratings: Student5",
    position <= 93  ~ "8 Ratings: Student1",
    position <= 106 ~ "9 Group ratings (13 G items)",
    TRUE            ~ "10 Open-ended comments"
  ))

count(col_map, block)


# -----------------------------------------------------------------------------
# 1.6  Session inventory: which sessions contain ratings?
#      n_indiv   : filled individual-rating cells (all five students)
#      n_group   : filled group-rating cells
#      excel_row : row number as seen in Excel (header = row 1)
#      Expected  : 131 rated, 18 empty; one session coded plain "H" (row 76)
# -----------------------------------------------------------------------------
indiv_cols <- 29:93
group_cols <- 94:106

sessions <- raw |>
  mutate(
    excel_row = row_number() + 1,
    n_indiv   = rowSums(!is.na(across(all_of(indiv_cols)))),
    n_group   = rowSums(!is.na(across(all_of(group_cols)))),
    status    = if_else(n_indiv == 0 & n_group == 0, "empty", "rated")
  ) |>
  select(excel_row, observer = 18, group = 20, n_indiv, n_group, status)

# 1.6a  Rated vs. empty sessions
count(sessions, status)

# 1.6b  Sessions per group code
count(sessions, group)

# 1.6c  List the empty sessions
filter(sessions, status == "empty") |> print(n = Inf)


# -----------------------------------------------------------------------------
# 1.7  Output to report back
#      Paste the console output from 1.3, 1.4, 1.5, 1.6a and 1.6b.
#      If these match the expected results, proceed to Step 2.
# -----------------------------------------------------------------------------
