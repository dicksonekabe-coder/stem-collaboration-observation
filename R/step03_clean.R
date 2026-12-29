# =============================================================================
# STEM Collaboration Project
# STEP 3: Clean records, code observers and students, set rating type
# -----------------------------------------------------------------------------
# Rationale: Raw entries contain spelling variants, notes typed into the
# initials fields, records filed under the wrong group, and two observers
# marked primary for the same session. Each correction is made here in code
# so the decision trail is complete.
#
# Privacy: observer names and student initials are NOT written in this script.
# They are read from two private lookup files in data/private/ (not shared):
#   observer_key.csv  columns: observer_raw, observer_code
#   initials_key.csv  columns: group_team, initials_raw, initials_clean
#
# Expected results:
#   3.2  130 session keys after fixing semester labels and duplicates
#   3.4  497 rows after removing one repeated record
#   3.5  12 absent students removed -> 485 rows
#   3.8  130 records: 105 primary, 25 reliability
#   3.9  383 primary ratings with any item rated: 36 students, 105 sessions,
#        9 groups
# =============================================================================


# -----------------------------------------------------------------------------
# 3.1  Packages and inputs
# -----------------------------------------------------------------------------
library(readxl)
library(dplyr)

s2   <- readRDS("data/clean/step02_long.rds")
long <- s2$long

observer_key <- read.csv("data/private/observer_key.csv", stringsAsFactors = FALSE)
initials_key <- read.csv("data/private/initials_key.csv", stringsAsFactors = FALSE)


# -----------------------------------------------------------------------------
# 3.2  Team codes from the team's working sheet (Cleaned_sheet_5)
#      Selected by position because the header "Semester " has a trailing space.
#      Fixes: semester spelling variants ("Fall  2023", "Fall2023"); where a
#      session has mixed primary codes, the most frequent code is used.
# -----------------------------------------------------------------------------
team_codes <- read_excel("data/raw/Cleaned_sheet_5.xlsx", sheet = 1) |>
  select(start = 1, semester = 2, primary = 3, end = 4, group_team = 9) |>
  mutate(semester = sub("Fall(\\d)", "Fall \\1", gsub("\\s+", "", semester))) |>
  group_by(start, end, semester, group_team) |>
  summarise(primary_code = as.integer(names(which.max(rev(table(primary))))),
            n_codes = n_distinct(primary), .groups = "drop")

nrow(team_codes)                                 # Expected: 130
filter(team_codes, n_codes > 1)                  # sessions with conflicting codes (flagged)

long <- left_join(long, select(team_codes, -n_codes), by = c("start", "end"))


# -----------------------------------------------------------------------------
# 3.3  Record-level corrections (see decision log)
#      row 135 : filed under group O; students belong to group B2
#      row 3   : filed under B2; students belong to group B
#      row 149 : module typed as 26; sequence shows module 36
# -----------------------------------------------------------------------------
long <- long |>
  mutate(group_team = case_when(excel_row == 135 ~ "B2",
                                excel_row == 3   ~ "B",
                                TRUE             ~ group_team))


# -----------------------------------------------------------------------------
# 3.4  Remove the repeated record
#      Row 76 repeats a session already entered by the same observer; it has
#      no match in the team sheet.
# -----------------------------------------------------------------------------
filter(long, is.na(group_team)) |> distinct(excel_row)     # Expected: 76
long <- filter(long, excel_row != 76)
nrow(long)                                       # Expected: 497


# -----------------------------------------------------------------------------
# 3.5  Remove absent students
#      Observers marked absence in the initials field ("absent", "not present").
# -----------------------------------------------------------------------------
absent <- grepl("absent|not present", long$initials, ignore.case = TRUE)
sum(absent)                                      # Expected: 12
long <- long[!absent, ]
nrow(long)                                       # Expected: 485


# -----------------------------------------------------------------------------
# 3.6  Module number and meeting length
#      module_num : number after "Module"; a bare number is taken as is
#      length_min : whole numbers are minutes; fractions are Excel times
#                   (typed mm:ss read as hh:mm), so x 24 gives minutes
# -----------------------------------------------------------------------------
module_number <- function(x) {
  m <- regmatches(x, regexpr("[Mm]odule\\s*[0-9]+", x))
  out <- rep(NA_real_, length(x))
  has <- grepl("[Mm]odule\\s*[0-9]+", x)
  out[has] <- as.numeric(gsub("\\D", "", m))
  bare <- !has & grepl("^\\s*[0-9]+\\s*$", x)
  out[bare] <- as.numeric(x[bare])
  out
}

long <- long |>
  mutate(module_num = module_number(module),
         module_num = if_else(excel_row == 149, 36, module_num),
         length_min = case_when(
           !is.na(length_raw) & length_raw == round(length_raw) ~ length_raw,
           !is.na(length_raw) ~ length_raw * 24,
           grepl("[0-9]", length_txt) ~ as.numeric(gsub("[^0-9.]", "", length_txt)),
           TRUE ~ NA_real_))

summary(distinct(long, excel_row, length_min)$length_min)


# -----------------------------------------------------------------------------
# 3.7  Observer codes and student IDs (from the private lookup files)
#      initials_base : notes in brackets, periods and trailing words removed
#      student_id    : group + harmonized initials
# -----------------------------------------------------------------------------
long <- long |>
  mutate(observer_raw  = tolower(sub("\\s.*$", "", trimws(observer))),
         initials_base = sub("\\s.*$", "",
                             trimws(gsub("\\.", "", gsub("\\([^)]*\\)", "", initials))))) |>
  left_join(observer_key, by = "observer_raw") |>
  left_join(initials_key, by = c("group_team", "initials_base" = "initials_raw")) |>
  mutate(initials_clean = coalesce(initials_clean, initials_base),
         student_id     = paste(group_team, initials_clean, sep = "_"))

sum(is.na(long$observer_code))                   # Expected: 0
count(long, observer_code)


# -----------------------------------------------------------------------------
# 3.8  Rating type: primary vs. reliability
#      Default: the team sheet's primary code (1 = primary); where student rows in one
#      session disagree, the majority code is used (ties go to primary).
#      Group H2: the observer who rated all 15 H2 sessions (Obs7) is primary;
#      the other H2 observers' ratings are reliability ratings.
# -----------------------------------------------------------------------------
long <- long |>
  mutate(rating_type = case_when(
    group_team == "H2" & observer_code == "Obs7" ~ "primary",
    group_team == "H2"                           ~ "reliability",
    primary_code == 1                            ~ "primary",
    TRUE                                         ~ "reliability"))

distinct(long, excel_row, rating_type) |> count(rating_type)   # Expected: 105 / 25


# -----------------------------------------------------------------------------
# 3.9  Primary analysis sample
# -----------------------------------------------------------------------------
primary <- filter(long, rating_type == "primary", n_items > 0)
c(ratings  = nrow(primary),                      # Expected: 383
  students = n_distinct(primary$student_id),     # Expected: 36
  sessions = n_distinct(primary$excel_row),      # Expected: 105
  groups   = n_distinct(primary$group_team))     # Expected: 9


# -----------------------------------------------------------------------------
# 3.10 Save (identifiers dropped: raw initials and observer names)
# -----------------------------------------------------------------------------
clean <- long |>
  select(excel_row, group_team, semester, student_id, student_num, observer_code,
         rating_type, zoom_date, module_num, length_min, n_items,
         all_of(s2$q_items), all_of(s2$g_items))

saveRDS(c(list(clean = clean), s2[c("q_items", "g_items", "q_labels", "g_labels")]),
        "data/clean/step03_clean.rds")
