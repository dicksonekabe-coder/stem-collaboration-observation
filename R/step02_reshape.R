# =============================================================================
# STEM Collaboration Project
# STEP 2: Reshape sessions (wide) into one row per student rating (long)
# -----------------------------------------------------------------------------
# Rationale: Each Qualtrics record is one Zoom session holding up to five
# students side by side. Factor analysis needs one row per student per
# session, so the five student blocks are stacked. Qualtrics stores Student1's
# ratings last (columns 81-93); the block map below pairs each set of
# initials with the correct ratings.
#
# Expected results:
#   2.4  655 student slots from 131 rated sessions
#   2.5  slots: no initials/no ratings 151, no initials/ratings 3,
#        initials/no ratings 19, initials/ratings 482
#   2.6  501 slots kept (431 complete, 51 partial, 19 blank)
# =============================================================================


# -----------------------------------------------------------------------------
# 2.1  Packages and file
# -----------------------------------------------------------------------------
library(readxl)
library(dplyr)
library(tidyr)

raw_file <- "data/raw/STEM-collaborative-zoom-observation_February_16_2026_111.xlsx"
raw <- read_excel(raw_file, sheet = 1, guess_max = 10000)


# -----------------------------------------------------------------------------
# 2.2  Item names
#      q1-q13 = student items, g1-g13 = group items, in questionnaire order.
# -----------------------------------------------------------------------------
q_items <- paste0("q", 1:13)
g_items <- paste0("g", 1:13)

q_labels <- c("Clearly prepared in advance", "Engagement/participation",
              "Leading discussion of questions", "Taught/tutored others",
              "Superficial responses", "Bossiness/overbearing",
              "Arrogance or perceived superiority", "Expressed doubt/uncertainty",
              "Admit fault/ignorance over content", "Ego defensive",
              "Give up when challenged", "Persist when challenged",
              "Positive social interactions")
g_labels <- c("Collaborative teamwork", "Peer-to-peer questioning",
              "Supportive of others' efforts", "Evidence of risk taking",
              "Achieved consensus", "Efforts toward promoting equity",
              "Interpersonal challenges", "Bullying or othering",
              "Disagreements resolved amicably", "Disagreements resolved negatively",
              "Reference made to lecture period", "Reference made to class materials",
              "Reference made to non-class material")


# -----------------------------------------------------------------------------
# 2.3  Session-level fields
#      excel_row       : row number as seen in Excel (header = row 1)
#      zoom_date       : Excel dates may arrive as dates or as day counts
#      length_raw      : meeting length re-read as numbers (Excel stores a
#                        typed "16:24" as a fraction of a day)
#      length_txt      : the same column as text, to catch entries like "12 mins"
# -----------------------------------------------------------------------------
to_date <- function(x) {
  if (inherits(x, c("POSIXct", "Date"))) return(as.Date(x))
  as.Date(suppressWarnings(as.numeric(x)), origin = "1899-12-30")
}

length_raw <- suppressWarnings(
  read_excel(raw_file, sheet = 1, range = cell_cols(23), col_types = "numeric")[[1]])
length_txt <- read_excel(raw_file, sheet = 1, range = cell_cols(23), col_types = "text")[[1]]
length(length_raw) <- nrow(raw)   # pad trailing empty rows so lengths match
length(length_txt) <- nrow(raw)

sessions <- tibble(
  excel_row  = seq_len(nrow(raw)) + 1,
  start      = raw[[1]],
  end        = raw[[2]],
  observer   = raw[[18]],
  group_raw  = raw[[20]],
  zoom_date  = to_date(raw[[21]]),
  module     = as.character(raw[[22]]),
  length_raw = length_raw,
  length_txt = length_txt
)

# Group ratings (one set per session)
group_ratings <- raw[, 94:106]
names(group_ratings) <- g_items
sessions <- bind_cols(sessions, mutate(group_ratings, across(everything(), as.numeric)))

# Rated sessions: any individual or group rating present
sessions$n_rated <- rowSums(!is.na(raw[, 29:106]))
sessions <- filter(sessions, n_rated > 0)
nrow(sessions)                                   # Expected: 131


# -----------------------------------------------------------------------------
# 2.4  Stack the five student blocks
#      initials columns 24-28 = Student1-5
#      rating blocks: Student1 81-93, Student2 29-41, Student3 42-54,
#                     Student4 55-67, Student5 68-80
# -----------------------------------------------------------------------------
block_start <- c(`1` = 81, `2` = 29, `3` = 42, `4` = 55, `5` = 68)
rated_rows  <- sessions$excel_row - 1             # positions in `raw`

long <- bind_rows(lapply(1:5, function(k) {
  cols <- block_start[[as.character(k)]] + 0:12
  ratings <- raw[rated_rows, cols]
  names(ratings) <- q_items
  tibble(excel_row   = sessions$excel_row,
         student_num = k,
         initials    = as.character(raw[[23 + k]][rated_rows])) |>
    bind_cols(mutate(ratings, across(everything(), as.numeric)))
}))

nrow(long)                                       # Expected: 655


# -----------------------------------------------------------------------------
# 2.5  Which slots hold a student?
#      A slot is a student only if initials were entered. The 3 slots with
#      ratings but no initials are stray entries and are dropped.
# -----------------------------------------------------------------------------
long <- long |>
  mutate(has_initials = !is.na(initials) & trimws(initials) != "",
         n_items      = rowSums(!is.na(across(all_of(q_items)))),
         has_ratings  = n_items > 0)

count(long, has_initials, has_ratings)


# -----------------------------------------------------------------------------
# 2.6  Keep slots with initials and attach session fields
# -----------------------------------------------------------------------------
long <- long |>
  filter(has_initials) |>
  select(-has_initials, -has_ratings) |>
  left_join(select(sessions, -n_rated), by = "excel_row") |>
  arrange(excel_row, student_num)

nrow(long)                                       # Expected: 501
count(long, status = case_when(n_items == 13 ~ "complete",
                               n_items > 0   ~ "partial",
                               TRUE          ~ "blank"))


# -----------------------------------------------------------------------------
# 2.7  Save
# -----------------------------------------------------------------------------
dir.create("data/clean", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(long = long, q_items = q_items, g_items = g_items,
             q_labels = q_labels, g_labels = g_labels),
        "data/clean/step02_long.rds")
