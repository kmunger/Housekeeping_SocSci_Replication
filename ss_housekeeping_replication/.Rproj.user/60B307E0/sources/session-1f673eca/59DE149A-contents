# ==============================================================================
# 01_data_cleaning.R
#
# Purpose: Clean raw Qualtrics data and decode experimental conditions from 
#          image URLs. Produces the analysis-ready dataset.
#
# Input:  data/raw/full_uncleaned.csv
# Output: data/processed/cleaned_data.csv
#
# Notes:  
#   - Removes Qualtrics metadata rows
#   - Applies two pre-registered attention checks
#   - Removes incomplete responses
#   - Decodes occupant (race, gender) and room (type, SES, messiness, source) 
#     attributes from Qualtrics image URLs
#   - Final N = 2,994 respondents
# ==============================================================================

source(here::here("code", "00_setup.R"))

# --- 1. Load raw data ---------------------------------------------------------

full_sample <- read_csv(here("data", "raw", "full_uncleaned.csv")) %>%
  janitor::clean_names()

# Remove first two rows of Qualtrics metadata
full_sample <- full_sample[3:nrow(full_sample), ]
message("After removing metadata: N = ", nrow(full_sample))

# --- 2. Apply exclusion criteria -----------------------------------------------

# Keep only anonymous (non-preview) responses
full_sample <- filter(full_sample, distribution_channel == "anonymous")
message("After anonymous filter: N = ", nrow(full_sample))

# Attention check 1: correct answer is "I have a question"
full_sample <- filter(full_sample, attention1 == "I have a question")
message("After attention check 1: N = ", nrow(full_sample))

# Attention check 2: correct answer is "Climate Change"
full_sample <- filter(full_sample, attention2 == "Climate Change")
message("After attention check 2: N = ", nrow(full_sample))

# Keep only completed surveys
full_sample <- filter(full_sample, finished == "True")
message("After completion filter: N = ", nrow(full_sample))

# Convert duration to numeric
full_sample$Duration <- as.numeric(full_sample$duration_in_seconds)

# --- 3. Rename outcome variables -----------------------------------------------

full_sample <- rename(full_sample,
  outcome_clutter1        = x1_messiness_6,
  outcome_clutter2        = x2_messiness_6,
  outcome_clutter3        = x3_messiness_6,
  outcome_clutter4        = x4_messiness_6,
  outcome_clutter5        = x5_messiness_6,
  outcome_social1         = x1_social,
  outcome_social2         = x2_social,
  outcome_social3         = x3_social,
  outcome_social4         = x4_social,
  outcome_social5         = x5_social,
  outcome_responsibility1 = x1_responsibility,
  outcome_responsibility2 = x2_responsibility,
  outcome_responsibility3 = x3_responsibility,
  outcome_responsibility4 = x4_responsibility,
  outcome_responsibility5 = x5_responsibility
)

# --- 4. Decode experimental conditions from Qualtrics image URLs ---------------

# Helper: normalize URL strings for matching
norm_url <- function(x) tolower(trimws(as.character(x)))

# 4A. Occupant lookup: maps each occupant image URL to race and gender
occupant_lookup <- tribble(
  ~race,      ~gender, ~url,
  "black",    "woman", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_Nt5hXf5Fl8JB3jm",
  "black",    "woman", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_VAPJgatJ3B9TuRR",
  "black",    "man",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_hAGiTxwtRhioEeO",
  "black",    "man",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_FYA33uBoiFEOYa4",
  "white",    "woman", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_4P6SMXMUHg9ocJt",
  "white",    "woman", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_UKxu4749vHjcqJT",
  "white",    "man",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_2w8Iw3Kznj4J5VN",
  "white",    "man",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_mNlVVZQtyb1SUsH",
  "hispanic", "woman", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_u2IqXl3uV6PARr4",
  "hispanic", "woman", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_vlYn3oidBHK81yX",
  "hispanic", "man",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_2eaXneOszl0cdsk",
  "hispanic", "man",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_VpOP9LWxoZwhJWL"
) %>% mutate(url = norm_url(url))

# 4B. Room lookup: maps each room image URL to room type, SES, messiness, source
room_lookup <- tribble(
  ~which_room, ~SES,  ~messiness, ~source, ~url,
  "living", "low",  "tidy",  "none",  "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_ZGxg1zy1eqbjk8R",
  "living", "low",  "mess",  "kid",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_NQ29vPmtodcib04",
  "living", "low",  "mess",  "adult", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_o5OgwykO7XeUGE6",
  "living", "high", "mess",  "kid",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_oqFCMaS8SuLpTSL",
  "living", "high", "tidy",  "none",  "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_SHrpEx6CQOwURZu",
  "living", "high", "mess",  "adult", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_scCdTeKFivWmHw5",
  "kitchen","low",  "tidy",  "none",  "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_xrFkR7LMVsjGBnN",
  "kitchen","low",  "mess",  "kid",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_VX7qSgo6PXLDXHY",
  "kitchen","low",  "mess",  "adult", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_3IyQMtXbA6n5gXL",
  "kitchen","high", "tidy",  "none",  "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_GihcXeG0loWuZGm",
  "kitchen","high", "mess",  "kid",   "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_iByya6R3KQRd0Aq",
  "kitchen","high", "mess",  "adult", "https://eui.eu.qualtrics.com/ControlPanel/Graphic.php?IM=IM_6NFNhXO6eCAgr7R"
) %>% mutate(url = norm_url(url))

# 4C. Decode occupant URLs → race_1..5, gender_1..5
occ_cols <- paste0("occupants_value_", 1:5)

occ_long <- full_sample %>%
  select(all_of(occ_cols)) %>%
  mutate(row_id = row_number()) %>%
  pivot_longer(cols = all_of(occ_cols), names_to = "slot", values_to = "url") %>%
  mutate(url = norm_url(url)) %>%
  left_join(occupant_lookup, by = "url") %>%
  mutate(task = as.integer(sub("^.*_(\\d+)$", "\\1", slot))) %>%
  select(row_id, task, race, gender)

occ_wide <- occ_long %>%
  pivot_wider(names_from = task, values_from = c(race, gender), names_sep = "_")

# 4D. Decode room URLs → which_room_1..5, SES_1..5, messiness_1..5, source_1..5
room_cols <- paste0("rooms_value_", 1:5)

room_long <- full_sample %>%
  select(all_of(room_cols)) %>%
  mutate(row_id = row_number()) %>%
  pivot_longer(cols = all_of(room_cols), names_to = "slot", values_to = "url") %>%
  mutate(url = norm_url(url)) %>%
  left_join(room_lookup, by = "url") %>%
  mutate(task = as.integer(sub("^.*_(\\d+)$", "\\1", slot))) %>%
  select(row_id, task, which_room, SES, messiness, source)

room_wide <- room_long %>%
  pivot_wider(names_from = task,
              values_from = c(which_room, SES, messiness, source), names_sep = "_")

# 4E. Merge decoded attributes back to main data
dat_decoded <- full_sample %>%
  mutate(row_id = row_number()) %>%
  left_join(occ_wide, by = "row_id") %>%
  left_join(room_wide, by = "row_id") %>%
  select(-row_id)

# --- 5. QA: check for unmatched URLs ------------------------------------------

missing_occ <- setdiff(
  unique(norm_url(unlist(dat_decoded[occ_cols]))),
  occupant_lookup$url
)
missing_room <- setdiff(
  unique(norm_url(unlist(dat_decoded[room_cols]))),
  room_lookup$url
)
message("Unmatched occupant URLs: ", length(na.omit(missing_occ)))
message("Unmatched room URLs: ",     length(na.omit(missing_room)))

# --- 6. Final variable coding and filtering -----------------------------------

# Rename respondent sex variable
dat_decoded$respondent_sex <- dat_decoded$q11

# Remove rows with missing outcomes
dat_decoded <- filter(dat_decoded, !is.na(outcome_clutter1))
dat_decoded <- filter(dat_decoded, !is.na(outcome_responsibility1))

message("Final N (respondents): ", nrow(dat_decoded))

# --- 7. Save cleaned data -----------------------------------------------------

write_csv(dat_decoded, here("data", "processed", "cleaned_data.csv"))
message("Saved: data/processed/cleaned_data.csv")
