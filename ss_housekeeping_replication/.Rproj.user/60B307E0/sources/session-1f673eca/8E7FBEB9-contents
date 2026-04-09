# ==============================================================================
# 03_ash_analysis.R
#
# Purpose: Produce ASH-adjusted (Adaptive SHrinkage) versions of the main
#          AMCE figures for the appendix. Implements the correction for 
#          multiple testing proposed by Liu & Shiraito (2023).
#
# Input:  data/processed/cleaned_data.csv
# Output: output/figures/ (4 ASH-adjusted .pdf figure files)
#
# Figures produced (appendix):
#   - hnew1_perception_ash.pdf           (ASH-adjusted perception AMCEs)
#   - hnew1_consequence_ash.pdf          (ASH-adjusted social consequence AMCEs)
#   - Hrep3_ash.pdf                      (ASH-adjusted responsibility AMCEs)
#   - responsibility_interacted_ash.pdf  (ASH-adjusted re-engineered responsibility)
#
# Notes: Uses cregg::cj() rather than cjoint::amce() because cregg returns
#        tidy data frames amenable to post-hoc ASH adjustment.
# ==============================================================================

source(here::here("code", "00_setup.R"))

fig_dir <- here("output", "figures")

# ==============================================================================
# SECTION 1: Data preparation (identical to 02_main_analysis.R)
# ==============================================================================

df <- read_csv(here("data", "processed", "cleaned_data.csv"))

make_task_block <- function(t) {
  df %>%
    transmute(
      response_id, respondent_sex, task = t,
      outcome_clutter        = .data[[paste0("outcome_clutter", t)]],
      outcome_social         = .data[[paste0("outcome_social", t)]],
      outcome_responsibility = .data[[paste0("outcome_responsibility", t)]],
      race       = .data[[paste0("race_", t)]],
      gender     = .data[[paste0("gender_", t)]],
      which_room = .data[[paste0("which_room_", t)]],
      SES        = .data[[paste0("SES_", t)]],
      room_state = .data[[paste0("messiness_", t)]],
      source     = .data[[paste0("source_", t)]],
      occupants_employ = .data[[paste0("occupants_employment_value_", t)]],
      spouse_employ    = .data[[paste0("occupants_spouse_employment_value_", t)]]
    )
}
long <- bind_rows(lapply(1:5, make_task_block))
long <- long %>%
  mutate(across(c(race, gender, which_room, SES, room_state, source,
                  occupants_employ, spouse_employ), ~ factor(.x)),
         respondent_sex = factor(respondent_sex))

# Recode outcomes to numeric
long$outcome_social_f <- fct_relevel(as.factor(long$outcome_social),
  "Makes the visitor's opinion much more negative",
  "Makes the visitor's opinion somewhat more negative",
  "Doesn't change the visitor's opinion",
  "Makes the visitor's opinion somewhat more positive",
  "Makes the visitor's opinion much more positive")
long$outcome_social_n <- as.numeric(long$outcome_social_f)

long$outcome_responsibility_f <- fct_relevel(as.factor(long$outcome_responsibility),
  "The pictured person's spouse", "Mostly the pictured person's spouse",
  "Equal responsibility", "Mostly the pictured person", "The pictured person")
long$outcome_responsibility_n <- as.numeric(long$outcome_responsibility_f)

# Gendered employment variables
long$woman_employ <- long$occupants_employ
long$woman_employ[long$gender == "man"] <- long$spouse_employ[long$gender == "man"]
long$man_employ <- long$occupants_employ
long$man_employ[long$gender == "woman"] <- long$spouse_employ[long$gender == "woman"]

levels(long$occupants_employ) <- c("home", "unemployed", "full time")
# IMPORTANT: spouse_employ must have DISTINCT labels from occupants_employ
# because cregg pools all factor levels and fails on duplicates.
levels(long$spouse_employ)    <- c("home.", "unemployd", "fulltime")
# Distinct labels for man/woman to avoid same issue
levels(long$man_employ)       <- c("home", "unemployed", "full time")
levels(long$woman_employ)     <- c("home.", "unemployd", "fulltime")

# Re-engineered outcome
long$outcome_woman_responsibility <- long$outcome_responsibility_n
long$outcome_woman_responsibility[long$gender == "man"] <-
  6 - long$outcome_woman_responsibility[long$gender == "man"]

# ==============================================================================
# SECTION 2: ASH helper functions
# ==============================================================================

# Apply ASH adjustment to cregg AMCE estimates.
# Shrinks estimates toward zero in proportion to their uncertainty,
# addressing multiple comparisons across many conjoint attributes.
apply_ash_to_estimates <- function(estimates_df) {
  ref_rows <- estimates_df$estimate == 0 & is.na(estimates_df$std.error)
  ref_df     <- estimates_df[ref_rows, ]
  non_ref_df <- estimates_df[!ref_rows, ]

  if (nrow(non_ref_df) > 0) {
    ash_result <- ashr::ash(
      betahat = non_ref_df$estimate,
      sebetahat = non_ref_df$std.error,
      mixcompdist = "normal"
    )
    non_ref_df$estimate  <- ash_result$result$PosteriorMean
    non_ref_df$std.error <- ash_result$result$PosteriorSD
    non_ref_df$lower     <- non_ref_df$estimate - 1.96 * non_ref_df$std.error
    non_ref_df$upper     <- non_ref_df$estimate + 1.96 * non_ref_df$std.error
    non_ref_df$z         <- non_ref_df$estimate / non_ref_df$std.error
    non_ref_df$p         <- 2 * pnorm(-abs(non_ref_df$z))
  }
  estimates_df[!ref_rows, ] <- non_ref_df
  return(estimates_df)
}

# Remove room_state from cregg output for plotting
filter_for_plot <- function(est_df) {
  est_df %>% filter(!grepl("^room_state", feature))
}

# ==============================================================================
# SECTION 3: ASH-adjusted AMCE figures
# ==============================================================================

# --- Perceived messiness (ASH) ---
mod_ash <- cregg::cj(long,
  outcome_clutter ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ,
  id = ~response_id, estimate = "amce")
mod_ash <- apply_ash_to_estimates(mod_ash)

pdf(file.path(fig_dir, "figA11_perception_ash.pdf"), width = 10, height = 6)
print(plot(filter_for_plot(mod_ash)) +
  ggtitle("Perceived Messiness (ASH-adjusted AMCE)") +
  xlab("Change in Messiness Rating"))
dev.off()

# --- Social consequences (ASH) ---
mod_ash <- cregg::cj(long,
  outcome_social_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ,
  id = ~response_id, estimate = "amce")
mod_ash <- apply_ash_to_estimates(mod_ash)

pdf(file.path(fig_dir, "figA12_social_consequence_ash.pdf"), width = 10, height = 6)
print(plot(filter_for_plot(mod_ash)) +
  ggtitle("Social Consequences (ASH-adjusted AMCE)") +
  xlab("Change in Visitor Perception"))
dev.off()

# --- Responsibility attribution (ASH) ---
mod_ash <- cregg::cj(long,
  outcome_responsibility_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ,
  id = ~response_id, estimate = "amce")
mod_ash <- apply_ash_to_estimates(mod_ash)

pdf(file.path(fig_dir, "figA13_responsibility_ash.pdf"), width = 10, height = 6)
print(plot(filter_for_plot(mod_ash)) +
  ggtitle("Responsibility (ASH-adjusted AMCE)"))
dev.off()

# --- Re-engineered responsibility with employment interaction (ASH) ---
# Relevel so "unemployed" is the reference category for both main effects
long$man_employ   <- fct_relevel(long$man_employ, "unemployed")
long$woman_employ <- fct_relevel(long$woman_employ, "unemployd")

# Create interaction term for the employment cross
long$employ_interact <- interaction(long$woman_employ, long$man_employ, sep = "_")
long$employ_interact <- fct_relevel(long$employ_interact,
  "unemployd_unemployed", "fulltime_full time",
  "home._full time", "fulltime_home", "home._home")

mod_ash <- cregg::cj(long,
  outcome_woman_responsibility ~ race + gender + which_room + SES + room_state +
    source + man_employ + woman_employ + employ_interact,
  id = ~response_id, estimate = "amce")
mod_ash <- apply_ash_to_estimates(mod_ash)
# Filter only rows with NA p-values (reference categories);
# keep room_state visible to match paper Figure 21
mod_ash_plot <- mod_ash %>%
  filter(!is.na(p))

pdf(file.path(fig_dir, "figA14_responsibility_interacted_ash.pdf"), width = 10, height = 6)
print(plot(mod_ash_plot) + ggtitle("Woman's Responsibility (ASH-adjusted)"))
dev.off()

message("03_ash_analysis.R complete. ASH-adjusted figures saved to output/figures/")
