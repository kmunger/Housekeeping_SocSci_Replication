# ==============================================================================
# 02_main_analysis.R
#
# Purpose: Produce all main figures for the paper and appendix.
#          Estimates AMCEs using the cjoint package and marginal means 
#          using the cregg package.
#
# Input:  data/processed/cleaned_data.csv
# Output: output/figures/ (all .pdf figure files)
#
# Figures produced (body):
#   - outcome_clutter_density.pdf      (Fig 2: descriptive density)
#   - hnew1_perception.pdf             (Fig 3: AMCE perceived messiness)
#   - hnew1_consequence.pdf            (Fig 4: AMCE social consequences)
#   - Hrep3_responsibility.pdf         (Fig 5: AMCE responsibility)
#   - hnew10_responsibility.pdf        (Fig 6: re-engineered responsibility DV)
#   - responsibility_marginal_means.pdf (Fig 7: marginal means by resp. gender)
#
# Figures produced (appendix):
#   - clutter_marginal_means.pdf        (marginal means for messiness)
#   - social_marginal_means.pdf         (marginal means for social consequences)
#   - hnew6_perception.pdf              (gender × race interaction)
#   - hnew7_perception.pdf              (gender × room type interaction)
#   - hnew8_perception.pdf              (gender × SES interaction)
#   - hnew6_consequence.pdf             (gender × race interaction)
#   - hnew7_consequence.pdf             (gender × room type interaction)
#   - hnew8_consequence.pdf             (gender × SES interaction)
#   - hnew9_consequence.pdf             (gender × source interaction)
# ==============================================================================

source(here::here("code", "00_setup.R"))

fig_dir <- here("output", "figures")

# ==============================================================================
# SECTION 1: Data preparation (wide → long, recode outcomes)
# ==============================================================================

df <- read_csv(here("data", "processed", "cleaned_data.csv"))

# Reshape from wide (5 tasks per respondent) to long (one row per vignette)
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

# Convert attributes to factors
long <- long %>%
  mutate(
    across(c(race, gender, which_room, SES, room_state, source,
             occupants_employ, spouse_employ), ~ factor(.x)),
    respondent_sex = factor(respondent_sex)
  )

# Recode social consequences: ordered factor → numeric (1-5)
long$outcome_social_f <- fct_relevel(
  as.factor(long$outcome_social),
  "Makes the visitor's opinion much more negative",
  "Makes the visitor's opinion somewhat more negative",
  "Doesn't change the visitor's opinion",
  "Makes the visitor's opinion somewhat more positive",
  "Makes the visitor's opinion much more positive"
)
long$outcome_social_n <- as.numeric(long$outcome_social_f)

# Recode responsibility: ordered factor → numeric (1-5)
long$outcome_responsibility_f <- fct_relevel(
  as.factor(long$outcome_responsibility),
  "The pictured person's spouse",
  "Mostly the pictured person's spouse",
  "Equal responsibility",
  "Mostly the pictured person",
  "The pictured person"
)
long$outcome_responsibility_n <- as.numeric(long$outcome_responsibility_f)

# Create gendered employment variables (for the re-engineered responsibility DV)
# These recode occupant/spouse employment into woman's and man's employment,
# regardless of which person is pictured.
long$woman_employ <- long$occupants_employ
long$woman_employ[long$gender == "man"] <- long$spouse_employ[long$gender == "man"]

long$man_employ <- long$occupants_employ
long$man_employ[long$gender == "woman"] <- long$spouse_employ[long$gender == "woman"]

# Label employment factor levels
levels(long$occupants_employ) <- c("home", "unemployed", "full time")
levels(long$spouse_employ)    <- c("home.", "unemployd", "fulltime")
# IMPORTANT: man_employ and woman_employ must have DISTINCT level labels because
# cregg::mm() pools all factor levels across variables and fails on duplicates.
# We use a trailing period for woman_employ to keep labels readable but unique.
levels(long$man_employ)       <- c("home", "unemployed", "full time")
levels(long$woman_employ)     <- c("home.", "unemployd", "fulltime")

# Re-engineered outcome: responsibility assigned to the woman (1-5 scale)
# For male occupants, reverse the scale so higher = more woman responsibility
long$outcome_woman_responsibility <- long$outcome_responsibility_n
long$outcome_woman_responsibility[long$gender == "man"] <-
  6 - long$outcome_woman_responsibility[long$gender == "man"]

# Helper: remove room_state and the "none" source level from cjoint AMCE output
# for plotting. room_state has an enormous effect (~70 points) that compresses all 
# other estimates. The "none" source level (= tidy rooms with no mess source) has 
# a similarly large effect for the same reason. Both remain in the regression model.
filter_plot_data <- function(amce_result) {
  result <- amce_result
  result$estimates$roomstate <- NULL
  result$attributes$roomstate <- NULL
  result$baselines$roomstate <- NULL
  # Remove "none" level from source/Mess Source estimates
  for (key in names(result$estimates)) {
    if ("none" %in% rownames(result$estimates[[key]])) {
      result$estimates[[key]] <- result$estimates[[key]][
        rownames(result$estimates[[key]]) != "none", , drop = FALSE]
    }
  }
  return(result)
}

# ==============================================================================
# SECTION 2: Descriptive figure — density of perceived messiness (Fig 2)
# ==============================================================================

dist_data <- long %>%
  filter(
    (room_state == "mess" & source %in% c("kid", "adult")) |
    (room_state == "tidy" & source == "none")
  ) %>%
  mutate(
    treatment = case_when(
      room_state == "mess" & source == "kid"   ~ "Messy (Kid-caused)",
      room_state == "mess" & source == "adult" ~ "Messy (Adult-caused)",
      room_state == "tidy" & source == "none"  ~ "Tidy"
    ),
    treatment = factor(treatment,
      levels = c("Tidy", "Messy (Kid-caused)", "Messy (Adult-caused)"))
  )

treatment_summary <- dist_data %>%
  group_by(treatment) %>%
  summarise(mean = mean(outcome_clutter, na.rm = TRUE), .groups = "drop")

pdf(file.path(fig_dir, "fig02_messiness_density.pdf"), width = 10, height = 6)
ggplot(dist_data, aes(x = outcome_clutter, fill = treatment)) +
  geom_density(alpha = 0.5) +
  geom_vline(data = treatment_summary,
             aes(xintercept = mean, color = treatment),
             linetype = "dashed", linewidth = 1) +
  labs(title = "Density Distribution of Perceived Messiness",
       subtitle = "Dashed lines indicate mean values",
       x = "Perceived Messiness (0-100)", y = "Density",
       fill = "Condition", color = "Condition") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))
dev.off()

# ==============================================================================
# SECTION 3: Main AMCE figures — perceived messiness (Figs 3 + appendix)
# ==============================================================================

# Fig 3: Main effects on perceived messiness
mod_clutter <- cjoint::amce(
  data = long,
  formula = outcome_clutter ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ,
  respondent.id = "response_id"
)
pdf(file.path(fig_dir, "fig03_perception_amce.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_clutter),
     main = "How Messy is this Room? (0=min, 100=max)",
     text.size = 12, xlab = "Change in Messiness", label.baseline = FALSE)
dev.off()

# Appendix: Gender × race interaction on perceived messiness
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_clutter ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + race * gender,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA04_perception_gender_race.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "How Messy is this Room? (0=min, 100=max)",
     text.size = 12, xlab = "Change in Messiness", label.baseline = FALSE)
dev.off()

# Appendix: Gender × room type interaction on perceived messiness
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_clutter ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + which_room * gender,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA05_perception_gender_room.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "How Messy is this Room? (0=min, 100=max)",
     text.size = 12, xlab = "Change in Messiness", label.baseline = FALSE)
dev.off()

# Appendix: Gender × SES interaction on perceived messiness
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_clutter ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + SES * gender,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA06_perception_gender_ses.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "How Messy is this Room? (0=min, 100=max)",
     text.size = 12, xlab = "Change in Messiness", label.baseline = FALSE)
dev.off()

# ==============================================================================
# SECTION 4: Main AMCE figures — social consequences (Figs 4 + appendix)
# ==============================================================================

# Fig 4: Main effects on social consequences
mod_social <- cjoint::amce(
  data = long,
  formula = outcome_social_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ,
  respondent.id = "response_id"
)
pdf(file.path(fig_dir, "fig04_social_consequence_amce.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_social),
     main = "Social Consequences With Visitor (Higher = Raise Visitor's Perceptions)",
     text.size = 12, xlab = "Change in Visitor Perception", label.baseline = FALSE)
dev.off()

# Appendix: Gender × race interaction on social consequences
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_social_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + gender * race,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA07_social_gender_race.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "Social Consequences With Visitor (Higher = Raise Visitor's Perceptions)",
     text.size = 12, xlab = "Change in Visitor Perception", label.baseline = FALSE)
dev.off()

# Appendix: Gender × room type interaction on social consequences
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_social_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + gender * which_room,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA08_social_gender_room.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "Social Consequences With Visitor (Higher = Raise Visitor's Perceptions)",
     text.size = 12, xlab = "Change in Visitor Perception", label.baseline = FALSE)
dev.off()

# Appendix: Gender × SES interaction on social consequences
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_social_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + SES * gender,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA09_social_gender_ses.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "Social Consequences With Visitor (Higher = Raise Visitor's Perceptions)",
     text.size = 12, xlab = "Change in Visitor Perception", label.baseline = FALSE)
dev.off()

# Appendix: Gender × source interaction on social consequences
mod_tmp <- cjoint::amce(data = long,
  formula = outcome_social_n ~ race + gender + which_room + SES + room_state +
    source + occupants_employ + spouse_employ + source * gender,
  respondent.id = "response_id")
pdf(file.path(fig_dir, "figA10_social_gender_source.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_tmp),
     main = "Social Consequences With Visitor (Higher = Raise Visitor's Perceptions)",
     text.size = 12, xlab = "Change in Visitor Perception", label.baseline = FALSE)
dev.off()

# ==============================================================================
# SECTION 5: Main AMCE figures — responsibility (Figs 5-6)
# ==============================================================================

# Fig 5: Main effects on responsibility attribution
mod_responsibility <- cjoint::amce(
  data = long,
  formula = outcome_responsibility_n ~ race + gender + which_room + SES +
    room_state + source + occupants_employ + spouse_employ,
  respondent.id = "response_id"
)
pdf(file.path(fig_dir, "fig05_responsibility_amce.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_responsibility),
     main = "Distribution of Responsibility (Higher=Occupant, Lower=Spouse)",
     text.size = 12, xlab = "Distribution of Responsibility", label.baseline = FALSE)
dev.off()

# Fig 6: Re-engineered responsibility DV (woman's responsibility, with
#         man × woman employment interaction)
# Relevel so "unemployed" is the reference category for both
long$man_employ   <- fct_relevel(long$man_employ, "unemployed")
long$woman_employ <- fct_relevel(long$woman_employ, "unemployd")

mod_responsibility <- cjoint::amce(
  data = long,
  formula = outcome_woman_responsibility ~ race + gender + which_room + SES + room_state +
    source + man_employ * woman_employ,
  respondent.id = "response_id"
)
pdf(file.path(fig_dir, "fig06_responsibility_reengineered.pdf"), width = 8, height = 4)
plot(filter_plot_data(mod_responsibility),
     main = "Distribution of Responsibility (Higher=Woman, Lower=Man)",
     text.size = 12, xlab = "Distribution of Responsibility", label.baseline = FALSE)
dev.off()

# ==============================================================================
# SECTION 6: Marginal means analysis (Figs 7 + appendix)
#
# Marginal means are appropriate for descriptive comparisons across respondent
# characteristics, unlike AMCEs which are causal estimands (Leeper et al. 2020).
# ==============================================================================

# Subset: remove "Prefer not to say" respondents (N drops from 2994 to 2982)
long_binary <- long %>%
  filter(respondent_sex != "Prefer not to say") %>%
  mutate(respondent_sex = droplevels(respondent_sex),
         respondent_sex = factor(respondent_sex,
                                 levels = c("Female", "Male"),
                                 labels = c("Women", "Men")))

# Re-create woman responsibility DV for the binary respondent subset
long_binary$outcome_woman_responsibility <- long_binary$outcome_responsibility_n
long_binary$outcome_woman_responsibility[long_binary$gender == "man"] <-
  6 - long_binary$outcome_woman_responsibility[long_binary$gender == "man"]

# Fig 7: Marginal means for responsibility by respondent gender
mod_mm_resp <- cregg::mm(
  data = long_binary,
  formula = outcome_woman_responsibility ~ race + which_room + SES + room_state +
    respondent_sex + gender + source + man_employ + woman_employ,
  id = ~ response_id
)
# Filter out room_state for legibility
mod_mm_resp_plot <- mod_mm_resp %>% filter(!grepl("^room_state", feature))

pdf(file.path(fig_dir, "fig07_responsibility_marginal_means.pdf"), width = 8, height = 4)
plot(mod_mm_resp_plot, vline = mean(mod_mm_resp_plot$estimate)) +
  ggtitle("Outcome: Woman's Responsibility")
dev.off()

# Appendix: Marginal means for perceived messiness
mod_mm_clutter <- cregg::mm(
  data = long_binary,
  formula = outcome_clutter ~ race + which_room + SES + room_state +
    respondent_sex + gender + source + man_employ + woman_employ,
  id = ~ response_id
)
mod_mm_clutter_plot <- mod_mm_clutter %>%
  filter(!grepl("^room_state", feature), !grepl("^source", feature))

pdf(file.path(fig_dir, "figA02_clutter_marginal_means.pdf"), width = 8, height = 4)
plot(mod_mm_clutter_plot, vline = mean(mod_mm_clutter_plot$estimate)) +
  ggtitle("Outcome: Messiness of Room")
dev.off()

# Appendix: Marginal means for social consequences
mod_mm_social <- cregg::mm(
  data = long_binary,
  formula = outcome_social_n ~ race + which_room + SES + room_state +
    respondent_sex + gender + source + man_employ + woman_employ,
  id = ~ response_id
)
mod_mm_social_plot <- mod_mm_social %>%
  filter(!grepl("^room_state", feature), !grepl("^source", feature))

pdf(file.path(fig_dir, "figA03_social_marginal_means.pdf"), width = 8, height = 4)
plot(mod_mm_social_plot, vline = mean(mod_mm_social_plot$estimate)) +
  ggtitle("Outcome: Social Consequences")
dev.off()

message("02_main_analysis.R complete. All figures saved to output/figures/")
