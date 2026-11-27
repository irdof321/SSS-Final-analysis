# ══════════════════════════════════════════════════════════════════
#  05_plots_advanced.R — Stratified plots matching 07_tables_derived_variables.R
#  Depends on 01_config.R, 02_cleaning.R and 03_helpers.R.
#  Uses is_manager and job_profile defined in script 07:
#  source this file AFTER 07_tables_derived_variables.R.
#
#  Analyses the same population as script 07 (without a separate
#  SSS-member split); paired plots and tables use matching filenames.
#  This makes cross-referencing outputs easier.
# ══════════════════════════════════════════════════════════════════

# ══════════════════════════════════════════════════════════════════
#  §5.3.1 — CAREER PATHWAYS  →  out_dir/career_pathways/
# ══════════════════════════════════════════════════════════════════
plots_dir <- file.path(out_dir, "career_pathways")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
message("── Plots : career_pathways ──")

save_heatmap_crosstab(clean_data, "job_role", "trlvl",
                      "Work position by highest degree obtained",
                      "career_jobrole_by_degree.png",
                      subtitle = "Counts", wrap_width = 30)

save_heatmap_crosstab(clean_data, "plsenior", "trlvl",
                      "Seniority level by highest degree obtained",
                      "career_seniority_by_degree.png",
                      subtitle = "Counts")

save_heatmap_crosstab(clean_data, "plsenior", "career_stage",
                      "Seniority level, by career stage",
                      "career_seniority_by_career_stage.png",
                      subtitle = "Counts — career stage based on years of professional experience")

# Early career at the top of the chart (coord_flip: first level = bottom).
save_rate_bar(clean_data |> filter(!is.na(is_manager)),
              "career_stage", "is_manager",
              "Managerial responsibility, by career stage",
              "career_manager_rate_by_career_stage.png",
              subtitle = paste0("Share of respondents in lower, middle or top management, ",
                                "among respondents with a reported seniority level"),
              group_order = rev(career_stage_levels),
              min_n = 1)

save_facet_topn(clean_data, "job_profile", "job_role", n_top = 5,
                "Most common job titles within each activity-based profile",
                "career_jobtitles_by_profile.png",
                subtitle = "Top 5 job titles per profile — profiles are rules-based (protocol 5.2, provisional)")

# Mean perceived importance of statistical activities, by job profile -> heatmap
df_us_profile <- clean_data |>
  tidyr::unnest(ustime) |>
  filter(!is.na(importance_code), !is.na(job_profile)) |>
  mutate(theme = stringr::str_wrap(theme, width = 28))

if (nrow(df_us_profile) > 0) {
  tab_imp <- df_us_profile |>
    group_by(job_profile, theme) |>
    summarise(mean_imp = mean(importance_code, na.rm = TRUE), .groups = "drop")
  
  p <- ggplot(tab_imp, aes(x = theme, y = job_profile, fill = mean_imp)) +
    geom_tile(color = sss_bg, linewidth = 1.5) +
    geom_text(aes(label = round(mean_imp, 1),
                  color = mean_imp > (max(mean_imp) * 0.55)),
              size = 3.3, fontface = "bold", show.legend = FALSE) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = sss_blue_dark)) +
    scale_fill_gradient(low = "#eaf2fa", high = sss_blue_dark, guide = "none") +
    labs(title = sss_wrap_title("Mean perceived importance of statistical activities, by job profile"),
         subtitle = sss_wrap_subtitle("Scale: 0 (Not at all important) to 4 (Very important)"),
         caption = sss_caption_note(nrow(clean_data), "All respondents")) +
    theme_sss(horizontal = TRUE) +
    theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 30, hjust = 1))
  
  save_plot(p, "career_importance_by_profile.png", height = 4.5)
}

# Field of study by gender (multi-select field) -> heatmap
df_fields_gender <- clean_data |>
  unnest_list_col("training_fields_list", values_to = "field") |>
  filter(!is.na(field), field != "", !is.na(dmgender))

save_heatmap_crosstab(df_fields_gender, "field", "dmgender",
                      "Distribution of field of study by gender",
                      "career_field_by_gender.png",
                      subtitle = "Multiple fields of study allowed per respondent — counts",
                      wrap_width = 28)

# Field of study by location of graduation -> heatmap
df_fields_loc <- clean_data |>
  unnest_list_col("training_fields_list", values_to = "field") |>
  filter(!is.na(field), field != "", !is.na(study_location))

save_heatmap_crosstab(df_fields_loc, "field", "study_location",
                      "Distribution of field of study by location of graduation",
                      "career_field_by_location.png",
                      subtitle = "Multiple fields of study allowed per respondent — counts",
                      wrap_width = 28)

message("  ✔ career_pathways")

# ══════════════════════════════════════════════════════════════════
#  §5.3.2 — LABOUR MARKET  →  out_dir/labour_market/
# ══════════════════════════════════════════════════════════════════
plots_dir <- file.path(out_dir, "labour_market")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
message("── Plots : labour_market ──")

sector_counts <- clean_data |> filter(!is.na(plsector)) |> count(plsector)
sector_eligible <- sector_counts$plsector[sector_counts$n >= GROUP_MIN_N]
df_sector_pool <- clean_data |> filter(plsector %in% sector_eligible)

# Exclusion note: empty when no sector was actually dropped.
sector_excl <- min_n_note(clean_data, "plsector", GROUP_MIN_N, unit = "Sectors")
with_sector_note <- function(txt) paste(c(txt, sector_excl), collapse = " ")

df_us_overall <- clean_data |>
  tidyr::unnest(ustime) |>
  filter(!is.na(importance_code)) |>
  mutate(theme = stringr::str_wrap(theme, width = 42))

if (nrow(df_us_overall) > 0) {
  tab_us_overall <- df_us_overall |>
    group_by(theme) |>
    summarise(pct_important = mean(importance_code >= 3, na.rm = TRUE), .groups = "drop") |>
    mutate(theme = forcats::fct_reorder(theme, pct_important))
  
  p <- ggplot(tab_us_overall, aes(x = theme, y = pct_important)) +
    geom_col(fill = sss_blue, width = 0.6) +
    geom_text(aes(label = scales::percent(pct_important, accuracy = 1)),
              hjust = -0.15, size = 3.4, color = sss_grey_text) +
    coord_flip(clip = "off") +
    scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1.1)) +
    labs(title = sss_wrap_title("Statistical activities — overall importance and use"),
         subtitle = sss_wrap_subtitle("Sorted by perceived importance"),
         caption = sss_caption_note(nrow(clean_data), "All respondents")) +
    theme_sss(horizontal = TRUE)
  save_plot(p, "labour_activities_overall.png", height = 4.5)
}

save_bar_multi(clean_data, "skills",
               "Work-related skills — overall", "labour_skills_overall.png",
               wrap_width = 45)

df_us_sector <- clean_data |>
  tidyr::unnest(ustime) |>
  filter(!is.na(importance_code), plsector %in% sector_eligible) |>
  mutate(theme = stringr::str_wrap(theme, width = 28))

save_heatmap_mean(df_us_sector, "plsector", "theme", "importance_code",
                  "Mean perceived importance of statistical activities, by sector",
                  "labour_activities_by_sector.png",
                  subtitle = with_sector_note("Scale: 0-4."),
                  wrap_width = 30, caption_n = nrow(df_sector_pool),
                  fill_domain = c(0, 4))

# Filter the flattened list column with base R: avoids a filter()/by conflict
# observed with the user's dplyr/tidyr versions.
df_skills_sector <- df_sector_pool |>
  mutate(.respondent_id = row_number()) |>
  unnest_list_col("skills", values_to = "skill")
df_skills_sector <- df_skills_sector[
  !is.na(df_skills_sector$skill) & df_skills_sector$skill != "",
  , drop = FALSE
]

save_heatmap_share(df_skills_sector, "plsector", "skill", ".respondent_id",
                   "Work-related skills — share of respondents, by sector",
                   "labour_skills_by_sector.png",
                   subtitle = with_sector_note("Multiple skills allowed per respondent."),
                   wrap_width = 30, col_wrap_width = 18,
                   caption_n = nrow(df_sector_pool))

save_boxplot(df_sector_pool, "plyexp",
             "Years of professional experience, by sector",
             "labour_experience_by_sector.png",
             groupvar = "plsector",
             subtitle = with_sector_note("Sorted by median years of experience."),
             min_n = GROUP_MIN_N)

# Sectors below the n >= GROUP_MIN_N rule are pooled in an "Other sectors" row
# (instead of being dropped) so that every respondent appears in the figure.
other_sector_label <- "Other sectors (each < 10 respondents)"
df_sector_pooled <- clean_data |>
  filter(!is.na(plsector)) |>
  mutate(plsector = factor(
    ifelse(plsector %in% sector_eligible, as.character(plsector), other_sector_label),
    levels = c(as.character(sector_eligible), other_sector_label)
  ))

save_heatmap_crosstab(df_sector_pooled, "plsector", "plsenior",
                      "Seniority level, by sector",
                      "labour_seniority_by_sector.png",
                      subtitle = if (length(sector_eligible) < nlevels(droplevels(factor(clean_data$plsector))))
                        paste0("Sectors with fewer than ", GROUP_MIN_N,
                               " respondents are pooled in 'Other sectors'.") else NULL,
                      wrap_width = 30)

# Denominator = respondents with a known working seniority level (is_manager
# is NA for "Never worked" / "Other" / missing). Small sectors are pooled in
# "Other sectors", shown at the bottom.
df_manager_sector <- df_sector_pooled |>
  filter(!is.na(is_manager), as.character(plsector) != "None")
manager_rates <- df_manager_sector |>
  group_by(plsector) |>
  summarise(rate = mean(is_manager), .groups = "drop") |>
  arrange(rate)
manager_order <- c(other_sector_label,
                   setdiff(as.character(manager_rates$plsector), other_sector_label))

save_rate_bar(df_manager_sector, "plsector", "is_manager",
              "Managerial responsibility, by sector",
              "labour_manager_rate_by_sector.png",
              subtitle = paste0("Share of respondents in lower, middle or top management, ",
                                "among respondents with a reported seniority level. ",
                                "Sectors with fewer than ", GROUP_MIN_N,
                                " respondents are pooled in 'Other sectors'."),
              group_order = intersect(manager_order, as.character(manager_rates$plsector)),
              min_n = 1)

save_bar_multi(clean_data, "cont_selected",
               "Continuing education — all answer categories",
               "labour_continuing_ed_overall.png",
               levels_order = c(continuous_education_levels, "No response"),
               wrap_width = 38, companion = FALSE)

save_ce_group_heatmap(df_sector_pool, "plsector",
                      "Continuing education by sector",
                      "labour_continuing_ed_by_sector.png")
save_ce_group_heatmap(clean_data, "plsenior",
                      "Continuing education by seniority level",
                      "labour_continuing_ed_by_seniority.png")
save_ce_group_heatmap(clean_data, "exp_group",
                      "Continuing education by years of experience",
                      "labour_continuing_ed_by_experience.png")

message("  ✔ labour_market")

# ══════════════════════════════════════════════════════════════════
#  §5.3.3 — SALARY AND CONDITIONS  →  out_dir/salary_and_conditions/
# ══════════════════════════════════════════════════════════════════
plots_dir <- file.path(out_dir, "salary_and_conditions")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
message("── Plots : salary_and_conditions ──")

# Retain all valid FTE salary observations. Cantons with <10 observations
# are combined into "Other cantons", rather than removed from the figure.
df_work_pool <- pool_small_salary_cantons(clean_data,
                                          min_n = SALARY_BOXPLOT_MIN_N)
dmwork_n_pooled <- attr(df_work_pool, "n_pooled")
dmwork_n_small_cantons <- length(attr(df_work_pool, "pooled_cantons"))
dmwork_pool_note <- if (dmwork_n_small_cantons > 0) {
  paste0("Other cantons pools ", dmwork_n_small_cantons,
         " cantons with fewer than ", SALARY_BOXPLOT_MIN_N,
         " usable salary observations each (n=", dmwork_n_pooled, ").")
} else NULL

if (ANALYZE_SALARY) {
save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by sector of employment", "salary_by_sector.png",
             groupvar = "plsector", min_n = SALARY_BOXPLOT_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by work position (job title)", "salary_by_jobrole.png",
             groupvar = "job_role", min_n = SALARY_JOBROLE_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by highest degree obtained", "salary_by_degree.png",
             groupvar = "trlvl", order_by_median = FALSE, min_n = SALARY_BOXPLOT_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by years of professional experience", "salary_by_experience.png",
             groupvar = "exp_group", order_by_median = FALSE, min_n = SALARY_BOXPLOT_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by seniority level", "salary_by_seniority.png",
             groupvar = "plsenior", order_by_median = FALSE, min_n = SALARY_BOXPLOT_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by age group", "salary_by_age_group.png",
             groupvar = "age_group", order_by_median = FALSE, min_n = SALARY_BOXPLOT_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

save_boxplot(df_work_pool, "salary_fte_mid",
             "Salary levels, by main work canton", "salary_by_work_region.png",
             groupvar = "work_canton_group", min_n = SALARY_BOXPLOT_MIN_N,
             order_by_median = FALSE,
             subtitle = paste(c("Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band.",
                                "Based on the canton of the main workplace.",
                                dmwork_pool_note),
                              collapse = " "))

save_boxplot(clean_data, "salary_fte_mid",
             "Salary levels, by gender", "salary_by_gender.png",
             groupvar = "dmgender", min_n = SALARY_BOXPLOT_MIN_N,
             subtitle = "Approximate full-time equivalent (100% workload), in CHF, using the midpoint of each declared salary band")

}

save_diverging_satisfaction(clean_data, "plsector",
                            "Job satisfaction, by sector of employment",
                            "satisfaction_by_sector.png")

save_diverging_satisfaction(clean_data, "trlvl",
                            "Job satisfaction, by highest degree obtained",
                            "satisfaction_by_degree.png",
                            group_order = education_level)

save_diverging_satisfaction(clean_data, "plsenior",
                            "Job satisfaction, by seniority level",
                            "satisfaction_by_seniority.png",
                            group_order = seniority_level_levels)

if (ANALYZE_SALARY) {
clean_data$salary_quartile <- factor(
  dplyr::case_when(
    is.na(clean_data$salary_fte_mid) ~ NA_character_,
    TRUE ~ c("Q1 (lowest)", "Q2", "Q3", "Q4 (highest)")[dplyr::ntile(clean_data$salary_fte_mid, 4)]
  ),
  levels = c("Q1 (lowest)", "Q2", "Q3", "Q4 (highest)")
)

save_diverging_satisfaction(clean_data, "salary_quartile",
                            "Job satisfaction, by salary level (quartiles)",
                            "satisfaction_by_salary.png",
                            subtitle = "Quartiles computed on the midpoint-based full-time-equivalent salary estimate",
                            group_order = c("Q1 (lowest)", "Q2", "Q3", "Q4 (highest)"))

}

clean_data$workrate_group <- cut(clean_data$plrate,
                                 breaks = c(0, 50, 80, 100),
                                 labels = c("≤ 50%", "51-80%", "81-100%"),
                                 include.lowest = TRUE)

save_diverging_satisfaction(clean_data, "workrate_group",
                            "Job satisfaction, by work rate",
                            "satisfaction_by_workrate.png",
                            group_order = c("≤ 50%", "51-80%", "81-100%"))

save_diverging_satisfaction(clean_data, "exp_group",
                            "Job satisfaction, by years of professional experience",
                            "satisfaction_by_experience.png",
                            group_order = exp_group_levels)

save_hist(clean_data, "plrate",
          "Work rate — descriptive statistics", "desc_workrate.png")

save_bar_freq(clean_data, "workrate_group",
              "Work rate group", "freq_workrate_group.png",
              order = "level")

save_bar_freq(status_data, "job_status",
              "Employment status", "freq_employment_status_conditions.png",
              subtitle = "No fixed-term vs. permanent contract variable is available in the survey",
              pop_label = "All respondents, before eligibility exclusions")

message("  ✔ salary_and_conditions")

# ══════════════════════════════════════════════════════════════════
#  §5.3.4 — FUTURE RESEARCH  →  out_dir/future_research/
# ══════════════════════════════════════════════════════════════════
plots_dir <- file.path(out_dir, "future_research")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
message("── Plots : future_research ──")

save_diverging_satisfaction(clean_data, "job_role",
                            "Job satisfaction, by job role",
                            "assoc_satisfaction_by_jobrole.png")

df_skill_sat <- unnest_list_col(clean_data, "skills", values_to = "skill")
df_skill_sat <- df_skill_sat[
  !is.na(df_skill_sat$skill) & df_skill_sat$skill != "" &
    !is.na(df_skill_sat$satisf_score),
  , drop = FALSE
]

if (nrow(df_skill_sat) > 0) {
  tab_sk_sat <- df_skill_sat |>
    mutate(skill = stringr::str_wrap(skill, width = 40)) |>
    group_by(skill) |>
    summarise(mean_score = mean(satisf_score, na.rm = TRUE), .groups = "drop") |>
    mutate(skill = forcats::fct_reorder(skill, mean_score))
  
  p <- ggplot(tab_sk_sat, aes(x = skill, y = mean_score)) +
    geom_col(fill = sss_blue, width = 0.6) +
    geom_text(aes(label = round(mean_score, 2)), hjust = -0.15, size = 3.4, color = sss_grey_text) +
    coord_flip(clip = "off") +
    labs(title = sss_wrap_title("Job satisfaction, by work-related skill held"),
         subtitle = sss_wrap_subtitle("Multiple skills allowed per respondent — mean satisfaction score (1-5, 5 = Very satisfied)"),
         caption = sss_caption_note(nrow(clean_data), "All respondents")) +
    theme_sss(horizontal = TRUE)
  save_plot(p, "assoc_satisfaction_by_skill.png", height = max(4, 0.5 * nrow(tab_sk_sat) + 1.8))
}

save_diverging_satisfaction(clean_data, "job_profile",
                            "Job satisfaction, by activity-based job profile",
                            "assoc_satisfaction_by_jobprofile.png",
                            subtitle = "Bonus plot (not explicitly requested by protocol)",
                            group_order = profile_order)

save_ce_group_heatmap(clean_data, "trlvl",
                      "Continuing education by highest degree",
                      "future_contedu_by_degree.png")

# Multiple degree fields are also retained; per-row denominators are people
# who selected the respective field of study.
df_field_ce <- clean_data |>
  unnest_list_col("training_fields_list", values_to = "field") |>
  filter(!is.na(field), field != "")
save_ce_group_heatmap(df_field_ce, "field",
                      "Continuing education by field of study",
                      "future_contedu_by_field.png")

save_ce_group_heatmap(df_sector_pool, "plsector",
                      "Continuing education by sector of employment",
                      "future_contedu_by_sector.png")
save_ce_group_heatmap(clean_data, "job_profile",
                      "Continuing education by activity-based job profile",
                      "future_contedu_by_jobprofile.png")

message("  ✔ future_research")

# ══════════════════════════════════════════════════════════════════
#  §5.3.5 — HIDDEN STATISTICAL ROLES  →  out_dir/hidden_statistical_roles/
# ══════════════════════════════════════════════════════════════════
plots_dir <- file.path(out_dir, "hidden_statistical_roles")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
message("── Plots : hidden_statistical_roles ──")

# Reuse the operational role-group definition created in
# 07_tables_derived_variables.R. This keeps plots and tables aligned:
# only employed respondents with high statistical activity are classified as
# Hidden vs Labelled statistical roles.
role_plot_data <- clean_data |>
  filter(!is.na(role_group)) |>
  mutate(
    rolegroup = factor(
      as.character(role_group),
      levels = c("Labelled statistical role", "Hidden statistical role"),
      labels = c("Explicit statistical/data role", "Hidden statistical role")
    ),
    .respondent_id = row_number()
  )

# Skills: proportions are preferable to raw counts because the two role groups
# have different sample sizes.
df_skills_role <- unnest_list_col(role_plot_data, "skills", values_to = "skill")
df_skills_role <- df_skills_role[
  !is.na(df_skills_role$skill) & df_skills_role$skill != "",
  , drop = FALSE
]

save_heatmap_share(df_skills_role, "skill", "rolegroup", ".respondent_id",
                   "Work-related skills, by role group",
                   "hidden_skills_by_rolegroup.png",
                   subtitle = "Share of respondents within each role group",
                   wrap_width = 34,
                   caption_n = nrow(role_plot_data),
                   denominator = "col")

# Activities: show the statistic advertised by the title — mean importance
# on the 0-4 scale — rather than repeated row counts.
df_us_role <- role_plot_data |>
  tidyr::unnest(ustime) |>
  filter(!is.na(importance_code))

save_heatmap_mean(df_us_role, "theme", "rolegroup", "importance_code",
                  "Statistical activities, by role group",
                  "hidden_activities_by_rolegroup.png",
                  subtitle = "Mean perceived importance — scale 0-4",
                  wrap_width = 34,
                  caption_n = nrow(role_plot_data),
                  fill_domain = c(0, 4))

message("  ✔ hidden_statistical_roles")
message("✔ 05_plots_advanced.R terminé — plots dans ", out_dir, "\n")