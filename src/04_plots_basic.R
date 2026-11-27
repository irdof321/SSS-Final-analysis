# ══════════════════════════════════════════════════════════════════
#  04_plots_basic.R — Descriptive plots matching 06_tables.R
#  Depends on 01_config.R, 02_cleaning.R and 03_helpers.R.
#
#  Each plot corresponds to a descriptive table with the same filename.
# ══════════════════════════════════════════════════════════════════

# status_df: population BEFORE the eligibility exclusions, used only for
# employment-status summaries (see 02_cleaning.R, `status_data`).
# Place of work uses df, the eligible sample (n=137 in the main analysis).
generate_all_plots <- function(df, subdir, pop_label, status_df = df) {
  status_label <- paste0(pop_label, ", before eligibility exclusions")
  
  plots_dir <<- file.path(out_dir, subdir)
  if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
  
  message("── Plots : ", pop_label, " (n=", nrow(df), ") → ", plots_dir, " ──")
  
  # ══════════════════════════════════════════════════════════════
  #  1. DEMOGRAPHICS
  # ══════════════════════════════════════════════════════════════
  save_bar_freq(df, "dmgender",
                "Gender distribution", "freq_gender.png",
                pop_label = pop_label)
  
  save_hist(df, "age",
            "Age — descriptive statistics", "desc_age.png",
            binwidth = 5, pop_label = pop_label)
  
  save_bar_freq(df, "origin",
                "Nationality / country of origin", "freq_origin.png",
                order = "freq", horizontal = TRUE, pop_label = pop_label)
  
  save_bar_freq(df, "dmres",
                "Place of residence (canton)", "freq_residency.png",
                order = "freq", horizontal = TRUE, pop_label = pop_label)
  
  # Eligible population, consistent with sector and job-title figures.
  save_bar_freq(df, "dmwork",
                "Place of work (canton)", "freq_work_location.png",
                order = "freq", horizontal = TRUE, pop_label = pop_label)
  
  message("  ✔ Bloc 1 — Demographics")
  
  # ══════════════════════════════════════════════════════════════
  #  2. SSS MEMBERSHIP AND ENGAGEMENT
  # ══════════════════════════════════════════════════════════════
  save_bar_freq(df, "sssknow",
                "SSS awareness", "freq_sss_awareness.png",
                pop_label = pop_label)
  
  save_bar_freq(df, "is_sss_member",
                "SSS membership (member vs. non-member)", "freq_sss_membership.png",
                subtitle = "Derived variable — TRUE if involvement level is not 'Not a member'",
                pop_label = pop_label)
  
  save_bar_freq(df, "sssmember",
                "Level of involvement in SSS", "freq_sss_involvement.png",
                order = "level", horizontal = TRUE, pop_label = pop_label)
  
  save_bar_freq(df, "ssstime",
                "Duration of SSS membership", "freq_sss_duration.png",
                order = "level", horizontal = TRUE, pop_label = pop_label)
  
  message("  ✔ Bloc 2 — SSS Membership and Engagement")
  
  # ══════════════════════════════════════════════════════════════
  #  3. EDUCATION AND TRAINING
  # ══════════════════════════════════════════════════════════════
  save_bar_freq(df, "trlvl",
                "Highest education level", "freq_education_level.png",
                order = "level", horizontal = TRUE, pop_label = pop_label)
  
  save_bar_multi(df, "training_fields_list",
                 "Study domain (field of study)", "multi_training_fields.png",
                 pop_label = pop_label)
  
  save_hist(df, "tryear",
            "Year of graduation — descriptive statistics", "desc_graduation_year.png",
            binwidth = 1, pop_label = pop_label)
  
  save_bar_freq(df, "study_location",
                "Location of graduation", "freq_study_location.png",
                order = "freq", horizontal = TRUE, pop_label = pop_label)
  
  save_bar_multi(df, "cont_selected",
                 "Continuing education — all answer categories",
                 "freq_continuous_education.png",
                 subtitle = "All seven original options and no response; respondents may select several types",
                 levels_order = c(continuous_education_levels, "No response"),
                 wrap_width = 38, pop_label = pop_label, companion = FALSE)
  
  message("  ✔ Bloc 3 — Education and Training")
  
  # ══════════════════════════════════════════════════════════════
  #  4. PROFESSIONAL LIFE
  # ══════════════════════════════════════════════════════════════
  # Drawn only if the variable still varies (a single bar would be meaningless).
  if (length(unique(stats::na.omit(status_df$job_status))) > 1) {
    save_bar_freq(status_df, "job_status",
                  "Employment status", "freq_employment_status.png",
                  pop_label = status_label)
  }
  
  if (length(unique(stats::na.omit(status_df$employed))) > 1) {
    save_bar_freq(status_df, "employed",
                  "Currently employed", "freq_employed.png",
                  pop_label = status_label)
  }
  
  save_bar_freq(df, "plsector",
                "Job sector", "freq_sector.png",
                order = "freq", horizontal = TRUE, wrap_width = 35, pop_label = pop_label)
  
  save_bar_freq(df, "job_role",
                "Position name (job title)", "freq_job_role.png",
                order = "freq", horizontal = TRUE, top_n = 15, pop_label = pop_label)
  
  save_hist(df, "plyexp",
            "Years of professional experience — descriptive statistics", "desc_experience.png",
            binwidth = 2, pop_label = pop_label)
  
  save_bar_freq(df, "plsenior",
                "Seniority level", "freq_seniority.png",
                order = "level", horizontal = TRUE, pop_label = pop_label)
  
  save_bar_freq(df, "career_stage",
                "Career stage", "freq_career_stage.png",
                order = "level", horizontal = FALSE,
                subtitle = "Derived from years of professional experience",
                pop_label = pop_label)
  
  message("  ✔ Bloc 4 — Professional Life")
  
  # ══════════════════════════════════════════════════════════════
  #  5. USE OF STATISTICS IN PROFESSIONAL ACTIVITY
  # ══════════════════════════════════════════════════════════════
  df_us <- df |>
    tidyr::unnest(ustime) |>
    filter(!is.na(importance_code), !is.na(involvement_code)) |>
    mutate(importance = factor(importance, levels = importance_levels))
  
  if (nrow(df_us) > 0) {
    df_us_summary <- df_us |>
      group_by(theme) |>
      summarise(pct_important = mean(importance %in% c("Important", "Very important"), na.rm = TRUE),
                .groups = "drop") |>
      mutate(theme = stringr::str_wrap(theme, width = 42),
             theme = forcats::fct_reorder(theme, pct_important))
    
    p_us <- ggplot(df_us_summary, aes(x = theme, y = pct_important)) +
      geom_col(fill = sss_blue, width = 0.6) +
      geom_text(aes(label = scales::percent(pct_important, accuracy = 1)),
                hjust = -0.15, size = 3.4, color = sss_grey_text) +
      coord_flip(clip = "off") +
      scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1.1),
                         expand = expansion(mult = c(0, 0))) +
      labs(title = sss_wrap_title("Statistical activities — extent and type of involvement"),
           subtitle = sss_wrap_subtitle("Share of respondents rating the activity 'Important' or 'Very important'"),
           caption = sss_caption_note(nrow(df), pop_label)) +
      theme_sss(horizontal = TRUE)
    
    save_plot(p_us, "ustime_summary.png", height = max(4, 0.5 * nrow(df_us_summary) + 1.8))
  }
  
  message("  ✔ Bloc 5 — Use of Statistics in Professional Activity")
  
  # ══════════════════════════════════════════════════════════════
  #  6. INCOME AND JOB SATISFACTION
  # ══════════════════════════════════════════════════════════════
  if (ANALYZE_SALARY) {
    # 1) What was actually observed in the questionnaire
    save_salary_band_distribution(
      df,
      "Gross annual salary — declared salary bands",
      "freq_salary_band.png",
      subtitle = "Observed questionnaire categories; not adjusted for work rate",
      pop_label = pop_label
    )
    
    # 2) Approximate continuous salary normalized to a 100% workload
    save_salary_fte_distribution(
      df,
      "Approximate full-time-equivalent salary",
      "desc_salary_fte.png",
      subtitle = "Each respondent's salary-band midpoint is normalized using their reported work rate",
      pop_label = pop_label
    )
  }
  
  save_bar_freq(df, "worksatisfction",
                "Overall work satisfaction", "freq_work_satisfaction.png",
                order = "level", horizontal = TRUE, pop_label = pop_label)
  
  # `issatisf2` is a list-column of data frames (one per respondent).
  # Bind only the nested satisfaction data, rather than unnesting the entire
  # respondent data frame, which contains unrelated Date columns.
  # This preserves one row per respondent and satisfaction item.
  df_sat <- dplyr::bind_rows(df[["issatisf2"]]) |>
    dplyr::filter(!is.na(.data$code), !is.na(.data$item)) |>
    dplyr::mutate(label = factor(.data$label, levels = satisf_levels))
  
  if (nrow(df_sat) > 0) {
    df_sat_summary <- df_sat |>
      group_by(item) |>
      summarise(pct_satisfied = mean(label %in% c("Very satisfied", "Somewhat satisfied"), na.rm = TRUE),
                .groups = "drop") |>
      mutate(item = stringr::str_wrap(item, width = 42),
             item = forcats::fct_reorder(item, pct_satisfied))
    
    p_sat <- ggplot(df_sat_summary, aes(x = item, y = pct_satisfied)) +
      geom_col(fill = sss_blue, width = 0.6) +
      geom_text(aes(label = scales::percent(pct_satisfied, accuracy = 1)),
                hjust = -0.15, size = 3.4, color = sss_grey_text) +
      coord_flip(clip = "off") +
      scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1.1),
                         expand = expansion(mult = c(0, 0))) +
      labs(title = sss_wrap_title("Job satisfaction — detailed aspects"),
           subtitle = sss_wrap_subtitle("Share of respondents 'Very satisfied' or 'Somewhat satisfied' — ranked by % satisfied"),
           caption = sss_caption_note(nrow(df), pop_label)) +
      theme_sss(horizontal = TRUE)
    
    save_plot(p_sat, "satisfaction_detail.png", height = max(4, 0.5 * nrow(df_sat_summary) + 1.8))
  }
  
  message("  ✔ Bloc 6 — Income and Job Satisfaction")
  message("✔ Terminé : ", pop_label, "\n")
}

# ══════════════════════════════════════════════════════════════════
#  RUN — analyses for both populations (as in 06_tables.R)
# ══════════════════════════════════════════════════════════════════

generate_all_plots(clean_data,
                   subdir    = "full_population",
                   pop_label = "All respondents",
                   status_df = status_data)

generate_all_plots(clean_data |> filter(is_sss_member),
                   subdir    = "sss_members",
                   pop_label = "SSS members",
                   status_df = status_data |> filter(is_sss_member))