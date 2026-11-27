# ══════════════════════════════════════════════════════════════════
#  06_tables.R — Descriptive tables for the report
#  Depends on 01_config.R, 02_cleaning.R and 03_helpers.R.
#
#  All tables are generated for two populations:
#    - full_population/: all eligible respondents
#    - sss_members/       : uniquement is_sss_member == TRUE
# ══════════════════════════════════════════════════════════════════
library(dplyr)
library(tidyr)
library(stringr)
library(scales)
library(gt)

if (!dir.exists(tab_dir)) dir.create(tab_dir, recursive = TRUE)

# ── Style commun ─────────────────────────────────────────────────
sss_blue      <- "#2C7FB8"
sss_dark      <- "#1a3a5c"
sss_light     <- "#eaf2fa"
sss_lightgrey <- "#f7f8fa"

# Globals are updated by generate_all_tables() for each population.
tables_dir     <- tab_dir
current_pop_n  <- NA_integer_
current_pop_lb <- ""

style_table <- function(gt_obj, title, subtitle = NULL) {
  gt_obj |>
    tab_header(
      title    = md(paste0("**", title, "**")),
      subtitle = if (!is.null(subtitle)) md(paste0("*", subtitle, "*"))
    ) |>
    tab_options(
      table.font.size            = px(13),
      heading.title.font.size    = px(16),
      heading.subtitle.font.size = px(12),
      heading.background.color   = sss_dark,
      column_labels.background.color = sss_blue,
      column_labels.font.weight  = "bold",
      column_labels.font.size    = px(13),
      row.striping.background_color = sss_lightgrey,
      table.border.top.color     = sss_dark,
      table.border.top.width     = px(3),
      table.border.bottom.color  = sss_dark,
      table.border.bottom.width  = px(2),
      table_body.hlines.color    = "#e0e4e8",
      table_body.border.bottom.color = sss_dark,
      source_notes.font.size     = px(10),
      source_notes.padding       = px(6),
      data_row.padding           = px(5)
    ) |>
    tab_source_note(
      source_note = md(paste0(
        "SSS Survey — ", current_pop_lb, " — *n* = ", current_pop_n,
        " | Generated ", Sys.Date()
      ))
    ) |>
    opt_table_font(font = list(google_font("Inter"), "Helvetica", default_fonts()))
}

save_gt <- function(gt_obj, filename, vwidth = NULL) {
  path <- file.path(tables_dir, filename)
  # Larger gt tables need a larger screenshot viewport: otherwise Chrome
  # crops the right-hand columns in the PNG (values are still in the data).
  if (is.null(vwidth)) {
    gtsave(gt_obj, path)
  } else {
    gtsave(gt_obj, path, vwidth = vwidth)
  }
  table_count <<- table_count + 1
  if (!isTRUE(generate_csv_files)) return(invisible(NULL))
  
# CSV mirror: same subfolder as tables_dir, inside csv_dir/.
  rel_subdir <- sub(paste0("^", tab_dir, "/?"), "", tables_dir)
  csv_subdir <- if (rel_subdir == "") csv_dir else file.path(csv_dir, rel_subdir)
  if (!dir.exists(csv_subdir)) dir.create(csv_subdir, recursive = TRUE)
  
  csv_path <- file.path(csv_subdir, sub("\\.png$", ".csv", filename))
  readr::write_csv(gt_obj[["_data"]], csv_path)
  message("  → ", csv_path)
}

# ══════════════════════════════════════════════════════════════════
#  Distribution of four participation modes (question E / ustime)
#  Each activity is a categorical EXCLUSIVE response; percentages
#  are calculated over valid responses for THAT activity.
#  Missing values are not interpreted as "No use".
#  In by_sector mode only the records passed by the caller
#  are analysed; sector filtering occurs upstream.
# ════════════════════════════════════════════════════════════════
make_ustime_involvement_summary <- function(df, by_sector = FALSE) {
  long <- df |>
    tidyr::unnest(ustime) |>
    dplyr::filter(!is.na(involvement_code)) |>
    dplyr::mutate(
      theme       = factor(theme, levels = theme_levels),
      involvement = factor(involvement, levels = involvement_levels)
    )
  
  if (by_sector) {
    sector_levels <- df |>
      dplyr::filter(!is.na(plsector)) |>
      dplyr::count(plsector, name = "sector_n") |>
      dplyr::arrange(dplyr::desc(sector_n)) |>
      dplyr::pull(plsector) |>
      as.character()
    long <- long |>
      dplyr::mutate(plsector = factor(as.character(plsector),
                                      levels = sector_levels))
    counts <- long |>
      dplyr::count(plsector, theme, involvement, name = "n", .drop = FALSE) |>
      dplyr::group_by(plsector, theme)
  } else {
    counts <- long |>
      dplyr::count(theme, involvement, name = "n", .drop = FALSE) |>
      dplyr::group_by(theme)
  }
  
# Display both n and the percentage, using the valid denominator per activity.
  wide <- counts |>
    dplyr::mutate(
      valid_n = sum(n),
      share = dplyr::if_else(valid_n > 0L, n / valid_n, NA_real_),
      cell = dplyr::if_else(
        valid_n > 0L,
        sprintf("%d (%.1f%%)", n, 100 * share),
        "–"
      ),
      mode = dplyr::case_when(
        involvement == "No use" ~ "no_use",
        involvement == "Direct practice" ~ "direct",
        involvement == "Supervision" ~ "supervision",
        involvement == "Direct practice and supervision" ~ "both"
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::select(dplyr::any_of("plsector"), theme, valid_n, mode, cell) |>
    tidyr::pivot_wider(names_from = mode, values_from = cell)
  
  if (by_sector) {
    wide |>
      dplyr::arrange(plsector, theme) |>
      dplyr::transmute(
        Sector = as.character(plsector),
        Activity = as.character(theme),
        `Valid n` = valid_n,
        `No use` = no_use,
        `Direct practice` = direct,
        `Supervision only` = supervision,
        `Direct + supervision` = both
      )
  } else {
    wide |>
      dplyr::arrange(theme) |>
      dplyr::transmute(
        Activity = as.character(theme),
        `Valid n` = valid_n,
        `No use` = no_use,
        `Direct practice` = direct,
        `Supervision only` = supervision,
        `Direct + supervision` = both
      )
  }
}

# Apply a common style to all involvement tables, preserving SSS styling.
format_ustime_involvement_gt <- function(data, title, subtitle,
                                         by_sector = FALSE) {
  gt_obj <- if (by_sector) {
    gt::gt(data, groupname_col = "Sector")
  } else {
    gt::gt(data)
  }
  gt_obj |>
    gt::fmt_integer(columns = `Valid n`) |>
    gt::cols_align(align = "left", columns = Activity) |>
    gt::cols_align(align = "center", columns = c(`Valid n`, `No use`,
                                                 `Direct practice`, `Supervision only`, `Direct + supervision`)) |>
    gt::tab_style(
      style = list(gt::cell_text(weight = "bold")),
      locations = gt::cells_body(columns = Activity)
    ) |>
    style_table(title = title, subtitle = subtitle) |>
    gt::tab_options(table.width = gt::px(if (by_sector) 1750 else 1550)) |>
    gt::tab_source_note(source_note = gt::md(
      paste0("Each cell gives n (% of valid answers for that activity). ",
             "The four categories are mutually exclusive; missing answers ",
             "are excluded from activity-specific denominators.")
    ))
}

# ══════════════════════════════════════════════════════════════════
#  CONTINUING EDUCATION (question C6, MULTIPLE RESPONSES)
#  The seven questionnaire choices are retained. "No response" is separate.
#  Each cell is n (% of respondents in the relevant group), NOT % of ticks.
#  "Any further education" is a derived indicator for types 2–7.
# ══════════════════════════════════════════════════════════════════
ce_table_order <- c(continuous_education_levels, "No response")
ce_display_names <- c("No", "CAS / DAS / MAS", "Certified online courses",
                      "MBA / EMBA", "Postdoctoral training",
                      "Employer-provided training", "Other training", "No response")

ce_n_selected <- function(df, label) {
  sum(vapply(df$cont_selected, function(z) label %in% z, logical(1)))
}

ce_overall_data <- function(df) {
  labs <- c("Any further education (types 2–7)", ce_display_names)
  counts <- c(sum(df$cont_any_training),
              vapply(ce_table_order, function(label) ce_n_selected(df, label), integer(1)))
  data.frame(Category = labs, N = as.integer(counts),
             `Share of respondents` = counts / nrow(df), check.names = FALSE)
}

ce_group_data <- function(df, groupvar, group_order = NULL, min_n = 1L) {
  group <- as.character(df[[groupvar]])
  keep <- !is.na(group) & nzchar(group)
  sub <- df[keep, , drop = FALSE]
  grp <- group[keep]
  groups <- if (is.null(group_order)) unique(grp) else intersect(group_order, unique(grp))
  groups <- c(groups, setdiff(unique(grp), groups))
  rows <- lapply(groups, function(g) {
    d <- sub[grp == g, , drop = FALSE]
    if (nrow(d) < min_n) return(NULL)
    counts <- vapply(ce_table_order, function(label) ce_n_selected(d, label), integer(1))
    values <- c(`Any training` = sum(d$cont_any_training), setNames(counts, ce_display_names))
    data.frame(Group = g, `Group n` = nrow(d),
               as.list(vapply(values, function(v) sprintf("%d (%.1f%%)", v, 100 * v / nrow(d)), character(1))),
               check.names = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) return(data.frame())
  rownames(out) <- NULL
  out
}

make_ce_overall_table <- function(df, title, filename) {
  dat <- ce_overall_data(df)
  gt_obj <- gt::gt(dat) |>
    gt::fmt_integer(columns = N) |>
    gt::fmt_percent(columns = `Share of respondents`, decimals = 1) |>
    gt::cols_align(align = "left", columns = Category) |>
    style_table(title, subtitle = "All seven answer options retained; selections may overlap") |>
    gt::tab_source_note(gt::md(
      paste0("Denominator: all ", nrow(df), " respondents. 'No response' means no option selected; ",
             "'Any further education' is derived. Percentages of the original choices need not sum to 100%. ",
             "Contradictory 'No' + training responses: ", sum(df$cont_inconsistent), ".")
    ))
  save_gt(gt_obj, filename, vwidth = 1100)
  invisible(dat)
}

make_ce_group_table <- function(df, groupvar, title, filename,
                                group_order = NULL, min_n = 1L) {
  dat <- ce_group_data(df, groupvar, group_order, min_n)
  if (!nrow(dat)) return(invisible(NULL))
  gt_obj <- gt::gt(dat) |>
    gt::cols_align(align = "left", columns = Group) |>
    gt::cols_align(align = "center", columns = -Group) |>
    style_table(title, subtitle = "Multiple responses retained; cells are n (% of group)") |>
    gt::tab_options(table.width = gt::px(2200), table.font.size = gt::px(11)) |>
    gt::tab_source_note(gt::md(
      "All seven original answer options plus 'No response' are shown. Each percentage uses the group n; categories may overlap."
    ))
  save_gt(gt_obj, filename, vwidth = 2300)
  invisible(dat)
}

#  A) FREQUENCY TABLES — categorical variables
# ══════════════════════════════════════════════════════════════════

make_freq_table <- function(df, var, title, filename,
                            subtitle = NULL, wrap_width = NULL,
                            order_by = c("freq", "level")) {
  order_by <- match.arg(order_by)
  
  tab <- df |>
    filter(!is.na(.data[[var]]), as.character(.data[[var]]) != "") |>
    count(.data[[var]], name = "N")
  
  if (order_by == "freq") tab <- tab |> arrange(desc(N))
  
  tab <- tab |>
    mutate(
      `%`     = N / sum(N),
      Cum.    = cumsum(N),
      `Cum.%` = cumsum(`%`)
    )
  
  names(tab)[1] <- "Category"
  
  if (!is.null(wrap_width))
    tab$Category <- stringr::str_wrap(as.character(tab$Category), width = wrap_width)
  
  gt_obj <- tab |>
    gt() |>
    fmt_percent(columns = c(`%`, `Cum.%`), decimals = 1) |>
    fmt_integer(columns = c(N, Cum.)) |>
    cols_align(align = "left", columns = Category) |>
    cols_align(align = "right", columns = c(N, `%`, Cum., `Cum.%`)) |>
    tab_style(
      style     = cell_fill(color = sss_light),
      locations = cells_body(rows = which(seq_len(nrow(tab)) %% 2 == 1))
    ) |>
    style_table(title = title, subtitle = subtitle) |>
    grand_summary_rows(
      columns  = N,
      fns      = list(Total = ~ sum(.)),
      fmt      = ~ fmt_integer(.)
    )
  
  save_gt(gt_obj, filename)
  gt_obj
}

# ══════════════════════════════════════════════════════════════════
#  B) NUMERIC SUMMARY TABLE — continuous variable (one row)
# ══════════════════════════════════════════════════════════════════

make_numeric_table <- function(df, var, title, filename,
                               subtitle = NULL, unit = "", show_mean = TRUE) {
  v <- df[[var]]
  v <- v[!is.na(v)]
  
  tab <- data.frame(
    N      = length(v),
    Mean   = mean(v),
    SD     = sd(v),
    Min    = min(v),
    Q1     = quantile(v, 0.25),
    Median = median(v),
    Q3     = quantile(v, 0.75),
    Max    = max(v),
    row.names = NULL,
    check.names = FALSE
  )
  
  if (!show_mean) tab <- tab[, setdiff(names(tab), c("Mean", "SD")), drop = FALSE]
  num_cols <- intersect(c("Mean", "SD", "Q1", "Median", "Q3"), names(tab))
  
  gt_obj <- tab |>
    gt() |>
    fmt_integer(columns = N) |>
    fmt_number(columns = all_of(num_cols), decimals = 1) |>
    fmt_number(columns = c(Min, Max), decimals = 0) |>
    tab_spanner(label = "Distribution", columns = c(Min, Q1, Median, Q3, Max)) |>
    style_table(title = title, subtitle = subtitle)
  if (show_mean) {
    gt_obj <- gt_obj |>
      tab_spanner(label = "Central tendency", columns = c(Mean, SD))
  }
  
  if (unit != "") {
    gt_obj <- gt_obj |>
      tab_footnote(
        footnote  = paste0("Values expressed in ", unit, "."),
        locations = cells_column_labels(columns = N)
      )
  }
  
  save_gt(gt_obj, filename)
  gt_obj
}

# ══════════════════════════════════════════════════════════════════
#  C) MULTI-SELECT TABLE — list column (one record per respondent,
#     with multiple selections possible). Show selection counts and
#     respondent percentages, which need not sum to 100%.
# ══════════════════════════════════════════════════════════════════

make_multi_table <- function(df, listvar, title, filename,
                             subtitle = NULL, wrap_width = NULL,
                             levels_order = NULL) {
  tab <- df |>
    tidyr::unnest_longer(!!sym(listvar), values_to = ".val") |>
    filter(!is.na(.val), .val != "") |>
    count(.val, name = "N")
  
  if (!is.null(levels_order)) {
    tab <- tab |>
      mutate(.ord = match(.val, levels_order)) |>
      arrange(.ord) |>
      select(-.ord)
  } else {
    tab <- tab |> arrange(desc(N))
  }
  
  tab <- tab |> mutate(`% of respondents` = N / nrow(df))
  names(tab)[1] <- "Category"
  
  if (!is.null(wrap_width))
    tab$Category <- stringr::str_wrap(as.character(tab$Category), width = wrap_width)
  
  gt_obj <- tab |>
    gt() |>
    fmt_integer(columns = N) |>
    fmt_percent(columns = `% of respondents`, decimals = 1) |>
    cols_align(align = "left", columns = Category) |>
    cols_align(align = "right", columns = c(N, `% of respondents`)) |>
    data_color(
      columns  = N,
      palette  = c("white", sss_blue),
      alpha    = 0.4
    ) |>
    style_table(
      title    = title,
      subtitle = paste0(
        if (!is.null(subtitle)) paste0(subtitle, " — ") else "",
        "multiple selections allowed, shares do not sum to 100%"
      )
    )
  
  save_gt(gt_obj, filename)
  gt_obj
}

# ══════════════════════════════════════════════════════════════════
#  GENERATOR — all table blocks (1–6) for one population
# ══════════════════════════════════════════════════════════════════

# status_df: population BEFORE the eligibility exclusions, used only for
# employment-status summaries (see 02_cleaning.R, `status_data`).
# Place of work uses df, the eligible sample.
generate_all_tables <- function(df, subdir, pop_label, status_df = df) {
  
  # Status tables: switch the n / label of the source note to status_df,
  # then restore the analysis population.
  status_table <- function(...) {
    current_pop_n  <<- nrow(status_df)
    current_pop_lb <<- paste0(pop_label, ", before eligibility exclusions")
    on.exit({ current_pop_n <<- nrow(df); current_pop_lb <<- pop_label })
    make_freq_table(status_df, ...)
  }
  
# Redirect table outputs and population size to this subset.
  tables_dir     <<- file.path(tab_dir, subdir)
  current_pop_n  <<- nrow(df)
  current_pop_lb <<- pop_label
  if (!dir.exists(tables_dir)) dir.create(tables_dir, recursive = TRUE)
  
  message("── Génération : ", pop_label, " (n=", nrow(df), ") → ", tables_dir, " ──")
  
  # ════════════════════════════════════════════════════════════════
  #  1. DEMOGRAPHICS — gender, age, nationality, place of residence and work
  #     (protocole, section 5.1 — point 1)
  # ════════════════════════════════════════════════════════════════
  
  make_freq_table(df, "dmgender",
                  "Gender distribution",
                  "freq_gender.png")
  
  make_numeric_table(df, "age",
                     "Age — descriptive statistics",
                     "desc_age.png",
                     unit = "years")
  
  make_freq_table(df, "origin",
                  "Nationality / country of origin",
                  "freq_origin.png")
  
  make_freq_table(df, "dmres",
                  "Place of residence (canton)",
                  "freq_residency.png")
  
  # Eligible population, consistent with sector and job-title tables.
  make_freq_table(df, "dmwork",
                  "Place of work (canton)",
                  "freq_work_location.png")
  
  message("  ✔ Bloc 1 — Demographics")
  
  # ════════════════════════════════════════════════════════════════
  #  2. SSS MEMBERSHIP AND ENGAGEMENT — awareness, level of involvement,
  #     duration of membership (protocole, section 5.1 — point 2)
  # ════════════════════════════════════════════════════════════════
  
  make_freq_table(df, "sssknow",
                  "SSS awareness",
                  "freq_sss_awareness.png")
  
  make_freq_table(df, "is_sss_member",
                  "SSS membership (member vs. non-member)",
                  "freq_sss_membership.png",
                  subtitle = "Derived variable — TRUE if involvement level is not 'Not a member'")
  
  make_freq_table(df, "sssmember",
                  "Level of involvement in SSS",
                  "freq_sss_involvement.png",
                  order_by = "level")
  
  make_freq_table(df, "ssstime",
                  "Duration of SSS membership",
                  "freq_sss_duration.png",
                  order_by = "level")
  
  message("  ✔ Bloc 2 — SSS Membership and Engagement")
  
  # ════════════════════════════════════════════════════════════════
  #  3. EDUCATION AND TRAINING — level, study domain, year of graduation,
  #     location of graduation, continuous education
  #     (protocole, section 5.1 — point 3)
  # ════════════════════════════════════════════════════════════════
  
  make_freq_table(df, "trlvl",
                  "Highest education level",
                  "freq_education_level.png",
                  order_by = "level")
  
  make_multi_table(df, "training_fields_list",
                   "Study domain (field of study)",
                   "multi_training_fields.png")
  
  make_numeric_table(df, "tryear",
                     "Year of graduation — descriptive statistics",
                     "desc_graduation_year.png")
  
  make_freq_table(df, "study_location",
                  "Location of graduation",
                  "freq_study_location.png")
  
  make_ce_overall_table(df,
                        "Continuing education — all reported categories",
                        "freq_continuous_education.png")
  
  message("  ✔ Bloc 3 — Education and Training")
  
  # ════════════════════════════════════════════════════════════════
  #  4. PROFESSIONAL LIFE — employment status, position name, workload,
  #     sector, seniority, and experience
  #     (protocole, section 5.1 — point 4)
  # ════════════════════════════════════════════════════════════════
  
  status_table("job_status",
               "Employment status",
               "freq_employment_status.png")
  
  status_table("employed",
               "Currently employed",
               "freq_employed.png")
  
  make_freq_table(df, "plsector",
                  "Job sector",
                  "freq_sector.png",
                  wrap_width = 35)
  
  make_freq_table(df, "job_role",
                  "Position name (job title)",
                  "freq_job_role.png")
  
  make_numeric_table(df, "plyexp",
                     "Years of professional experience — descriptive statistics",
                     "desc_experience.png",
                     unit = "years")
  
  make_freq_table(df, "plsenior",
                  "Seniority level",
                  "freq_seniority.png",
                  order_by = "level")
  
  make_freq_table(df, "career_stage",
                  "Career stage",
                  "freq_career_stage.png",
                  order_by = "level",
                  subtitle = "Derived from years of professional experience")
  
  message("  ✔ Bloc 4 — Professional Life")
  
  # ════════════════════════════════════════════════════════════════
  #  5. USE OF STATISTICS IN PROFESSIONAL ACTIVITY — extent and type of
  #     statistical involvement (data cleaning, descriptive/inferential
  #     analysis, modelling, supervision)
  #     (protocole, section 5.1 — point 5)
#     The ustime variable is a nested respondent-level list
#     containing six activity topics, each with perceived importance
  # ════════════════════════════════════════════════════════════════
  
  df_us <- df |>
    tidyr::unnest(ustime) |>
    filter(!is.na(importance_code), !is.na(involvement_code)) |>
    mutate(
      importance  = factor(importance,  levels = importance_levels),
      involvement = factor(involvement, levels = involvement_levels)
    )
  
  if (nrow(df_us) > 0) {
    df_us_summary <- df_us |>
      group_by(theme) |>
      summarise(
        N                 = n(),
        `Mean importance` = mean(importance_code, na.rm = TRUE),
        `% Important+`    = mean(importance %in% c("Important", "Very important"),
                                 na.rm = TRUE),
        `% Any involvement`    = mean(involvement != "No use", na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(desc(`% Important+`))
    
    names(df_us_summary)[1] <- "Statistical activity"
    df_us_summary$`Statistical activity` <- stringr::str_wrap(
      df_us_summary$`Statistical activity`, width = 42
    )
    
    gt_us <- df_us_summary |>
      gt() |>
      fmt_integer(columns = N) |>
      fmt_number(columns = `Mean importance`, decimals = 2) |>
      fmt_percent(columns = c(`% Important+`, `% Any involvement`), decimals = 1) |>
      cols_align(align = "left", columns = `Statistical activity`) |>
      tab_style(
        style     = list(cell_text(weight = "bold")),
        locations = cells_body(columns = `Statistical activity`)
      ) |>
      data_color(columns = `% Important+`, palette = c("white", "#1a7a4a"), alpha = 0.4) |>
      data_color(columns = `% Any involvement`, palette = c("white", sss_blue),  alpha = 0.4) |>
      style_table(
        title    = "Statistical activities — importance and any involvement",
        subtitle = "Data cleaning, descriptive/inferential analysis, modelling, supervision — sorted by perceived importance"
      )
    
    save_gt(gt_us, "ustime_summary.png")
  }
  
# Keep all four participation modes separate instead of merging
# direct practice and supervision. Tables are generated for both the
# full population and SSS members.
  us_involvement <- make_ustime_involvement_summary(df)
  gt_involvement <- format_ustime_involvement_gt(
    us_involvement,
    title = "Statistical activities — type of involvement",
    subtitle = "Question E: no use, direct practice, supervision, or both"
  )
  save_gt(gt_involvement, "ustime_involvement_distribution.png", vwidth = 2050)
  
  message("  ✔ Bloc 5 — Use of Statistics in Professional Activity")
  
  # ════════════════════════════════════════════════════════════════
  #  6. INCOME AND JOB SATISFACTION — gross annual income, satisfaction
  #     with various work aspects
  #     (protocole, section 5.1 — point 6)
  # ════════════════════════════════════════════════════════════════
  
  if (ANALYZE_SALARY) {
    make_freq_table(
      df, "salary_band",
      "Gross annual salary — distribution by salary band",
      "freq_salary_band.png",
      subtitle = "Observed questionnaire categories",
      order_by = "level"
    )
    
    # Numeric summary is always normalized to a 100% workload.
    st_sal <- salary_fte_stats(df)
    tab_sal <- data.frame(
      N = st_sal$n,
      `Approx. Q1 FTE` = salary_label(st_sal$q1),
      `Approx. median FTE` = salary_label(st_sal$median),
      `Approx. Q3 FTE` = salary_label(st_sal$q3),
      check.names = FALSE
    )
    gt_sal <- tab_sal |>
      gt() |>
      fmt_integer(columns = N) |>
      style_table(
        title = "Salary — approximate full-time-equivalent summary",
        subtitle = paste0(
          "100% FTE estimate = declared salary-band midpoint / reported work rate × 100 (work rate ≥ 50% only). Medians and quartiles only. ",
          "The original band limits are retained in salary_fte_low/high; open-ended limits remain unknown."
        )
      )
    save_gt(gt_sal, "desc_salary_fte.png")
  }
  
  make_freq_table(df, "worksatisfction",
                  "Overall work satisfaction",
                  "freq_work_satisfaction.png",
                  order_by = "level")
  
  df_sat <- df |>
    tidyr::unnest(issatisf2) |>
    filter(!is.na(code), !is.na(item)) |>
    mutate(label = factor(label, levels = satisf_levels))
  
  if (nrow(df_sat) > 0) {
    df_sat_summary <- df_sat |>
      group_by(item) |>
      summarise(
        N              = n(),
        `Mean`         = mean(code, na.rm = TRUE),
        `% Satisfied`  = mean(label %in% c("Very satisfied", "Somewhat satisfied"),
                              na.rm = TRUE),
        `% Dissatisfied` = mean(label %in% c("Not so satisfied",
                                             "Not at all satisfied"),
                                na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(desc(`% Satisfied`))
    
    names(df_sat_summary)[1] <- "Job aspect"
    df_sat_summary$`Job aspect` <- stringr::str_wrap(df_sat_summary$`Job aspect`, width = 42)
    
    gt_sat <- df_sat_summary |>
      gt() |>
      fmt_integer(columns = N) |>
      fmt_number(columns = Mean, decimals = 2) |>
      fmt_percent(columns = c(`% Satisfied`, `% Dissatisfied`), decimals = 1) |>
      cols_align(align = "left", columns = `Job aspect`) |>
      tab_style(
        style     = list(cell_text(weight = "bold")),
        locations = cells_body(columns = `Job aspect`)
      ) |>
      data_color(columns = `% Satisfied`,    palette = c("#fce4e4", "#1a7a4a"), alpha = 0.4) |>
      data_color(columns = `% Dissatisfied`, palette = c("#e8f5e9", "#c0392b"), alpha = 0.4) |>
      style_table(
        title    = "Job satisfaction — detailed aspects",
        subtitle = "Remuneration, advancement, work-life balance, recognition, etc. — ranked by % satisfied"
      )
    
    save_gt(gt_sat, "satisfaction_detail.png")
  }
  
  message("  ✔ Bloc 6 — Income and Job Satisfaction")
  message("✔ Terminé : ", pop_label, "\n")
}

# ══════════════════════════════════════════════════════════════════
#  RUN — two populations
# ══════════════════════════════════════════════════════════════════

#  1) Full eligible population
generate_all_tables(clean_data,
                    subdir    = "full_population",
                    pop_label = "All respondents",
                    status_df = status_data)

# 2) Membres SSS uniquement (is_sss_member == TRUE)
sss_data <- clean_data |> filter(is_sss_member)

generate_all_tables(sss_data,
                    subdir    = "sss_members",
                    pop_label = "SSS members only",
                    status_df = status_data |> filter(is_sss_member))

message("✔ 06_tables.R terminé — tables dans ", tab_dir,
        " (sous-dossiers full_population/ et sss_members/)")