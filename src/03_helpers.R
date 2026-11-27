# ══════════════════════════════════════════════════════════════════
#  03_helpers.R — Reusable plotting functions (ggplot2)
#  Depends on 01_config.R (my_fill, my_border, out_dir).
#
#  Minimal SSS visual style: slightly grey background, no unnecessary
#  borders, fine gridlines, N and percentages shown on bars, and a
#  clear title/subtitle/source-note typographic hierarchy.
#
#  All functions write to plots_dir, reassigned by generate_all_plots()
#  for each population (as tables_dir is in 06_tables.R).
#  Output destinations are therefore population-specific.
# ══════════════════════════════════════════════════════════════════

plots_dir <- out_dir   # Default value, reassigned by generate_all_plots()

# ── Palette ──────────────────────────────────────────────────────
sss_blue      <- "#2C7FB8"
sss_blue_dark <- "#1a4a7a"
sss_grey_text <- "#5a6472"
sss_grey_line <- "#e7eaee"
sss_bg        <- "#FBFBFC"
sss_caption   <- "#9aa2ad"

# ── Shared theme ──────────────────────────────────────────────
# A generous 60-point right margin leaves sufficient space for labels
# rendered after the ends of horizontal bars by geom_text().
theme_sss <- function(base_size = 12, horizontal = FALSE) {
  t <- theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = sss_bg, color = NA),
      panel.background  = element_rect(fill = sss_bg, color = NA),
      plot.title        = element_text(face = "bold", size = base_size + 6,
                                       color = "#20242c", margin = margin(b = 6),
                                       lineheight = 1.1),
      plot.subtitle     = element_text(color = sss_grey_text, size = base_size,
                                       face = "italic", margin = margin(b = 16),
                                       lineheight = 1.15),
      plot.caption      = element_text(color = sss_caption, size = base_size - 3.5,
                                       hjust = 0, margin = margin(t = 14)),
      axis.text         = element_text(color = sss_grey_text, size = base_size),
      axis.title        = element_blank(),
      axis.ticks        = element_blank(),
      panel.border      = element_blank(),
      panel.grid.minor  = element_blank(),
      panel.spacing     = unit(1.4, "lines"),
      strip.text        = element_text(margin = margin(b = 6, t = 6)),
      plot.margin       = margin(18, 60, 12, 18)   # Wider right margin: 22 -> 60
    )
  
  if (horizontal) {
    t <- t + theme(panel.grid.major.y = element_blank(),
                   panel.grid.major.x = element_line(color = sss_grey_line, linewidth = 0.4))
  } else {
    t <- t + theme(panel.grid.major.x = element_blank(),
                   panel.grid.major.y = element_line(color = sss_grey_line, linewidth = 0.4),
                   axis.line.x        = element_line(color = "#d8dce2", linewidth = 0.5),
                   plot.margin        = margin(18, 22, 12, 18))  # Vertical bars do not need a wide right margin
  }
  t
}

# ── Automatic title/subtitle wrapping prevents overflow and
# overlap with legends or neighbouring text.
# Titles and subtitles are wrapped according to the plot width.
# Keep titles and captions clear and legible.
# width_in is the plot width in inches (matching save_plot);
# the approximate characters-per-line limit scales with the width,
# including for nonstandard charts such as heatmaps, facets and boxplots.
# This avoids fixed-width text wrapping assumptions.
sss_wrap_title <- function(x, width_in = 10) {
  if (is.null(x)) return(x)
  chars <- max(18, round(width_in * 5.2))
  stringr::str_wrap(x, width = chars)
}
sss_wrap_subtitle <- function(x, width_in = 10) {
  if (is.null(x)) return(x)
  chars <- max(24, round(width_in * 7.2))
  stringr::str_wrap(x, width = chars)
}

save_plot <- function(p, filename, width = 10, height = 6, dpi = 300) {
  print(p)
  ggsave(file.path(plots_dir, filename), p, width = width, height = height,
         dpi = dpi, bg = sss_bg)
}

# ══════════════════════════════════════════════════════════════════
#  EXCLUSION NOTE — emit text only when groups were actually
#  removed. Do not display an n < 10 warning when all groups
#  are retained.
# ══════════════════════════════════════════════════════════════════
min_n_note <- function(df, groupvar, min_n, unit = "Groups") {
  if (is.null(groupvar) || is.null(min_n) || min_n <= 1) return(NULL)
  g <- as.character(df[[groupvar]])
  g <- g[!is.na(g) & g != ""]
  if (length(g) == 0) return(NULL)
  cnt <- table(g)
  dropped <- cnt[cnt < min_n]
  if (length(dropped) == 0) return(NULL)
  paste0(unit, " with fewer than ", min_n, " respondents are not shown (",
         length(dropped), " ", tolower(unit), ", ", sum(dropped), " respondent(s)).")
}

sss_caption_note <- function(n, pop_label = "All respondents") {
  paste0("SSS Survey — ", pop_label, " — n = ", n)
}

# ══════════════════════════════════════════════════════════════════
#  BAR CHART — categorical variable (nominal or ordered)
#
#  order = "freq"  -> descending frequency order
#  order = "level" -> retain original factor levels (e.g., Likert scales)
#  horizontal      -> recommended for >4 categories or long labels
#  top_n           -> pool the remainder as "Other" (displayed last)
#  companion       -> save an additional Top-N chart for long lists
#                     version "<nom>_top5.png" (cf. TOPN_COMPANION, 01_config.R)
# ══════════════════════════════════════════════════════════════════
# Companion file name: "freq_sector.png" -> "freq_sector_top5.png"
topn_filename <- function(filename, n = TOPN_COMPANION_N)
  sub("\\.png$", paste0("_top", n, ".png"), filename)

save_bar_freq <- function(df, xvar, title, filename,
                          subtitle = NULL, order = c("freq", "level"),
                          horizontal = FALSE, top_n = NULL,
                          wrap_width = NULL, drop_na = TRUE,
                          pop_label = "All respondents", companion = TRUE) {
  order <- match.arg(order)
  
  # The category/percentage construction is deliberately performed with base R.
  # This avoids tidyselect evaluation of unrelated Date columns in some
  # package/version combinations. The counts and denominator are unchanged.
  message("  → Figure: ", filename, " [", xvar, "]")
  dd <- df
  dd$.cat <- as.character(df[[xvar]])
  if (drop_na) {
    keep <- !is.na(dd$.cat) & dd$.cat != ""
    dd <- dd[keep, , drop = FALSE]
  }
  if (nrow(dd) == 0) return(invisible(NULL))
  
  n_total <- nrow(dd)
  tab <- as.data.frame(table(dd$.cat), stringsAsFactors = FALSE)
  names(tab) <- c(".cat", "n")
  tab$n <- as.integer(tab$n)
  n_raw <- nrow(tab)   # number of categories before any grouping
  
  if (!is.null(top_n) && nrow(tab) > top_n) {
    # Base-R version (avoids tidy-evaluation / dplyr-version issues)
    tab <- tab[base::order(-tab$n, tab$.cat), , drop = FALSE]
    tab$.cat <- ifelse(seq_len(nrow(tab)) <= top_n, tab$.cat, "Other")
    tab <- stats::aggregate(n ~ .cat, data = tab, FUN = sum)
    tab <- tibble::as_tibble(tab)
  }
  
  tab$pct <- tab$n / sum(tab$n)
  
  if (!is.null(wrap_width))
    tab$.cat <- stringr::str_wrap(tab$.cat, width = wrap_width)
  
  if (order == "freq") {
    # Smallest count goes at the bottom after coord_flip().
    ordered_levels <- as.character(tab$.cat)[base::order(tab$n, as.character(tab$.cat))]
    if (!is.null(top_n) && "Other" %in% ordered_levels)
      ordered_levels <- c("Other", setdiff(ordered_levels, "Other"))
    tab$.cat <- factor(tab$.cat, levels = unique(ordered_levels))
  } else {
    lvls <- levels(df[[xvar]])
    if (!is.null(lvls)) {
      if (!is.null(wrap_width)) lvls <- stringr::str_wrap(lvls, width = wrap_width)
      tab$.cat <- factor(tab$.cat, levels = lvls)
    }
  }
  
  # Highlight the most frequent real category, never the "Other" pool
  real <- as.character(tab$.cat) != "Other" | is.null(top_n)
  is_top <- real & tab$n == max(tab$n[real])
  
  p <- ggplot(tab, aes(x = .cat, y = n)) +
    geom_col(aes(fill = is_top), width = 0.6, show.legend = FALSE) +
    scale_fill_manual(values = c(`TRUE` = sss_blue_dark, `FALSE` = sss_blue)) +
    labs(title = sss_wrap_title(title), subtitle = sss_wrap_subtitle(subtitle),
         caption = sss_caption_note(n_total, pop_label))
  
  if (horizontal) {
    p <- p +
      geom_text(aes(label = paste0(n, " (", scales::percent(pct, accuracy = 0.1), ")")),
                hjust = -0.05, size = 3.4, color = sss_grey_text) +
      coord_flip(clip = "off") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
      theme_sss(horizontal = TRUE)
  } else {
    p <- p +
# Bold N on top and grey percentages below, with vertical separation.
      geom_text(aes(label = n), vjust = -1.7, size = 4.2, fontface = "bold", color = sss_blue_dark) +
      geom_text(aes(label = scales::percent(pct, accuracy = 0.1)), vjust = -0.4, size = 3.2, color = sss_grey_text) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.24))) +
      theme_sss(horizontal = FALSE)
  }
  
  save_plot(p, filename, height = if (horizontal) max(4, 0.45 * nrow(tab) + 1.8) else 6)
  
  # Companion: top-N + "Other" (nominal, frequency-ordered charts only)
  N <- TOPN_COMPANION_N
  if (companion && isTRUE(TOPN_COMPANION) && order == "freq" &&
      n_raw > TOPN_COMPANION_MIN && (is.null(top_n) || top_n > N)) {
    note <- paste0("Top ", N, " categories; the other ", n_raw - N,
                   " are grouped in 'Other'")
    save_bar_freq(df, xvar, title, topn_filename(filename, N),
                  subtitle = paste(c(subtitle, note), collapse = " — "),
                  order = "freq", horizontal = TRUE, top_n = N,
                  wrap_width = wrap_width, drop_na = drop_na,
                  pop_label = pop_label, companion = FALSE)
  }
  invisible(NULL)
}

# ══════════════════════════════════════════════════════════════════
#  HISTOGRAM — variable continue
# ══════════════════════════════════════════════════════════════════
save_hist <- function(df, numvar, title, filename,
                      subtitle = NULL, binwidth = NULL, bins = 30,
                      pop_label = "All respondents") {
  tmp <- df[!is.na(df[[numvar]]), , drop = FALSE]
  if (nrow(tmp) == 0) return(invisible(NULL))
  m <- mean(tmp[[numvar]], na.rm = TRUE)
  
  p <- ggplot(tmp, aes(x = .data[[numvar]])) +
    { if (!is.null(binwidth))
      geom_histogram(binwidth = binwidth, fill = sss_blue, color = sss_bg, linewidth = 0.3)
      else
        geom_histogram(bins = bins, fill = sss_blue, color = sss_bg, linewidth = 0.3) } +
    geom_vline(xintercept = m, color = "#d62728", linetype = "dashed", linewidth = 0.7) +
    annotate("text", x = m, y = Inf, label = paste0("  mean = ", round(m, 1)),
             color = "#d62728", size = 3.2, hjust = 0, vjust = 1.6) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = sss_wrap_title(title), subtitle = sss_wrap_subtitle(subtitle),
         caption = sss_caption_note(nrow(tmp), pop_label)) +
    theme_sss(horizontal = FALSE)
  
  save_plot(p, filename)
}

# ══════════════════════════════════════════════════════════════════
#  BOX PLOT — continuous variable, overall or grouped
# ══════════════════════════════════════════════════════════════════
save_boxplot <- function(df, numvar, title, filename,
                         groupvar = NULL, subtitle = NULL,
                         order_by_median = TRUE, drop_na = TRUE,
                         zoom = TRUE, zoom_factor = 1.8,
                         min_n = SALARY_BOXPLOT_MIN_N,
                         show_group_n = SALARY_BOXPLOT_SHOW_N,
                         show_key = SALARY_BOXPLOT_SHOW_KEY,
                         pop_label = "All respondents") {
  # Base-R subsetting is used here on purpose to avoid tidy-evaluation/version
  # conflicts when variable names are supplied as strings.
  keep_num <- !is.na(df[[numvar]])
  dd <- df[keep_num, , drop = FALSE]
  
  if (nrow(dd) == 0) return(invisible(NULL))
  
  if (!is.null(groupvar)) {
    if (drop_na) {
      grp_chr <- as.character(dd[[groupvar]])
      keep_grp <- !is.na(dd[[groupvar]]) & grp_chr != ""
      dd <- dd[keep_grp, , drop = FALSE]
    }
    if (nrow(dd) == 0) return(invisible(NULL))
    
    # Remove groups with too few observations for an interpretable boxplot.
    grp_chr <- as.character(dd[[groupvar]])
    grp_counts <- table(grp_chr)
    keep_levels <- names(grp_counts)[grp_counts >= min_n]
    dropped_counts <- grp_counts[grp_counts < min_n]
    n_grp_dropped <- length(dropped_counts)
    n_obs_dropped <- sum(dropped_counts)
    dd <- dd[grp_chr %in% keep_levels, , drop = FALSE]
    if (nrow(dd) == 0) return(invisible(NULL))
    
    grp_chr <- as.character(dd[[groupvar]])
    grp_counts <- table(grp_chr)
    
    # Determine the display order using the raw group labels first.
    if (order_by_median) {
      med <- tapply(dd[[numvar]], grp_chr, median, na.rm = TRUE)
      med <- med[!is.na(med)]
      ord <- names(sort(med))
    } else {
      lvls <- levels(df[[groupvar]])
      if (!is.null(lvls)) {
        ord <- lvls[lvls %in% names(grp_counts)]
      } else {
        ord <- unique(grp_chr)
      }
    }
    
    # Add n to the axis label without altering the underlying grouping variable.
    label_map <- setNames(
      if (show_group_n) paste0(names(grp_counts), " (n=", as.integer(grp_counts), ")")
      else names(grp_counts),
      names(grp_counts)
    )
    dd$.grp <- factor(label_map[grp_chr], levels = unname(label_map[ord]))
  }
  
  # Axis zoom is calculated AFTER small groups have been removed, so excluded
  # groups cannot determine the plotting range.
  if (is.null(groupvar)) { n_grp_dropped <- 0L; n_obs_dropped <- 0L }
  
  x_max <- max(dd[[numvar]], na.rm = TRUE)
  x_upper <- x_max
  n_hidden <- 0
  if (zoom) {
    q1  <- quantile(dd[[numvar]], 0.25, na.rm = TRUE)
    q3  <- quantile(dd[[numvar]], 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    x_upper <- as.numeric(q3 + zoom_factor * iqr)
    if (x_upper < x_max) {
      n_hidden <- sum(dd[[numvar]] > x_upper, na.rm = TRUE)
    } else {
      x_upper <- x_max
    }
  }
  
  zoom_note <- if (n_hidden > 0)
    paste0(n_hidden, " extreme value(s) beyond this range not shown (axis zoomed for readability)")
  else NULL
  
  if (!is.null(groupvar)) {
    full_subtitle <- sss_wrap_subtitle(paste0(
      subtitle %||% "",
      if (!is.null(subtitle) && !is.null(zoom_note)) " — " else "",
      zoom_note %||% ""
    ))
    
    key_note <- if (show_key)
      "Boxplot key: centre line = median; box = Q1–Q3 (IQR); whiskers = values within 1.5×IQR; circles = outliers."
    else NULL
    # Shown only when groups were actually removed.
    min_note <- if (n_grp_dropped > 0)
      paste0("Groups with n < ", min_n, " are not shown (", n_grp_dropped,
             " group(s), ", n_obs_dropped, " respondent(s)).")
    else NULL
    caption_parts <- c(sss_caption_note(nrow(dd), pop_label), min_note, key_note)
    caption_parts <- caption_parts[!is.na(caption_parts) & caption_parts != ""]
    full_caption <- stringr::str_wrap(paste(caption_parts, collapse = "  |  "), width = 125)
    
    p <- ggplot(dd, aes(x = .grp, y = .data[[numvar]])) +
      geom_boxplot(fill = sss_blue, alpha = 0.55, outlier.alpha = 0.35,
                   width = 0.55, color = sss_blue_dark, linewidth = 0.4) +
      coord_flip(ylim = c(NA, x_upper)) +
      labs(title = sss_wrap_title(title), subtitle = full_subtitle,
           caption = full_caption) +
      theme_sss(horizontal = TRUE)
    
    save_plot(p, filename, height = max(4, 0.5 * length(unique(dd$.grp)) + 2.2))
    
  } else {
    full_subtitle <- sss_wrap_subtitle(paste0(
      subtitle %||% "",
      if (!is.null(subtitle) && !is.null(zoom_note)) " — " else "",
      zoom_note %||% ""
    ), width_in = 4)
    
    key_note <- if (show_key)
      "Boxplot key: centre line = median; box = Q1–Q3 (IQR); whiskers = values within 1.5×IQR; circles = outliers."
    else NULL
    caption_parts <- c(sss_caption_note(nrow(dd), pop_label), key_note)
    full_caption <- stringr::str_wrap(paste(caption_parts, collapse = "  |  "), width = 70)
    
    p <- ggplot(dd, aes(x = "", y = .data[[numvar]])) +
      geom_boxplot(fill = sss_blue, alpha = 0.55, outlier.alpha = 0.35,
                   width = 0.35, color = sss_blue_dark, linewidth = 0.4) +
      coord_cartesian(ylim = c(NA, x_upper)) +
      labs(title = sss_wrap_title(title, width_in = 4), subtitle = full_subtitle,
           caption = full_caption) +
      theme_sss(horizontal = FALSE) +
      theme(axis.text.x = element_blank())
    save_plot(p, filename, width = 4, height = 6)
  }
}

# ══════════════════════════════════════════════════════════════════
#  MULTI-SELECT BAR — list column (not a donut chart: proportions
#  do not sum to 100%).
# ══════════════════════════════════════════════════════════════════
# Base-R equivalent of tidyr::unnest_longer(df, col, values_to = ...):
# one row per list element, rows with an empty element dropped. Avoids the
# same tidyr/tidyselect conflict as below ("Predicate must return TRUE or
# FALSE, not a <Date> object").
unnest_list_col <- function(df, col, values_to = col) {
  lst  <- df[[col]]
  out  <- df[rep(seq_len(nrow(df)), lengths(lst)), , drop = FALSE]
  out[[col]] <- NULL
  out[[values_to]] <- unlist(lst, use.names = FALSE)
  out
}

save_bar_multi <- function(df, listvar, title, filename,
                           subtitle = NULL, levels_order = NULL,
                           wrap_width = NULL, pop_label = "All respondents",
                           top_n = NULL, companion = TRUE) {
  n_total <- nrow(df)
  
# Flatten the list column with base R unlist() instead of
# tidyr::unnest_longer(); this avoids a previously observed
# tidyr/dplyr compatibility problem in some environments.
# The failure referred to the unexpected `by` argument.
  vals <- unlist(df[[listvar]], use.names = FALSE)
  vals <- trimws(as.character(vals))
  vals <- vals[!is.na(vals) & vals != ""]
  
  if (length(vals) == 0) return(invisible(NULL))
  
  tab <- as.data.frame(table(vals), stringsAsFactors = FALSE)
  names(tab) <- c(".val", "n")
  tab$n <- as.integer(tab$n)
  tab$pct <- tab$n / n_total
  
  if (nrow(tab) == 0) return(invisible(NULL))
  n_raw <- nrow(tab)
  
  # Top-N + "Other": with multiple answers, "Other" = respondents who selected
  # at least one of the remaining categories (counted once per respondent).
  if (!is.null(top_n) && nrow(tab) > top_n) {
    top <- tab$.val[base::order(-tab$n, as.character(tab$.val))][seq_len(top_n)]
    n_other <- sum(vapply(df[[listvar]], function(x) {
      x <- trimws(as.character(x))
      any(!is.na(x) & x != "" & !(x %in% top))
    }, logical(1)))
    tab <- dplyr::bind_rows(
      tab[tab$.val %in% top, , drop = FALSE],
      tibble::tibble(.val = "Other", n = n_other, pct = n_other / n_total)
    )
    levels_order <- NULL
  }
  
  if (!is.null(wrap_width))
    tab$.val <- stringr::str_wrap(tab$.val, width = wrap_width)
  
  if (!is.null(levels_order)) {
    lvls <- if (!is.null(wrap_width)) stringr::str_wrap(levels_order, width = wrap_width) else levels_order
    tab$.val <- factor(tab$.val, levels = rev(lvls))
  } else {
    ordered_levels <- as.character(tab$.val)[base::order(tab$n, as.character(tab$.val))]
    if (!is.null(top_n) && "Other" %in% ordered_levels)
      ordered_levels <- c("Other", setdiff(ordered_levels, "Other"))
    tab$.val <- factor(tab$.val, levels = unique(ordered_levels))
  }
  
  p <- ggplot(tab, aes(x = .val, y = n)) +
    geom_col(fill = sss_blue, width = 0.6) +
    geom_text(aes(label = paste0(n, " (", scales::percent(pct, accuracy = 0.1), ")")),
              hjust = -0.05, size = 3.4, color = sss_grey_text) +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
    labs(title = sss_wrap_title(title),
         subtitle = sss_wrap_subtitle(paste0(subtitle %||% "", if (!is.null(subtitle)) " — " else "",
                                             "multiple selections allowed, shares do not sum to 100%")),
         caption = sss_caption_note(n_total, pop_label)) +
    theme_sss(horizontal = TRUE)
  
  save_plot(p, filename, height = max(4, 0.45 * nrow(tab) + 1.8))
  
  N <- TOPN_COMPANION_N
  if (companion && isTRUE(TOPN_COMPANION) && is.null(levels_order) &&
      n_raw > TOPN_COMPANION_MIN && (is.null(top_n) || top_n > N)) {
    note <- paste0("Top ", N, " categories; 'Other' = respondents who selected at least one of the other ",
                   n_raw - N, " categories")
    save_bar_multi(df, listvar, title, topn_filename(filename, N),
                   subtitle = paste(c(subtitle, note), collapse = " — "),
                   wrap_width = wrap_width, pop_label = pop_label,
                   top_n = N, companion = FALSE)
  }
  invisible(NULL)
}

# ══════════════════════════════════════════════════════════════════
#  HEATMAPS
#  - save_heatmap_crosstab(): counts
#  - save_heatmap_mean(): mean of a numeric variable
#  - save_heatmap_share(): respondent-level share (multi-select friendly)
#
#  Layout is deliberately generous because long row labels otherwise overlap.
# ══════════════════════════════════════════════════════════════════
.heatmap_layout <- function(tab, title, subtitle, caption, filename,
                            fill_var, label_var, fill_domain = NULL,
                            plot_width = NULL, row_wrap_width = NULL,
                            col_wrap_width = NULL) {
  if (nrow(tab) == 0) return(invisible(NULL))
  
  if (!is.null(row_wrap_width))
    tab$.row <- stringr::str_wrap(as.character(tab$.row), width = row_wrap_width)
  if (!is.null(col_wrap_width))
    tab$.col <- stringr::str_wrap(as.character(tab$.col), width = col_wrap_width)
  
  # Stable ordering: rows with the largest overall signal at the top.
  row_score <- tapply(tab[[fill_var]], tab$.row, function(x) mean(x, na.rm = TRUE))
  row_order <- names(sort(row_score, na.last = TRUE))
  tab$.row <- factor(tab$.row, levels = row_order)
  
  n_cols <- length(unique(tab$.col))
  n_rows <- length(unique(tab$.row))
  if (is.null(plot_width)) plot_width <- max(9.5, 1.7 * n_cols + 4.5)
  plot_height <- max(5.5, 0.90 * n_rows + 2.6)
  
  vals <- tab[[fill_var]]
  threshold <- if (!is.null(fill_domain)) mean(fill_domain) else {
    if (all(is.na(vals))) 0 else max(vals, na.rm = TRUE) * 0.55
  }
  
  p <- ggplot(tab, aes(x = .col, y = .row, fill = .data[[fill_var]])) +
    geom_tile(color = sss_bg, linewidth = 1.5) +
    geom_text(aes(label = .data[[label_var]],
                  color = .data[[fill_var]] > threshold),
              size = 3.3, fontface = "bold", show.legend = FALSE) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = sss_blue_dark)) +
    scale_fill_gradient(low = "#eaf2fa", high = sss_blue_dark,
                        limits = fill_domain, guide = "none") +
    labs(title = sss_wrap_title(title, width_in = plot_width),
         subtitle = sss_wrap_subtitle(subtitle, width_in = plot_width),
         caption = caption) +
    theme_sss(horizontal = TRUE) +
    theme(
      panel.grid = element_blank(),
      axis.text.y = element_text(size = 10.5, lineheight = 0.90,
                                 margin = margin(r = 10)),
      axis.text.x = element_text(angle = 40, hjust = 1, vjust = 1,
                                 size = 10.5, lineheight = 0.90),
      plot.margin = margin(18, 60, 55, 35)
    )
  
  save_plot(p, filename, width = plot_width, height = plot_height)
}

save_heatmap_crosstab <- function(df, rowvar, colvar, title, filename,
                                  subtitle = NULL, wrap_width = NULL,
                                  col_wrap_width = NULL,
                                  pop_label = "All respondents",
                                  caption_n = NULL) {
  dd <- df %>% filter(!is.na(.data[[rowvar]]), !is.na(.data[[colvar]]))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  tab <- dd %>% count(.data[[rowvar]], .data[[colvar]], name = "value")
  names(tab)[1:2] <- c(".row", ".col")
  tab$label <- as.character(tab$value)
  
  n_cap <- caption_n %||% nrow(dd)
  .heatmap_layout(tab, title, subtitle, sss_caption_note(n_cap, pop_label), filename,
                  fill_var = "value", label_var = "label",
                  row_wrap_width = wrap_width, col_wrap_width = col_wrap_width)
}

save_heatmap_mean <- function(df, rowvar, colvar, valuevar, title, filename,
                              subtitle = NULL, wrap_width = NULL,
                              col_wrap_width = NULL,
                              pop_label = "All respondents",
                              caption_n = NULL, digits = 1,
                              fill_domain = NULL) {
  dd <- df %>%
    filter(!is.na(.data[[rowvar]]), !is.na(.data[[colvar]]),
           !is.na(.data[[valuevar]]))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  tab <- dd %>%
    group_by(.data[[rowvar]], .data[[colvar]]) %>%
    summarise(value = mean(.data[[valuevar]], na.rm = TRUE), .groups = "drop")
  names(tab)[1:2] <- c(".row", ".col")
  tab$label <- formatC(tab$value, format = "f", digits = digits)
  
  n_cap <- caption_n %||% nrow(dd)
  .heatmap_layout(tab, title, subtitle, sss_caption_note(n_cap, pop_label), filename,
                  fill_var = "value", label_var = "label", fill_domain = fill_domain,
                  row_wrap_width = wrap_width, col_wrap_width = col_wrap_width)
}

save_heatmap_share <- function(df, rowvar, colvar, idvar, title, filename,
                               subtitle = NULL, wrap_width = NULL,
                               col_wrap_width = NULL,
                               pop_label = "All respondents",
                               caption_n = NULL,
                               denominator = c("row", "col")) {
  denominator <- match.arg(denominator)
  dd <- df %>%
    filter(!is.na(.data[[rowvar]]), !is.na(.data[[colvar]]), !is.na(.data[[idvar]]))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  denom_var <- if (denominator == "row") rowvar else colvar
  denom <- dd %>% distinct(.data[[denom_var]], .data[[idvar]]) %>%
    count(.data[[denom_var]], name = ".denom")
  numer <- dd %>% distinct(.data[[rowvar]], .data[[colvar]], .data[[idvar]]) %>%
    count(.data[[rowvar]], .data[[colvar]], name = ".num")
  tab <- numer %>% left_join(denom, by = denom_var) %>%
    mutate(value = .num / .denom,
           label = scales::percent(value, accuracy = 1)) %>%
    select(all_of(rowvar), all_of(colvar), value, label)
  names(tab)[1:2] <- c(".row", ".col")
  
  n_cap <- caption_n %||% dplyr::n_distinct(dd[[idvar]])
  .heatmap_layout(tab, title, subtitle, sss_caption_note(n_cap, pop_label), filename,
                  fill_var = "value", label_var = "label", fill_domain = c(0, 1),
                  row_wrap_width = wrap_width, col_wrap_width = col_wrap_width)
}

# ══════════════════════════════════════════════════════════════════
#  RATE BAR — percentage TRUE by group (e.g., management by degree)
# ══════════════════════════════════════════════════════════════════
save_rate_bar <- function(df, groupvar, boolvar, title, filename,
                          subtitle = NULL, group_order = NULL,
                          sort_by = c("rate", "order", "freq"),
                          min_n = GROUP_MIN_N, pop_label = "All respondents") {
  sort_by <- match.arg(sort_by)
  
  tab <- df %>%
    filter(!is.na(.data[[groupvar]])) %>%
    group_by(across(all_of(groupvar))) %>%
    summarise(N = n(), rate = mean(.data[[boolvar]], na.rm = TRUE), .groups = "drop") %>%
    filter(N >= min_n)
  names(tab)[1] <- ".grp"
  if (nrow(tab) == 0) return(invisible(NULL))
  
  if (!is.null(group_order)) {
    tab <- tab %>% mutate(.grp = factor(.grp, levels = group_order))
  } else if (sort_by == "rate") {
    tab <- tab %>% mutate(.grp = forcats::fct_reorder(.grp, rate))
  } else if (sort_by == "freq") {
    tab <- tab %>% mutate(.grp = forcats::fct_reorder(.grp, N))
  }
  
  p <- ggplot(tab, aes(x = .grp, y = rate)) +
    geom_col(fill = sss_blue, width = 0.6) +
    geom_text(aes(label = paste0(scales::percent(rate, accuracy = 0.1), "  (n=", N, ")")),
              hjust = -0.05, size = 3.3, color = sss_grey_text) +
    coord_flip(clip = "off") +
    scale_y_continuous(labels = scales::percent_format(), limits = c(0, max(tab$rate) * 1.45),
                       expand = expansion(mult = c(0, 0))) +
    labs(title = sss_wrap_title(title), subtitle = sss_wrap_subtitle(subtitle),
         caption = sss_caption_note(sum(tab$N), pop_label)) +
    theme_sss(horizontal = TRUE)
  
  save_plot(p, filename, height = max(4, 0.45 * nrow(tab) + 1.8))
}

# ══════════════════════════════════════════════════════════════════
#  DIVERGING BAR — satisfaction by group (% satisfied vs dissatisfied,
#  on opposite sides of zero)
# ══════════════════════════════════════════════════════════════════
save_diverging_satisfaction <- function(df, groupvar, title, filename,
                                        subtitle = NULL, group_order = NULL,
                                        min_n = GROUP_MIN_N, pop_label = "All respondents") {
  tab <- df %>%
    filter(!is.na(.data[[groupvar]]), !is.na(worksatisfction)) %>%
    group_by(across(all_of(groupvar))) %>%
    summarise(
      N              = n(),
      pct_satisfied  = mean(worksatisfction %in% c("Very satisfied", "Quite satisfied"), na.rm = TRUE),
      pct_dissatisfied = -mean(worksatisfction %in% c("Not quite satisfied", "Not at all satisfied"), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(N >= min_n)
  names(tab)[1] <- ".grp"
  if (nrow(tab) == 0) return(invisible(NULL))
  
  if (!is.null(group_order)) {
    tab <- tab %>% mutate(.grp = factor(.grp, levels = group_order))
  } else {
    tab <- tab %>% mutate(.grp = forcats::fct_reorder(.grp, pct_satisfied))
  }
  
  tab_long <- tab %>%
    tidyr::pivot_longer(cols = c(pct_satisfied, pct_dissatisfied),
                        names_to = "type", values_to = "val")
  
  p <- ggplot(tab_long, aes(x = .grp, y = val, fill = type)) +
    geom_col(width = 0.6) +
    geom_hline(yintercept = 0, color = "#d8dce2", linewidth = 0.5) +
    scale_fill_manual(values = c(pct_satisfied = "#1a7a4a", pct_dissatisfied = "#c0392b"),
                      labels = c(pct_satisfied = "% Satisfied", pct_dissatisfied = "% Dissatisfied"),
                      name = NULL) +
    scale_y_continuous(labels = function(x) scales::percent(abs(x))) +
    coord_flip() +
    labs(title = sss_wrap_title(title), subtitle = sss_wrap_subtitle(subtitle),
         caption = sss_caption_note(sum(tab$N), pop_label)) +
    theme_sss(horizontal = TRUE) +
    theme(legend.position = "top", legend.justification = "left")
  
  save_plot(p, filename, height = max(4, 0.45 * nrow(tab) + 1.8))
}

# ══════════════════════════════════════════════════════════════════
#  FACETED TOP-N — top-N items by group (small multiples, e.g.,
#  most frequent job titles for each activity profile)
# ══════════════════════════════════════════════════════════════════
save_facet_topn <- function(df, groupvar, itemvar, n_top, title, filename,
                            subtitle = NULL, group_order = NULL,
                            wrap_width = 28, pop_label = "All respondents") {
  dd <- df %>% filter(!is.na(.data[[groupvar]]), !is.na(.data[[itemvar]]))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  tab <- dd %>%
    count(.data[[groupvar]], .data[[itemvar]], name = "N")
  names(tab)[1:2] <- c(".grp", ".item")
  
  tab <- tab %>%
    group_by(.grp) %>%
    slice_max(N, n = n_top, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(.item = stringr::str_wrap(as.character(.item), width = wrap_width))
  
  if (!is.null(group_order)) tab <- tab %>% mutate(.grp = factor(.grp, levels = group_order))
  
# Local ordering within each group, without a tidytext dependency.
  tab <- tab %>%
    mutate(.item_ord = paste(.grp, .item, sep = "___")) %>%
    mutate(.item_ord = forcats::fct_reorder(.item_ord, N))
  
  p <- ggplot(tab, aes(x = .item_ord, y = N)) +
    geom_col(fill = sss_blue, width = 0.65) +
    geom_text(aes(label = N), hjust = -0.3, size = 3, color = sss_grey_text) +
    coord_flip(clip = "off") +
    scale_x_discrete(labels = function(x) sub("___.*$", "", gsub("^[^_]*___", "", x))) +
    facet_wrap(vars(.grp), scales = "free_y", ncol = 2,
               labeller = ggplot2::label_wrap_gen(width = 20)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
    labs(title = sss_wrap_title(title), subtitle = sss_wrap_subtitle(subtitle),
         caption = sss_caption_note(nrow(dd), pop_label)) +
    theme_sss(horizontal = TRUE) +
    theme(strip.background = element_rect(fill = sss_blue_dark, color = NA),
          strip.text = element_text(color = "white", face = "bold", size = 9))
  
  n_facets <- length(unique(tab$.grp))
  save_plot(p, filename, width = 10, height = max(5, ceiling(n_facets/2) * 3))
}

# ══════════════════════════════════════════════════════════════════
#  STACKED 100% BAR — categorical distribution within each group
#  (for example education by sector); useful when categories
#  are mutually exclusive and sum to 100% within groups.
# ══════════════════════════════════════════════════════════════════
save_stacked_100_bar <- function(df, groupvar, catvar, title, filename,
                                 subtitle = NULL, group_order = NULL,
                                 cat_order = NULL, min_n = GROUP_MIN_N,
                                 pop_label = "All respondents") {
  dd <- df %>% filter(!is.na(.data[[groupvar]]), !is.na(.data[[catvar]]))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  tab <- dd %>% count(.data[[groupvar]], .data[[catvar]], name = "n")
  names(tab)[1:2] <- c(".grp", ".cat")
  
  grp_n <- tab %>% group_by(.grp) %>% summarise(N = sum(n), .groups = "drop")
  tab <- tab %>% left_join(grp_n, by = ".grp") %>% filter(N >= min_n) %>%
    mutate(pct = n / N)
  
  if (nrow(tab) == 0) return(invisible(NULL))
  
  if (!is.null(group_order)) tab <- tab %>% mutate(.grp = factor(.grp, levels = group_order))
  if (!is.null(cat_order))   tab <- tab %>% mutate(.cat = factor(.cat, levels = cat_order))
  
# Legend labels are wrapped over several lines rather than
# allowed to extend beyond the figure boundary.
  cat_labels <- setNames(
    stringr::str_wrap(levels(factor(tab$.cat)), width = 22),
    levels(factor(tab$.cat))
  )
  n_cat <- length(cat_labels)
  
  p <- ggplot(tab, aes(x = .grp, y = pct, fill = .cat)) +
    geom_col(width = 0.65, color = sss_bg, linewidth = 0.4) +
    coord_flip() +
    scale_y_continuous(labels = scales::percent_format(), expand = expansion(mult = c(0, 0.02))) +
    scale_fill_brewer(palette = "Blues", direction = -1, name = NULL, labels = cat_labels) +
    labs(title = sss_wrap_title(title), subtitle = sss_wrap_subtitle(subtitle),
         caption = sss_caption_note(sum(grp_n$N), pop_label)) +
    theme_sss(horizontal = TRUE) +
    theme(legend.position = "bottom", legend.text = element_text(size = 8.5),
          legend.key.size = unit(3.5, "mm")) +
    guides(fill = guide_legend(nrow = ceiling(n_cat / 3), byrow = TRUE))
  
  save_plot(p, filename, height = max(4.5, 0.5 * length(unique(tab$.grp)) + 0.35 * ceiling(n_cat / 3) + 2.2))
}



# ══════════════════════════════════════════════════════════════════
# SALARY DISTRIBUTIONS
# ══════════════════════════════════════════════════════════════════
# The questionnaire observes salary BANDS, not exact salaries.
# We therefore keep two distinct views:
#   1) observed declared bands (no FTE transformation), and
#   2) an approximate continuous 100%-FTE distribution based on each
#      respondent's band midpoint and individual work rate.
#
# `salary_fte_mid` is a point estimate. `salary_fte_low` and
# `salary_fte_high` retain the transformed interval whenever the original
# band bound is known.

# Salary label: the open-ended top band is approximated by 205 000 (midpoint
# assumption); any value equal to it must be reported as ">= 200 000".
salary_label <- function(x) {
  ifelse(is.na(x), NA_character_,
         ifelse(x >= 204999, "\u2265 200 000",
                format(round(x), big.mark = " ", scientific = FALSE, trim = TRUE)))
}

salary_fte_stats <- function(df) {
  x <- df$salary_fte_mid
  x <- x[!is.na(x) & is.finite(x)]
  if (length(x) == 0) {
    return(list(n = 0L, q1 = NA_real_, median = NA_real_, q3 = NA_real_))
  }
  list(
    n = length(x),
    q1 = unname(quantile(x, 0.25)),
    median = median(x),
    q3 = unname(quantile(x, 0.75))
  )
}

save_salary_band_distribution <- function(df, title, filename,
                                          subtitle = NULL,
                                          pop_label = "All respondents") {
  dd <- df %>% filter(!is.na(salary_band))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  tab <- dd %>%
    count(salary_band, .drop = FALSE, name = "n") %>%
    filter(n > 0) %>%
    mutate(pct = n / sum(n))
  
  p <- ggplot(tab, aes(x = salary_band, y = n)) +
    geom_col(fill = sss_blue, width = 0.72) +
    geom_text(aes(label = paste0(n, " (", scales::percent(pct, accuracy = 0.1), ")")),
              vjust = -0.5, size = 3.1, color = sss_grey_text) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
    labs(
      title = sss_wrap_title(title, width_in = 12),
      subtitle = sss_wrap_subtitle(subtitle, width_in = 12),
      caption = sss_caption_note(nrow(dd), pop_label),
      x = "Declared gross annual salary band (CHF)", y = "Respondents"
    ) +
    theme_sss(horizontal = FALSE) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
          plot.margin = margin(18, 22, 42, 18))
  
  save_plot(p, filename, width = 12, height = 7)
}

save_salary_fte_distribution <- function(df, title, filename,
                                         subtitle = NULL,
                                         binwidth = 10000,
                                         pop_label = "All respondents") {
  dd <- df %>% filter(!is.na(salary_fte_mid), is.finite(salary_fte_mid))
  if (nrow(dd) == 0) return(invisible(NULL))
  
  st <- salary_fte_stats(dd)
  fmt_chf <- function(x) paste0("CHF ", format(round(x), big.mark = "'", scientific = FALSE))
  
  note <- paste0(
    "Midpoint-based FTE estimate: median = ", salary_label(st$median),
    " (Q1-Q3: ", salary_label(st$q1), " - ", salary_label(st$q3), ")."
  )
  full_subtitle <- paste0(
    subtitle %||% "",
    if (!is.null(subtitle) && nzchar(subtitle)) " — " else "",
    note
  )
  
  p <- ggplot(dd, aes(x = salary_fte_mid)) +
    geom_histogram(binwidth = binwidth, boundary = 0,
                   fill = sss_blue, color = sss_bg, linewidth = 0.4) +
    geom_vline(xintercept = st$median, linetype = "dotted", linewidth = 0.9,
               color = sss_blue_dark) +
    labs(
      title = sss_wrap_title(title, width_in = 11),
      subtitle = sss_wrap_subtitle(full_subtitle, width_in = 11),
      caption = paste0(
        sss_caption_note(nrow(dd), pop_label),
        " | Dotted line = approximate median. ",
        "FTE = salary-band midpoint / work rate × 100."
      ),
      x = "Approximate full-time-equivalent salary (CHF)", y = "Respondents"
    ) +
    scale_x_continuous(labels = scales::label_number(big.mark = "'")) +
    theme_sss(horizontal = FALSE)
  
  save_plot(p, filename, width = 11, height = 6.5)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
# ══════════════════════════════════════════════════════════════════
#  CONTINUING EDUCATION — multi-response categorical heatmap
#  Each cell is % of RESPONDENTS in the group, NOT % of answer ticks.
#  All 7 original categories and "No response" are retained.
# ══════════════════════════════════════════════════════════════════
save_ce_group_heatmap <- function(df, groupvar, title, filename,
                                  subtitle = NULL, min_n = GROUP_MIN_N) {
  group <- as.character(df[[groupvar]])
  keep <- !is.na(group) & nzchar(group)
  group_n <- table(group[keep])
  included <- names(group_n)[group_n >= min_n]
  if (!length(included)) return(invisible(NULL))
  labels <- c(continuous_education_levels, "No response")
  data <- do.call(rbind, lapply(included, function(g) {
    d <- df[keep & group == g, , drop = FALSE]
    n <- nrow(d)
    counts <- vapply(labels, function(label) {
      sum(vapply(d$cont_selected, function(sel) label %in% sel, logical(1)))
    }, integer(1))
    data.frame(.group = g, .type = labels,
               .share = counts / n, .label = sprintf("%.0f%%", 100 * counts / n),
               stringsAsFactors = FALSE)
  }))
  data$.group <- factor(data$.group, levels = rev(included))
  data$.type <- factor(data$.type, levels = labels)
  p <- ggplot2::ggplot(data, ggplot2::aes(x = .type, y = .group, fill = .share)) +
    ggplot2::geom_tile(color = "white", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = .label), size = 3) +
    ggplot2::scale_fill_gradient(low = "#eaf2fa", high = sss_blue_dark,
                                 limits = c(0, 1), labels = scales::percent, name = "Share") +
    ggplot2::labs(title = sss_wrap_title(title),
                  subtitle = sss_wrap_subtitle(paste0(subtitle %||% "",
                      " Each cell is a share of respondents; categories may overlap.")),
                  x = NULL, y = NULL,
                  caption = sss_caption_note(sum(as.integer(group_n[included])))) +
    theme_sss(horizontal = TRUE) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1),
                   panel.grid = ggplot2::element_blank())
  save_plot(p, filename, width = 12, height = max(4.5, 0.48 * length(included) + 2.8))
  invisible(NULL)
}


# ══════════════════════════════════════════════════════════════════
#  Salary work-canton grouping for publication (Chapter 7)
#  Keep cantons with at least min_n usable FTE salaries, and pool every
#  smaller canton in a single residual group. Statistics on the residual
#  group must be recomputed from the individual salary FTE estimates.
# ══════════════════════════════════════════════════════════════════
pool_small_salary_cantons <- function(df, min_n = GROUP_MIN_N) {
  if (!all(c("dmwork", "salary_fte_mid") %in% names(df))) {
    stop("pool_small_salary_cantons: dmwork / salary_fte_mid columns missing")
  }
  canton <- as.character(df$dmwork)
  keep <- !is.na(canton) & canton != "" &
    !(canton %in% c("I do not work", "Not in Switzerland")) &
    !is.na(df$salary_fte_mid) & is.finite(df$salary_fte_mid)
  dd <- df[keep, , drop = FALSE]
  if (!nrow(dd)) return(dd)

  canton <- as.character(dd$dmwork)
  canton_counts <- table(canton)
  small_cantons <- names(canton_counts)[canton_counts < min_n]
  group <- ifelse(canton %in% small_cantons, "Other cantons", canton)

  # Named cantons in descending order of their *individual-level* median;
  # the pooled residual is placed last, irrespective of its median.
  named <- group != "Other cantons"
  named_medians <- tapply(dd$salary_fte_mid[named], group[named], median)
  named_order <- names(sort(named_medians, decreasing = TRUE))
  display_order <- c(named_order,
                     if (length(small_cantons)) "Other cantons")
  dd$work_canton_group <- factor(group, levels = rev(display_order))

  # Retain metadata for the subtitle/caption in both tables and figures.
  attr(dd, "pooled_cantons") <- small_cantons
  attr(dd, "n_pooled") <- sum(group == "Other cantons")
  dd
}
