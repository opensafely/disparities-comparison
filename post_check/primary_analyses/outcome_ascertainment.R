library(tidyverse)
library(here)
library(ggplot2)
library(cowplot)
library(scales)
library(RColorBrewer)

ggsave <- function(..., bg = 'white') ggplot2::ggsave(..., bg = bg)
options(scipen = 999)

#create function to import data
import <- function(pathogen, cohort) {
  
  pathogen_title <- case_when(
    pathogen == "rsv" ~ "RSV",
    pathogen == "flu" ~ "Influenza",
    pathogen == "covid" ~ "COVID-19"
  )
  
  df <- read_csv(here::here(
    "post_check", "output", "collated", "descriptive", "over_time",
    paste0(cohort, "_", "counts_over_time_all_monthly_", pathogen, ".csv"))) %>%
    mutate(virus = pathogen_title) %>%
    arrange(month) %>%
    mutate(
      event = case_when(
        str_detect(event, "primary") ~ "Mild",
        str_detect(event, "secondary") ~ "Severe"
      )
    ) %>%
    select(c(month, event,
             cohort_events = n,
             codelist_type, virus)) %>%
    filter(month >= "2016-09-01") %>%
    tidyr::complete(
      month = seq(ymd("2016-09-01"), ymd("2024-08-31"), by = "1 month"),
      event,
      codelist_type,
      virus,
      fill = list(cohort_events = 0)
    ) %>% 
    mutate(
      subset = case_when(
        month >= ymd("2016-09-01") & month <= ymd("2017-09-01") ~ "2016-17",
        month >= ymd("2017-09-01") & month <= ymd("2018-09-01") ~ "2017-18",
        month >= ymd("2018-09-01") & month <= ymd("2019-09-01") ~ "2018-19",
        month >= ymd("2019-09-01") & month <= ymd("2020-09-01") ~ "2019-20",
        month >= ymd("2020-09-01") & month <= ymd("2021-09-01") ~ "2020-21",
        month >= ymd("2021-09-01") & month <= ymd("2022-09-01") ~ "2021-22",
        month >= ymd("2022-09-01") & month <= ymd("2023-09-01") ~ "2022-23",
        month >= ymd("2023-09-01") & month <= ymd("2024-09-01") ~ "2023-24",
      ),
      cohort = cohort
    )
  
  return(df)
  
}

#import data
df_rsv_older_adults <- import("rsv", "older_adults")
df_rsv_adults <- import("rsv", "adults")
df_rsv_children_and_adolescents <- import("rsv", "children_and_adolescents")
df_rsv_infants <- import("rsv", "infants")
df_rsv <- bind_rows(
  df_rsv_older_adults,
  df_rsv_adults,
  df_rsv_children_and_adolescents,
  df_rsv_infants
)

#import data
df_flu_older_adults <- import("flu", "older_adults")
df_flu_adults <- import("flu", "adults")
df_flu_children_and_adolescents <- import("flu", "children_and_adolescents")
df_flu_infants <- import("flu", "infants")
df_flu <- bind_rows(
  df_flu_older_adults,
  df_flu_adults,
  df_flu_children_and_adolescents,
  df_flu_infants
)

#import data
df_covid_older_adults <- import("covid", "older_adults")
df_covid_adults <- import("covid", "adults")
df_covid_children_and_adolescents <- import("covid", "children_and_adolescents")
df_covid_infants <- import("covid", "infants")
df_covid <- bind_rows(
  df_covid_older_adults,
  df_covid_adults,
  df_covid_children_and_adolescents,
  df_covid_infants
)

#combine all viruses
df_check <- bind_rows(
  df_rsv,
  df_flu,
  df_covid
) %>%
  filter(codelist_type == "specific") %>% 
  select(event, virus, cohort, cohort_events) %>%
  group_by(across(c(event, virus))) %>% 
  mutate(
    total_events = sum(cohort_events)
  ) %>% 
  group_by(across(c(event, virus, cohort))) %>% 
  mutate(
    perc_burden = (sum(cohort_events)/total_events)*100,
    cohort = factor(cohort, levels = c("older_adults", "adults", "children_and_adolescents", "infants"),
                    labels = c("Older Adults", "Adults", "Children and Young People", "Infants"),
                    ordered = T)
  ) %>% 
  ungroup() %>%
  select(-c(cohort_events, total_events)) %>%
  unique()
df_all <- bind_rows(
  df_rsv,
  df_flu,
  df_covid
) %>%
  filter(codelist_type == "specific") %>% 
  group_by(across(c(subset, month, event, virus))) %>% 
  mutate(
    total_events = sum(cohort_events)
  ) %>% 
  group_by(across(c(subset, month, event, virus, cohort))) %>% 
  mutate(
    perc_burden = cohort_events/total_events,
    cohort = factor(cohort, levels = c("older_adults", "adults", "children_and_adolescents", "infants"),
                    labels = c("Older Adults", "Adults", "Children and Young People", "Infants"),
                    ordered = T)
  ) %>% 
  ungroup() %>% 
  select(
    subset, month, event, virus, total_events, cohort, cohort_events, perc_burden
  )

cohort_colours <- setNames(
  RColorBrewer::brewer.pal(4, "Set2"),
  c("Older Adults", "Adults", "Children and Young People", "Infants")
)
cohort_levels <- names(cohort_colours)
Y_AXIS_EXPAND <- 0.08    # top buffer above monthly counts
Y_LABEL_SPACING <- 3     # multiplier on gap between % labels (>1 = further apart)
Y_LABEL_EXPAND <- 0.06   # vertical band used to space % labels
Y_LABEL_TOP_SHIFT <- 0.06  # shift % labels down from the panel top
BURDEN_BAR_WIDTH_DAYS <- 25  # monthly bars on date axis (default ~25 days)
BURDEN_LABEL_X_OFFSET_DAYS <- 30  # nudge burden % labels left from bar edge

virus_row_colours <- setNames(
  scales::seq_gradient_pal("#F05039", "#1F449c", "Lab")(c(2 / 8, 3 / 8, 5 / 8)),
  c("RSV", "Influenza", "COVID-19")
)

COVID_DISRUPTION_LABEL <- "COVID-19 related disruption"
COVID_DISRUPTION_FILL <- "grey85"
COVID_DISRUPTION_ALPHA <- 0.5
COVID_DISRUPTION_PERIOD <- tibble::tibble(
  xmin = ymd("2020-03-01"),
  xmax = ymd("2022-03-01")
)
RSV_RATE_BREAK_YMIN <- 0.1
RSV_RATE_BREAK_YMAX <- 100
LOG_RATE_BOTTOM_BUFFER <- 10^0.25
# Extra bottom buffer for RSV (severe panel points sit near 0.1)
RSV_RATE_BOTTOM_BUFFER <- 10^0.6
# Log-space buffer below/above labelled breaks so points/labels aren't clipped
RSV_RATE_YMIN <- RSV_RATE_BREAK_YMIN / RSV_RATE_BOTTOM_BUFFER
RSV_RATE_TOP_BUFFER <- 10^0.55
RSV_RATE_YMAX <- RSV_RATE_BREAK_YMAX * RSV_RATE_TOP_BUFFER
FLU_RATE_SHADE_YMIN <- 0.01
FLU_RATE_TOP_BUFFER <- 10^0.45
PATHOGEN_STRIP_SIZE <- 12

build_covid_disruption_shading <- function(
    virus_levels,
    event_levels,
    panel_levels = NULL,
    rate_ymins = NULL
) {
  shade_viruses <- intersect(c("RSV", "Influenza"), as.character(virus_levels))
  if (length(shade_viruses) == 0L) {
    return(tibble::tibble())
  }

  facets <- tidyr::expand_grid(
    virus = factor(shade_viruses, levels = virus_levels),
    event = factor(event_levels, levels = event_levels)
  )
  if (!is.null(panel_levels)) {
    facets <- tidyr::expand_grid(
      facets,
      panel_type = factor(panel_levels, levels = panel_levels)
    )
  }

  out <- tidyr::expand_grid(facets, COVID_DISRUPTION_PERIOD)
  # Avoid -Inf: dropped under log y and some free-y facet scales
  if ("panel_type" %in% names(out)) {
    ymin_lookup <- tibble::tibble(
      virus = factor(names(rate_ymins), levels = virus_levels),
      rate_ymin = unname(rate_ymins)
    )
    out <- out %>%
      left_join(ymin_lookup, by = "virus") %>%
      mutate(
        ymin = dplyr::case_when(
          panel_type != "Rate" ~ 0,
          !is.na(rate_ymin) ~ rate_ymin,
          TRUE ~ 1e-6
        ),
        ymax = Inf
      ) %>%
      select(-rate_ymin)
  } else {
    out <- out %>% mutate(ymin = 0, ymax = Inf)
  }
  out
}

rate_y_breaks <- function(x) {
  x <- range(x, 0, na.rm = TRUE)
  sort(unique(c(0, scales::extended_breaks()(x))))
}

load_rates_season_all <- function() {
  cohort_ids <- c("older_adults", "adults", "children_and_adolescents", "infants")

  purrr::map_dfr(cohort_ids, function(cohort) {
    readr::read_csv(
      here::here(
        "post_check", "output", "collated", "descriptive",
        paste0(cohort, "_rates_primary_collated.csv")
      ),
      show_col_types = FALSE
    ) %>%
      dplyr::filter(
        .data$Characteristic == "Total",
        .data$Group == "All",
        .data$investigation_type == "primary"
      ) %>%
      dplyr::mutate(
        cohort = factor(
          cohort,
          levels = cohort_ids,
          labels = cohort_levels,
          ordered = TRUE
        ),
        virus = dplyr::case_when(
          stringr::str_detect(.data$Outcome, "^RSV") ~ "RSV",
          stringr::str_detect(.data$Outcome, "^Flu") ~ "Influenza",
          stringr::str_detect(.data$Outcome, "^COVID") ~ "COVID-19",
          TRUE ~ NA_character_
        ),
        event = dplyr::if_else(
          stringr::str_detect(.data$Outcome, "Mild"),
          "Mild",
          "Severe"
        ),
        subset = stringr::str_replace(.data$subset, "_", "-")
      ) %>%
      dplyr::mutate(
        month = lubridate::ymd(
          paste0(
            as.integer(stringr::str_sub(.data$subset, 1, 4)) + 1L,
            "-02-01"
          )
        ),
        rate_1000_py_midpoint10_derived = .data$Rate_Midpoint10_Derived
      ) %>%
      dplyr::filter(!is.na(.data$virus))
  })
}

rates_season_all <- load_rates_season_all()

subset_cohort_levels <- function(keep_cohorts) {
  intersect(cohort_levels, keep_cohorts)
}

subset_cohort_colours <- function(keep_cohorts) {
  cohort_colours[subset_cohort_levels(keep_cohorts)]
}

subset_df_all <- function(keep_cohorts) {
  lvls <- subset_cohort_levels(keep_cohorts)
  df_all %>%
    filter(as.character(.data$cohort) %in% lvls) %>%
    mutate(cohort = factor(as.character(.data$cohort), levels = lvls, ordered = TRUE)) %>%
    group_by(.data$subset, .data$month, .data$event, .data$virus) %>%
    mutate(
      total_events = sum(.data$cohort_events),
      perc_burden = dplyr::if_else(
        .data$total_events > 0,
        .data$cohort_events / .data$total_events,
        NA_real_
      )
    ) %>%
    ungroup()
}

subset_df_check <- function(keep_cohorts) {
  lvls <- subset_cohort_levels(keep_cohorts)
  df_check %>%
    filter(as.character(.data$cohort) %in% lvls) %>%
    mutate(cohort = factor(as.character(.data$cohort), levels = lvls, ordered = TRUE)) %>%
    group_by(.data$event, .data$virus) %>%
    mutate(perc_burden = .data$perc_burden / sum(.data$perc_burden) * 100) %>%
    ungroup()
}

subset_rates_season <- function(keep_cohorts) {
  lvls <- subset_cohort_levels(keep_cohorts)
  rates_season_all %>%
    filter(as.character(.data$cohort) %in% lvls) %>%
    mutate(cohort = factor(as.character(.data$cohort), levels = lvls, ordered = TRUE))
}

build_burden_labels <- function(
  virus_name,
  plot_data,
  y_axis_expand = Y_AXIS_EXPAND,
  label_spacing = Y_LABEL_SPACING,
  label_expand = Y_LABEL_EXPAND,
  # If TRUE, space % labels evenly in the headroom above the data stack
  labels_in_expand_band = FALSE,
  check_data = df_check,
  label_cohort_levels = cohort_levels,
  count_y_limits = NULL
) {
  event_levels <- c("Mild", "Severe")
  event_labels <- c("Mild" = "Mild", "Severe" = "Severe")
  n_labels <- length(label_cohort_levels)

  virus_plot_data <- plot_data %>%
    filter(.data$virus == virus_name)

  facet_stats <- virus_plot_data %>%
    group_by(event, month) %>%
    summarise(stack_total = sum(cohort_events), .groups = "drop") %>%
    group_by(event) %>%
    summarise(
      facet_ymax = max(.data$stack_total),
      month = max(.data$month[.data$stack_total > 0], na.rm = TRUE),
      .groups = "drop"
    )

  if (!is.null(count_y_limits)) {
    facet_stats <- facet_stats %>%
      left_join(
        count_y_limits %>%
          filter(.data$virus == virus_name) %>%
          select(event, axis_ymax = ymax),
        by = "event"
      )
  } else {
    facet_stats <- facet_stats %>% mutate(axis_ymax = NA_real_)
  }

  check_data %>%
    filter(.data$virus == virus_name) %>%
    mutate(
      event = factor(
        event_labels[.data$event],
        levels = event_levels
      ),
      cohort = factor(.data$cohort, levels = label_cohort_levels),
      label = sprintf("%.1f%%", .data$perc_burden)
    ) %>%
    inner_join(facet_stats, by = "event") %>%
    arrange(event, cohort) %>%
    mutate(
      virus = factor(virus_name, levels = levels(plot_data$virus)),
      rank = as.integer(.data$cohort),
      # Prefer fixed axis limits when provided; otherwise data max + expand
      panel_ymax = dplyr::coalesce(
        .data$axis_ymax,
        .data$facet_ymax * (1 + max(.env$y_axis_expand, .env$label_expand))
      ),
      label_margin = .data$panel_ymax * .env$label_expand,
      label_gap = if (.env$labels_in_expand_band) {
        band_top <- .data$panel_ymax * (1 - Y_LABEL_TOP_SHIFT)
        band_bottom <- .data$facet_ymax +
          (.data$panel_ymax - .data$facet_ymax) * 0.08
        (band_top - band_bottom) / max(n_labels - 1, 1)
      } else {
        (.data$label_margin / max(n_labels - 1, 1)) * .env$label_spacing
      },
      y_anchor = if (.env$labels_in_expand_band) {
        .data$panel_ymax * (1 - Y_LABEL_TOP_SHIFT) - (rank - 1) * label_gap
      } else {
        .data$panel_ymax * (1 - Y_LABEL_TOP_SHIFT) - (rank - 1) * label_gap
      },
      label_x = .data$month - lubridate::days(BURDEN_LABEL_X_OFFSET_DAYS)
    )
}

build_burden_labels_all <- function(
  plot_data,
  y_axis_expand = Y_AXIS_EXPAND,
  label_spacing = Y_LABEL_SPACING,
  label_expand = Y_LABEL_EXPAND,
  check_data = df_check,
  label_cohort_levels = cohort_levels,
  count_y_limits = NULL
) {
  purrr::map_dfr(
    levels(plot_data$virus),
    function(virus_name) {
      build_burden_labels(
        virus_name,
        plot_data,
        y_axis_expand = y_axis_expand,
        label_spacing = label_spacing,
        label_expand = label_expand,
        check_data = check_data,
        label_cohort_levels = label_cohort_levels,
        count_y_limits = count_y_limits
      )
    }
  )
}

stacked <- function(area = FALSE, show_legend = FALSE) {

  # Four-cohort figure: tall headroom so 4 % labels have readable gaps
  all_cohort_expand <- 1.8
  flu_expand <- 2.6

  si_labels <- function(digits, width) {
    f <- label_number(
      accuracy = 10^(-digits),
      scale_cut = cut_si(""),
      drop0trailing = TRUE
    )
    function(x) sprintf(paste0("%", width, "s"), f(x))
  }

  x_scale <- scale_x_date(
    limits = c(ymd("2016-01-01"), ymd("2024-12-31")),
    breaks = seq(ymd("2016-01-01"), ymd("2024-01-01"), by = "1 year"),
    date_labels = "%Y",
    expand = expansion(mult = c(0, 0.04))
  )

  plot_data <- df_all %>%
    mutate(
      virus = factor(
        virus,
        levels = c("RSV", "Influenza", "COVID-19")
      ),
      event = factor(
        event,
        levels = c("Mild", "Severe"),
        labels = c("Mild", "Severe")
      )
    )

  label_data <- purrr::map_dfr(
    levels(plot_data$virus),
    function(virus_name) {
      build_burden_labels(
        virus_name,
        plot_data,
        y_axis_expand = if (identical(virus_name, "Influenza")) {
          flu_expand
        } else {
          all_cohort_expand
        },
        labels_in_expand_band = TRUE
      )
    }
  )
  # Exact panel ceilings so expand isn't diluted by label training
  axis_pad <- label_data %>%
    distinct(virus, event, panel_ymax) %>%
    mutate(month = min(plot_data$month), cohort_events = panel_ymax)

  disruption_shading <- build_covid_disruption_shading(
    levels(plot_data$virus),
    levels(plot_data$event)
  )

  p <- plot_data %>%
    ggplot(aes(x = month, y = cohort_events, fill = cohort, group = cohort)) +
    ggh4x::facet_grid2(
      virus ~ event,
      scales = "free_y",
      independent = "y",
      space = "fixed",
      switch = "y"
    ) +
    theme_bw() +
    x_scale +
    scale_y_continuous(
      labels = si_labels(digits = 1, width = 8),
      expand = expansion(mult = c(0, 0))
    ) +
    labs(x = "", y = "Monthly Cases", fill = "Cohort") +
    scale_fill_manual(values = cohort_colours) +
    scale_color_manual(values = cohort_colours, guide = "none") +
    theme(
      strip.text.x = element_blank(),
      strip.text.y.left = element_text(
        face = "bold",
        size = PATHOGEN_STRIP_SIZE,
        margin = margin(r = -2, l = 0)
      ),
      strip.background = element_blank(),
      strip.placement = "outside",
      strip.switch.pad.grid = unit(0.05, "cm"),
      panel.border = element_blank(),
      axis.line = element_line(color = "black"),
      legend.position = if (show_legend) "top" else "none",
      plot.margin = margin(10, 22, 5.5, 4)
    ) +
    geom_blank(
      data = axis_pad,
      aes(x = month, y = cohort_events),
      inherit.aes = FALSE
    )

  if (nrow(disruption_shading) > 0L) {
    p <- p + geom_rect(
      data = disruption_shading,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = COVID_DISRUPTION_FILL,
      alpha = COVID_DISRUPTION_ALPHA,
      colour = NA
    )
  }

  if (area) {
    p <- p + geom_area(stat = "identity", position = "stack")
  } else {
    p <- p + geom_bar(
      stat = "identity",
      position = "stack",
      width = BURDEN_BAR_WIDTH_DAYS
    )
  }

  p + geom_text(
    data = label_data,
    aes(x = label_x, y = y_anchor, label = label, color = cohort),
    inherit.aes = FALSE,
    hjust = 0,
    size = 2.9,
    fontface = "bold",
    show.legend = FALSE,
    lineheight = 0.9
  )

}

burden_x_scale <- function() {
  scale_x_date(
    limits = c(ymd("2016-01-01"), ymd("2024-12-31")),
    breaks = seq(ymd("2016-01-01"), ymd("2024-01-01"), by = "1 year"),
    date_labels = "%Y",
    expand = expansion(mult = c(0, 0.04))
  )
}

burden_facet_theme <- function(show_legend = FALSE) {
  theme(
    strip.text.x = element_blank(),
    strip.text.y.left = element_text(
      face = "bold",
      size = PATHOGEN_STRIP_SIZE,
      margin = margin(r = -2, l = 0)
    ),
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.switch.pad.grid = unit(0.05, "cm"),
    panel.border = element_blank(),
    axis.line = element_line(color = "black"),
    legend.position = if (show_legend) "top" else "none",
    plot.margin = margin(10, 22, 5.5, 4)
  )
}

stacked_with_rate_facets <- function(
    rate_cohorts,
    area = FALSE,
    show_legend = FALSE,
    plot_df = df_all,
    rate_df = rates_season_all,
    check_df = df_check,
    fill_colours = cohort_colours,
    label_cohort_levels = cohort_levels,
    fill_legend_breaks = names(fill_colours),
    log_rsv_rates = FALSE,
    log_flu_rates = FALSE,
    log_covid_rates = FALSE,
    rsv_rate_pad_mult = 20,
    rsv_rate_break_ymin = NA_real_,
    rsv_rate_break_ymax = NA_real_,
    flu_rate_break_ymax = NA_real_,
    flu_rate_top_buffer = FLU_RATE_TOP_BUFFER,
    rsv_rate_ymax_mult = 1.2,
    rate_label_vjust = NULL,
    linear_rate_bottom_expand = 0,
    count_y_limits = NULL
) {
  virus_levels <- c("RSV", "Influenza", "COVID-19")
  event_levels <- c("Mild", "Severe")
  panel_levels <- c("Rate", "Monthly cases")
  log_rate_viruses <- c(
    if (isTRUE(log_rsv_rates)) "RSV",
    if (isTRUE(log_flu_rates)) "Influenza",
    if (isTRUE(log_covid_rates)) "COVID-19"
  )

  si_labels <- function(digits, width) {
    f <- label_number(
      accuracy = 10^(-digits),
      scale_cut = cut_si(""),
      drop0trailing = TRUE
    )
    function(x) sprintf(paste0("%", width, "s"), f(x))
  }

  plot_data <- plot_df %>%
    mutate(
      virus = factor(virus, levels = virus_levels),
      event = factor(event, levels = c("Mild", "Severe"), labels = event_levels),
      panel_type = factor("Monthly cases", levels = panel_levels)
    )

  rate_data <- rate_df %>%
    filter(
      cohort %in% rate_cohorts,
      codelist_type == "specific"
    ) %>%
    mutate(
      virus = factor(virus, levels = virus_levels),
      event = factor(event, levels = event_levels),
      panel_type = factor("Rate", levels = panel_levels)
    )

  # Log scales cannot represent zeros
  if (length(log_rate_viruses) > 0) {
    rate_data <- rate_data %>%
      mutate(
        rate_1000_py_midpoint10_derived = dplyr::if_else(
          as.character(virus) %in% log_rate_viruses &
            rate_1000_py_midpoint10_derived <= 0,
          NA_real_,
          rate_1000_py_midpoint10_derived
        )
      )
  }

  label_data <- build_burden_labels_all(
    plot_data %>% select(-panel_type),
    check_data = check_df,
    label_cohort_levels = label_cohort_levels,
    count_y_limits = count_y_limits
  ) %>%
    mutate(panel_type = factor("Monthly cases", levels = panel_levels))

  facet_background <- tidyr::expand_grid(
    virus = factor(virus_levels, levels = virus_levels),
    panel_type = factor(panel_levels, levels = panel_levels),
    event = factor(event_levels, levels = event_levels)
  )

  metric_labels <- facet_background %>%
    mutate(
      label = dplyr::case_when(
        panel_type == "Rate" &
          as.character(virus) %in% log_rate_viruses ~
          "Rate per 1,000 PY (log)",
        panel_type == "Rate" ~ "Rate per 1,000 PY",
        TRUE ~ "Monthly cases"
      ),
      x = ymd("2016-02-01"),
      y = Inf
    )

  count_metric_labels <- metric_labels %>% filter(panel_type == "Monthly cases")

  # Shared Mild/Severe rate limits within each pathogen
  rate_limits <- rate_data %>%
    group_by(virus) %>%
    summarise(
      data_max = suppressWarnings(
        max(rate_1000_py_midpoint10_derived, na.rm = TRUE)
      ),
      data_min = suppressWarnings(
        min(rate_1000_py_midpoint10_derived, na.rm = TRUE)
      ),
      .groups = "drop"
    ) %>%
    mutate(
      data_max = dplyr::if_else(is.finite(data_max), data_max, 1),
      data_min = dplyr::if_else(is.finite(data_min), data_min, RSV_RATE_YMIN),
      is_log = as.character(virus) %in% log_rate_viruses,
      ymin = dplyr::case_when(
        virus == "RSV" & is_log & is.finite(rsv_rate_break_ymin) ~
          rsv_rate_break_ymin / RSV_RATE_BOTTOM_BUFFER,
        virus == "RSV" & is_log ~ RSV_RATE_YMIN,
        # Buffer below the lowest point; flu also reaches the shade floor
        virus == "Influenza" & is_log ~
          min(data_min / LOG_RATE_BOTTOM_BUFFER, FLU_RATE_SHADE_YMIN),
        is_log ~ data_min / LOG_RATE_BOTTOM_BUFFER,
        TRUE ~ 0
      ),
      ymax = dplyr::case_when(
        virus == "RSV" & is_log & is.finite(rsv_rate_break_ymax) ~
          rsv_rate_break_ymax * RSV_RATE_TOP_BUFFER,
        # Kids: fixed labelled upper limit of 100 (+ buffer)
        virus == "RSV" & is_log & is.finite(rsv_rate_pad_mult) ~
          RSV_RATE_YMAX,
        # Other: data-driven log headroom
        virus == "RSV" & is_log ~ data_max * rsv_rate_ymax_mult,
        virus == "RSV" ~ data_max * rsv_rate_ymax_mult,
        virus == "Influenza" & is_log & is.finite(flu_rate_break_ymax) ~
          flu_rate_break_ymax * flu_rate_top_buffer,
        virus == "Influenza" & is_log ~ data_max * 6.5,
        is_log ~ data_max * 3,
        TRUE ~ data_max * 1.2
      )
    )

  rate_limit <- function(virus_name, edge = c("ymin", "ymax")) {
    edge <- match.arg(edge)
    val <- rate_limits[[edge]][rate_limits$virus == virus_name]
    if (length(val) == 0L || !is.finite(val)) {
      if (identical(edge, "ymin")) 0 else NA_real_
    } else {
      val
    }
  }

  rate_label_vjust <- if (is.null(rate_label_vjust)) {
    setNames(numeric(), character())
  } else {
    rate_label_vjust
  }
  rate_metric_labels <- metric_labels %>%
    filter(panel_type == "Rate") %>%
    mutate(
      virus_chr = as.character(virus),
      # Keep log-rate labels near the panel top (padded headroom sits below).
      # Smaller vjust = higher on the panel (less offset down from Inf).
      label_vjust = dplyr::case_when(
        virus_chr %in% names(rate_label_vjust) ~
          unname(rate_label_vjust[virus_chr]),
        virus_chr %in% log_rate_viruses ~ 1.15,
        TRUE ~ 2.4
      )
    ) %>%
    select(-virus_chr)

  y_scales <- list()
  if (isTRUE(log_rsv_rates)) {
    y_scales <- c(y_scales, list(
      virus == "RSV" & panel_type == "Rate" ~ scale_y_log10(
        name = NULL,
        labels = label_number(drop0trailing = TRUE),
        breaks = function(x) {
          break_ymin <- if (is.finite(rsv_rate_break_ymin)) {
            rsv_rate_break_ymin
          } else {
            RSV_RATE_BREAK_YMIN
          }
          break_ymax <- if (is.finite(rsv_rate_break_ymax)) {
            rsv_rate_break_ymax
          } else if (is.finite(rsv_rate_pad_mult)) {
            RSV_RATE_BREAK_YMAX
          } else {
            NA_real_
          }
          br <- scales::log_breaks(n = 5)(x)
          br <- br[br >= break_ymin]
          if (is.finite(break_ymax)) {
            br <- br[br <= break_ymax]
            br <- c(br, break_ymax)
          }
          sort(unique(c(break_ymin, br)))
        },
        limits = c(rate_limit("RSV", "ymin"), rate_limit("RSV", "ymax")),
        expand = expansion(mult = c(0, 0)),
        oob = scales::oob_keep
      )
    ))
  }
  if (isTRUE(log_flu_rates)) {
    y_scales <- c(y_scales, list(
      virus == "Influenza" & panel_type == "Rate" ~ scale_y_log10(
        name = NULL,
        labels = label_number(drop0trailing = TRUE),
        breaks = function(x) {
          br <- scales::log_breaks(n = 5)(x)
          if (is.finite(flu_rate_break_ymax)) {
            br <- br[br <= flu_rate_break_ymax]
            br <- c(br, flu_rate_break_ymax)
          }
          sort(unique(c(FLU_RATE_SHADE_YMIN, br)))
        },
        limits = c(
          rate_limit("Influenza", "ymin"),
          rate_limit("Influenza", "ymax")
        ),
        expand = expansion(mult = c(0, 0)),
        oob = scales::oob_keep
      )
    ))
  }
  if (isTRUE(log_covid_rates)) {
    y_scales <- c(y_scales, list(
      virus == "COVID-19" & panel_type == "Rate" ~ scale_y_log10(
        name = NULL,
        labels = label_number(drop0trailing = TRUE),
        breaks = scales::log_breaks(n = 5),
        limits = c(
          rate_limit("COVID-19", "ymin"),
          rate_limit("COVID-19", "ymax")
        ),
        expand = expansion(mult = c(0, 0)),
        oob = scales::oob_keep
      )
    ))
  }
  linear_rate_scale <- function(virus_name) {
    scale_y_continuous(
      name = NULL,
      labels = label_number(drop0trailing = TRUE),
      breaks = rate_y_breaks,
      limits = c(
        rate_limit(virus_name, "ymin"),
        rate_limit(virus_name, "ymax")
      ),
      expand = expansion(mult = c(linear_rate_bottom_expand, 0)),
      oob = scales::oob_keep
    )
  }
  if (!"RSV" %in% log_rate_viruses) {
    y_scales <- c(y_scales, list(
      virus == "RSV" & panel_type == "Rate" ~ linear_rate_scale("RSV")
    ))
  }
  if (!"Influenza" %in% log_rate_viruses) {
    y_scales <- c(y_scales, list(
      virus == "Influenza" & panel_type == "Rate" ~
        linear_rate_scale("Influenza")
    ))
  }
  if (!"COVID-19" %in% log_rate_viruses) {
    y_scales <- c(y_scales, list(
      virus == "COVID-19" & panel_type == "Rate" ~
        linear_rate_scale("COVID-19")
    ))
  }
  count_limit_value <- function(virus_name, event_name) {
    if (is.null(count_y_limits)) {
      return(NA_real_)
    }
    hit <- count_y_limits %>%
      filter(
        as.character(.data$virus) == virus_name,
        as.character(.data$event) == event_name
      )
    if (nrow(hit) == 0L) NA_real_ else hit$ymax[[1]]
  }
  flu_mild_ymax <- count_limit_value("Influenza", "Mild")
  flu_severe_ymax <- count_limit_value("Influenza", "Severe")
  if (is.finite(flu_mild_ymax)) {
    y_scales <- c(y_scales, list(
      virus == "Influenza" & event == "Mild" &
        panel_type == "Monthly cases" ~ scale_y_continuous(
        name = NULL,
        labels = si_labels(digits = 1, width = 8),
        limits = c(0, flu_mild_ymax),
        expand = expansion(mult = c(0, Y_AXIS_EXPAND)),
        oob = scales::oob_keep
      )
    ))
  }
  if (is.finite(flu_severe_ymax)) {
    y_scales <- c(y_scales, list(
      virus == "Influenza" & event == "Severe" &
        panel_type == "Monthly cases" ~ scale_y_continuous(
        name = NULL,
        labels = si_labels(digits = 1, width = 8),
        limits = c(0, flu_severe_ymax),
        expand = expansion(mult = c(0, Y_AXIS_EXPAND)),
        oob = scales::oob_keep
      )
    ))
  }
  y_scales <- c(y_scales, list(
    panel_type == "Monthly cases" ~ scale_y_continuous(
      name = NULL,
      labels = si_labels(digits = 1, width = 8),
      expand = expansion(mult = c(0, Y_AXIS_EXPAND))
    )
  ))

  disruption_rate_ymins <- c(
    RSV = if (isTRUE(log_rsv_rates)) {
      rate_limit("RSV", "ymin")
    } else {
      # Linear RSV: allow shade into bottom expand below 0
      -Inf
    },
    Influenza = if (isTRUE(log_flu_rates)) {
      min(rate_limit("Influenza", "ymin"), FLU_RATE_SHADE_YMIN)
    } else {
      FLU_RATE_SHADE_YMIN
    }
  )
  disruption_shading <- build_covid_disruption_shading(
    virus_levels,
    event_levels,
    panel_levels = panel_levels,
    rate_ymins = disruption_rate_ymins
  )

  p <- ggplot() +
    ggh4x::facet_grid2(
      virus + panel_type ~ event,
      scales = "free_y",
      independent = "y",
      space = "fixed",
      switch = "y",
      labeller = labeller(
        panel_type = as_labeller(c(Rate = "", `Monthly cases` = ""))
      ),
      strip = ggh4x::strip_nested(
        text_y = list(
          element_text(
            face = "bold",
            angle = 90,
            size = PATHOGEN_STRIP_SIZE,
            margin = margin(r = -2, l = 0)
          ),
          element_blank()
        ),
        by_layer_y = TRUE
      )
    ) +
    theme_bw() +
    burden_x_scale() +
    ggh4x::facetted_pos_scales(y = y_scales) +
    labs(x = "", fill = "Cohort") +
    scale_fill_manual(values = fill_colours, breaks = fill_legend_breaks) +
    scale_colour_manual(
      values = fill_colours,
      breaks = rate_cohorts,
      name = ""
    ) +
    guides(
      fill = guide_legend(order = 1),
      colour = guide_legend(order = 2)
    ) +
    burden_facet_theme(show_legend = show_legend) +
    theme(
      panel.spacing.y = unit(0.25, "lines")
    )

  if (nrow(disruption_shading) > 0L) {
    p <- p + geom_rect(
      data = disruption_shading,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = COVID_DISRUPTION_FILL,
      alpha = COVID_DISRUPTION_ALPHA,
      colour = NA
    )
  }

  if (area) {
    p <- p + geom_area(
      data = plot_data,
      aes(x = month, y = cohort_events, fill = cohort, group = cohort),
      stat = "identity",
      position = "stack"
    )
  } else {
    p <- p + geom_bar(
      data = plot_data,
      aes(x = month, y = cohort_events, fill = cohort, group = cohort),
      stat = "identity",
      position = "stack",
      width = BURDEN_BAR_WIDTH_DAYS
    )
  }

  p +
    geom_line(
      data = rate_data,
      aes(
        x = month,
        y = rate_1000_py_midpoint10_derived,
        colour = cohort,
        group = cohort
      ),
      linewidth = 0.55,
      alpha = 0.5
    ) +
    geom_point(
      data = rate_data,
      aes(
        x = month,
        y = rate_1000_py_midpoint10_derived,
        colour = cohort
      ),
      size = 1.2,
      alpha = 0.95
    ) +
    geom_text(
      data = rate_metric_labels,
      aes(x = x, y = y, label = label, vjust = label_vjust),
      inherit.aes = FALSE,
      hjust = 0,
      size = 3
    ) +
    geom_text(
      data = count_metric_labels,
      aes(x = x, y = y, label = label),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 1.1,
      size = 3
    ) +
    geom_text(
      data = label_data,
      aes(x = label_x, y = y_anchor, label = label, color = cohort),
      inherit.aes = FALSE,
      hjust = 0,
      size = 3.2,
      fontface = "bold",
      show.legend = FALSE
    ) +
    ggh4x::force_panelsizes(
      rows = unit(rep(c(0.5, 1), length(virus_levels)), "null"),
      respect = FALSE
    )
}

rate_legend_plot <- function(
    rate_cohorts,
    rate_df = rates_season_all,
    colours = cohort_colours
) {
  rate_df %>%
    filter(
      virus == "RSV",
      cohort %in% rate_cohorts,
      codelist_type == "specific"
    ) %>%
    ggplot(aes(
      x = month,
      y = rate_1000_py_midpoint10_derived,
      colour = cohort,
      group = cohort
    )) +
    geom_line(linewidth = 0.55, alpha = 0.5) +
    geom_point(size = 1.2, alpha = 0.95) +
    scale_colour_manual(
      values = colours,
      breaks = rate_cohorts,
      name = ""
    ) +
    theme_void() +
    theme(legend.position = "top")
}

cohort_fill_legend_plot <- function(
    fill_colours = cohort_colours,
    legend_breaks = names(fill_colours)
) {
  tibble::tibble(
    month = as.Date("2017-01-01"),
    cohort_events = 1,
    cohort = factor(names(fill_colours), levels = names(fill_colours))
  ) %>%
    ggplot(aes(x = month, y = cohort_events, fill = cohort)) +
    geom_col() +
    scale_fill_manual(
      values = fill_colours,
      breaks = legend_breaks,
      name = "Cohort"
    ) +
    theme_void() +
    theme(legend.position = "top")
}

disruption_legend_plot <- function() {
  tibble::tibble(
    x = 1,
    y = 1,
    band = COVID_DISRUPTION_LABEL
  ) %>%
    ggplot(aes(x = x, y = y, fill = band)) +
    geom_tile() +
    scale_fill_manual(
      values = setNames(COVID_DISRUPTION_FILL, COVID_DISRUPTION_LABEL),
      name = ""
    ) +
    guides(
      fill = guide_legend(override.aes = list(alpha = COVID_DISRUPTION_ALPHA))
    ) +
    theme_void() +
    theme(legend.position = "top")
}

assemble_cohort_burden_figure <- function(plot_body, legend_plot) {
  cohort_legend <- cowplot::get_legend(
    legend_plot +
      theme(
        legend.position = "top",
        legend.box = "horizontal",
        legend.justification = "center",
        legend.margin = margin(0, 0, 0, 0),
        legend.box.margin = margin(0, 0, 0, 0)
      )
  )

  disruption_legend <- cowplot::get_legend(
    disruption_legend_plot() +
      theme(
        legend.position = "top",
        legend.box = "horizontal",
        legend.justification = "center",
        legend.margin = margin(0, 0, 0, 0),
        legend.box.margin = margin(0, 0, 0, 0)
      )
  )

  legend <- cowplot::ggdraw() +
    cowplot::draw_grob(cohort_legend, x = 0.38, y = 0.5, hjust = 0.5, vjust = 0.5) +
    cowplot::draw_grob(disruption_legend, x = 0.78, y = 0.5, hjust = 0.5, vjust = 0.5)

  combined <- cowplot::plot_grid(
    legend,
    NULL,
    plot_body,
    ncol = 1,
    rel_heights = c(0.07, 0.02, 1)
  )

  cowplot::ggdraw(combined) +
    cowplot::draw_label(
      "Mild", x = 0.3, y = 0.925, hjust = 0.5, vjust = 0.5,
      fontface = "bold", size = 10
    ) +
    cowplot::draw_label(
      "Severe", x = 0.78, y = 0.925, hjust = 0.5, vjust = 0.5,
      fontface = "bold", size = 10
    )
}

assemble_cohort_burden_with_rates_figure <- function(
    plot_body,
    rate_cohorts,
    fill_colours = cohort_colours,
    rate_df = rates_season_all,
    fill_legend_breaks = names(fill_colours)
) {
  cohort_legend <- cowplot::get_legend(
    cohort_fill_legend_plot(fill_colours, legend_breaks = fill_legend_breaks) +
      theme(
        legend.position = "top",
        legend.box = "horizontal",
        legend.justification = "center",
        legend.margin = margin(0, 0, 0, 0),
        legend.box.margin = margin(0, 0, 0, 0)
      )
  )

  disruption_legend <- cowplot::get_legend(
    disruption_legend_plot() +
      theme(
        legend.position = "top",
        legend.box = "horizontal",
        legend.justification = "center",
        legend.margin = margin(0, 0, 0, 0),
        legend.box.margin = margin(0, 0, 0, 0)
      )
  )

  legend <- cowplot::ggdraw() +
    cowplot::draw_grob(cohort_legend, x = 0.38, y = 0.5, hjust = 0.5, vjust = 0.5) +
    cowplot::draw_grob(disruption_legend, x = 0.78, y = 0.5, hjust = 0.5, vjust = 0.5)

  combined <- cowplot::plot_grid(
    legend,
    NULL,
    plot_body,
    ncol = 1,
    rel_heights = c(0.07, 0.02, 1)
  )

  cowplot::ggdraw(combined) +
    cowplot::draw_label(
      "Mild", x = 0.3, y = 0.925, hjust = 0.5, vjust = 0.5,
      fontface = "bold", size = 10
    ) +
    cowplot::draw_label(
      "Severe", x = 0.78, y = 0.925, hjust = 0.5, vjust = 0.5,
      fontface = "bold", size = 10
    )
}

area <- assemble_cohort_burden_figure(
  stacked(area = TRUE),
  stacked(area = TRUE, show_legend = TRUE)
)

bar <- assemble_cohort_burden_figure(
  stacked(),
  stacked(show_legend = TRUE)
)

out_dir <- here::here("post_check", "plots", "primary_analyses")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  here::here(out_dir, "cohort_burden_over_time_area.png"),
  area,
  width = 10,
  height = 6
)
ggsave(
  here::here(out_dir, "cohort_burden_over_time_bar.png"),
  bar,
  width = 10,
  height = 6
)

bar_adults_rates <- assemble_cohort_burden_with_rates_figure(
  stacked_with_rate_facets(
    c("Older Adults", "Adults"),
    log_rsv_rates = TRUE,
    log_flu_rates = TRUE,
    log_covid_rates = TRUE,
    rsv_rate_pad_mult = NA_real_,
    rsv_rate_break_ymin = 0.01,
    rsv_rate_break_ymax = 0.3,
    flu_rate_break_ymax = 1,
    flu_rate_top_buffer = 10^0.75
  ),
  c("Older Adults", "Adults")
)

kids_flu_count_limits <- tibble::tribble(
  ~virus, ~event, ~ymax,
  "Influenza", "Mild", 2000,
  "Influenza", "Severe", 2500
)

bar_children_rates <- assemble_cohort_burden_with_rates_figure(
  stacked_with_rate_facets(
    c("Infants", "Children and Young People"),
    log_rsv_rates = TRUE,
    log_flu_rates = TRUE,
    log_covid_rates = TRUE,
    rsv_rate_pad_mult = 20,
    count_y_limits = kids_flu_count_limits
  ),
  c("Infants", "Children and Young People")
)

ggsave(
  here::here(out_dir, "cohort_burden_over_time_overlay_rates_adults_older_adults.png"),
  bar_adults_rates,
  width = 10,
  height = 9
)
ggsave(
  here::here(out_dir, "cohort_burden_over_time_overlay_rates_infants_children.png"),
  bar_children_rates,
  width = 10,
  height = 9
)

assemble_grouped_burden_with_rates_figure <- function(
    keep_cohorts,
    log_rsv_rates = FALSE,
    log_flu_rates = FALSE,
    log_covid_rates = FALSE,
    rsv_rate_pad_mult = 20,
    rsv_rate_break_ymin = NA_real_,
    rsv_rate_break_ymax = NA_real_,
    flu_rate_break_ymax = NA_real_,
    flu_rate_top_buffer = FLU_RATE_TOP_BUFFER,
    rsv_rate_ymax_mult = 1.2,
    rate_label_vjust = NULL,
    linear_rate_bottom_expand = 0,
    count_y_limits = NULL
) {
  plot_df <- subset_df_all(keep_cohorts)
  check_df <- subset_df_check(keep_cohorts)
  rate_df <- subset_rates_season(keep_cohorts)
  fill_colours <- subset_cohort_colours(keep_cohorts)
  label_cohort_levels <- subset_cohort_levels(keep_cohorts)

  assemble_cohort_burden_with_rates_figure(
    stacked_with_rate_facets(
      keep_cohorts,
      plot_df = plot_df,
      rate_df = rate_df,
      check_df = check_df,
      fill_colours = fill_colours,
      label_cohort_levels = label_cohort_levels,
      fill_legend_breaks = keep_cohorts,
      log_rsv_rates = log_rsv_rates,
      log_flu_rates = log_flu_rates,
      log_covid_rates = log_covid_rates,
      rsv_rate_pad_mult = rsv_rate_pad_mult,
      rsv_rate_break_ymin = rsv_rate_break_ymin,
      rsv_rate_break_ymax = rsv_rate_break_ymax,
      flu_rate_break_ymax = flu_rate_break_ymax,
      flu_rate_top_buffer = flu_rate_top_buffer,
      rsv_rate_ymax_mult = rsv_rate_ymax_mult,
      rate_label_vjust = rate_label_vjust,
      linear_rate_bottom_expand = linear_rate_bottom_expand,
      count_y_limits = count_y_limits
    ),
    keep_cohorts,
    fill_colours = fill_colours,
    rate_df = rate_df,
    fill_legend_breaks = keep_cohorts
  )
}

bar_adult_pop_rates <- assemble_grouped_burden_with_rates_figure(
  c("Older Adults", "Adults"),
  log_rsv_rates = TRUE,
  log_flu_rates = TRUE,
  log_covid_rates = TRUE,
  rsv_rate_pad_mult = NA_real_,
  rsv_rate_break_ymin = 0.01,
  rsv_rate_break_ymax = 0.3,
  flu_rate_break_ymax = 1,
  flu_rate_top_buffer = 10^0.75
)

bar_kid_pop_rates <- assemble_grouped_burden_with_rates_figure(
  c("Infants", "Children and Young People"),
  log_rsv_rates = TRUE,
  log_flu_rates = TRUE,
  log_covid_rates = TRUE,
  rsv_rate_pad_mult = 20,
  count_y_limits = kids_flu_count_limits
)

ggsave(
  here::here(out_dir, "cohort_burden_over_time_overlay_rates_adult_pop.png"),
  bar_adult_pop_rates,
  width = 10,
  height = 9
)
ggsave(
  here::here(out_dir, "cohort_burden_over_time_overlay_rates_kid_pop.png"),
  bar_kid_pop_rates,
  width = 10,
  height = 9
)

## rates per 1000 person years in each cohort over time

source(here::here("post_check", "functions", "forest_over_time.R"))

CONDENSED_RATES_FIG_WIDTH <- 8.5
CONDENSED_RATES_FIG_HEIGHT <- 8.5

PATHOGEN_RATE_COLOURS <- setNames(
  scales::seq_gradient_pal("#F05039", "#1F449c", "Lab")(c(2 / 8, 3 / 8, 5 / 8)),
  c("rsv", "flu", "covid")
)

load_cohort_total_rates <- function(cohort) {
  readr::read_csv(
    here::here(
      "post_check", "output", "collated", "descriptive",
      paste0(cohort, "_rates_primary_collated.csv")
    ),
    show_col_types = FALSE
  ) %>%
    dplyr::filter(
      .data$Characteristic == "Total",
      .data$Group == "All",
      .data$investigation_type == "primary"
    ) %>%
    dplyr::mutate(
      pathogen = dplyr::case_when(
        stringr::str_detect(.data$Outcome, "^RSV") ~ "rsv",
        stringr::str_detect(.data$Outcome, "^Flu") ~ "flu",
        stringr::str_detect(.data$Outcome, "^COVID") ~ "covid",
        TRUE ~ NA_character_
      ),
      outcome_type = dplyr::if_else(
        stringr::str_detect(.data$Outcome, "Mild"),
        "Mild",
        "Severe"
      ),
      year = as.integer(stringr::str_extract(.data$subset, "^[0-9]{4}")),
      season_label = stringr::str_replace(.data$subset, "_", "-")
    ) %>%
    dplyr::filter(!is.na(.data$pathogen), !is.na(.data$year))
}

season_x_breaks <- function(pathogen) {
  if (identical(pathogen, "covid")) {
    2019:2023
  } else {
    2016:2023
  }
}

prepare_total_rates_plot_data <- function(rates_df, pathogen, codelist_type) {
  rates_df %>%
    dplyr::filter(
      .data$pathogen == !!pathogen,
      .data$codelist_type == !!codelist_type
    ) %>%
    dplyr::filter(.data$year %in% season_x_breaks(pathogen)) %>%
    dplyr::mutate(
      outcome_type = factor(.data$outcome_type, levels = c("Mild", "Severe")),
      season_label = factor(
        .data$season_label,
        levels = paste0(
          season_x_breaks(pathogen), "-",
          stringr::str_sub(as.character(season_x_breaks(pathogen) + 1L), 3, 4)
        )
      )
    )
}

total_rates_season_panel <- function(plot_data, pathogen) {
  if (nrow(plot_data) == 0) {
    return(ggplot2::ggplot() + ggplot2::theme_void())
  }

  x_breaks <- season_x_breaks(pathogen)
  line_colour <- unname(PATHOGEN_RATE_COLOURS[[pathogen]])

  p <- plot_data %>%
    ggplot2::ggplot(
      ggplot2::aes(
        x = .data$year,
        y = .data$Rate_Midpoint10_Derived,
        group = .data$outcome_type
      )
    ) +
    ggplot2::geom_line(colour = line_colour, linewidth = 0.45) +
    ggplot2::geom_point(colour = line_colour, size = FOREST_POINT_SIZE) +
    ggplot2::scale_x_continuous(
      breaks = x_breaks,
      labels = paste0(
        x_breaks, "-",
        stringr::str_sub(as.character(x_breaks + 1L), 3, 4)
      ),
      expand = ggplot2::expansion(mult = c(0.08, 0.08))
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_number(drop0trailing = TRUE),
      expand = ggplot2::expansion(mult = c(0.06, 0.06))
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Rate per 1000 person-years"
    ) +
    ggplot2::theme_bw(base_size = FOREST_BASE_SIZE) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = FOREST_AXIS_TEXT_X_SIZE),
      axis.text.y = ggplot2::element_text(size = FOREST_AXIS_TEXT_Y_SIZE),
      panel.border = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = "black"),
      strip.background = ggplot2::element_blank(),
      strip.text.x = ggplot2::element_blank(),
      panel.spacing.x = ggplot2::unit(
        if (identical(pathogen, "covid")) 8.3 else 0.18,
        "lines"
      ),
      plot.margin = ggplot2::margin(
        5.5, if (identical(pathogen, "covid")) 1 else 4, 5.5, 2.5
      )
    )

  if (requireNamespace("ggh4x", quietly = TRUE)) {
    p <- p + ggh4x::facet_grid2(
      . ~ outcome_type,
      scales = "free_y",
      space = "fixed",
      axes = "y"
    )
  } else {
    p <- p + ggplot2::facet_grid(. ~ outcome_type, scales = "free_y", space = "fixed")
  }

  p
}

assemble_condensed_total_rates_figure <- function(rsv_plot, flu_plot, covid_plot) {
  pathogen_label <- function(label) {
    cowplot::ggdraw() +
      cowplot::draw_label(
        label,
        x = 0.55,
        y = 0.5,
        angle = 90,
        fontface = "bold",
        size = 9
      )
  }

  plots <- cowplot::plot_grid(
    NULL,
    rsv_plot,
    NULL,
    flu_plot,
    NULL,
    covid_plot,
    ncol = 1,
    align = "v",
    axis = "lr",
    rel_heights = c(0.05, 1, -0.02, 1.25, -0.02, 1.35)
  )

  labels <- cowplot::plot_grid(
    NULL,
    pathogen_label("RSV"),
    NULL,
    pathogen_label("Influenza"),
    NULL,
    pathogen_label("COVID-19"),
    ncol = 1,
    rel_heights = c(0.05, 1, -0.02, 1.25, -0.02, 1.35)
  )

  combined <- cowplot::plot_grid(
    labels,
    plots,
    ncol = 2,
    rel_widths = c(0.045, 1)
  )

  cowplot::ggdraw(combined) +
    cowplot::draw_label(
      "Mild", x = 0.30, y = 1, hjust = 0.5, vjust = 1.5,
      fontface = "bold", size = 9
    ) +
    cowplot::draw_label(
      "Severe", x = 0.75, y = 1, hjust = 0.5, vjust = 1.5,
      fontface = "bold", size = 9
    )
}

make_condensed_total_rates_figure <- function(rates_df, codelist_type) {
  assemble_condensed_total_rates_figure(
    total_rates_season_panel(
      prepare_total_rates_plot_data(rates_df, "rsv", codelist_type),
      "rsv"
    ),
    total_rates_season_panel(
      prepare_total_rates_plot_data(rates_df, "flu", codelist_type),
      "flu"
    ),
    total_rates_season_panel(
      prepare_total_rates_plot_data(rates_df, "covid", codelist_type),
      "covid"
    )
  )
}

run_cohort_condensed_total_rates <- function(
    cohort,
    out_root = here::here(
      "post_check", "plots", "primary_analyses", "outcome_ascertainment"
    )
) {
  rates_df <- load_cohort_total_rates(cohort)
  dir.create(out_root, recursive = TRUE, showWarnings = FALSE)

  for (codelist_type in c("specific", "sensitive")) {
    fig <- make_condensed_total_rates_figure(rates_df, codelist_type)
    ggsave(
      here::here(
        out_root,
        paste0(cohort, "_total_rates_by_season_", codelist_type, ".png")
      ),
      fig,
      width = CONDENSED_RATES_FIG_WIDTH,
      height = CONDENSED_RATES_FIG_HEIGHT
    )
  }

  invisible(rates_df)
}

rate_cohorts <- c(
  "older_adults", "adults", "children_and_adolescents",
  "infants", "infants_subgroup"
)

for (cohort in rate_cohorts) {
  message("Running condensed total rates by season: ", cohort)
  tryCatch(
    run_cohort_condensed_total_rates(cohort),
    error = function(e) {
      message(
        "Failed: cohort=", cohort, " :: ", conditionMessage(e)
      )
      NULL
    }
  )
}
