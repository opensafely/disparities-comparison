## =============================================================================
## BMC submission figures
##
## Rebuilds the five manuscript figures with BMC-legal font sizes and saves
## them as LZW-compressed TIFFs in post_check/bmc_submission_figures/.
##
## - Nothing here overwrites existing outputs: the data-preparation part of
##   each original script is re-run with its ggsave()/write_csv() calls
##   skipped, and the plotting code is a modified copy (changes marked "# BMC").
## - Run from the project root (the .Rproj), like the other post_check scripts.
##
## Why these sizes (BMC: 170 mm max width; 225 mm max height for figure AND
## legend; text should be >= 7 pt at final size):
##   * 12 x 18 in figures (seasonality, UpSet) are height-limited: allowing
##     ~35 mm for the legend they print ~190 mm tall, i.e. at ~42% of canvas
##     size, so text must be >= ~17 pt on the canvas.
##   * 15 x 10 in Pearson figure prints 170 mm wide, i.e. at ~45%, so its
##     smallest text (0.8 x base_size) needs base_size >= ~20; 22 gives margin.
##   * methods_fig is not drawn in R (exported from slides): it is only
##     converted here. Its italic labels print at ~6.7 pt and must be enlarged
##     in the source slide (>= 15% larger), then re-exported to
##     post_check/plots/comms/methods_fig.png and this script re-run.
## =============================================================================

library(tidyverse)
library(here)

BMC_TEXT_PT          <- 17                       # theme text, in pt on the canvas
BMC_GEOM_SIZE        <- BMC_TEXT_PT / ggplot2::.pt   # same size for geom_text/annotate (mm)
BMC_UPSET_TEXT_SCALE <- c(2.5, 2.5, 1.25, 1.25, 2.5, 2.75)
#   UpSetR text.scale order: intersection title, intersection ticks,
#   set-size title, set-size ticks (both unused here), set names, bar numbers.
#   UpSetR base sizes are 8.3, 7, -, -, 7 pt and 2.2 mm, giving ~17-21 pt.
PEARSON_BASE_SIZE    <- 22

out_dir <- here::here("post_check", "plots", "bmc_submission_figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

if (capabilities("cairo")) options(bitmapType = "cairo")

## -- helpers ------------------------------------------------------------------

# Evaluate a script's top-level expressions up to (not including) its first
# ggsave() call, skipping any file writes. Returns the environment so the
# prepared data can be used without re-saving anything.
run_until_first_save <- function(path,
                                 skip = c("write_csv", "write.csv", "fwrite",
                                          "saveRDS", "write_rds")) {
  exprs <- parse(path, keep.source = FALSE)
  env <- new.env(parent = globalenv())
  for (e in exprs) {
    fn <- if (is.call(e)) as.character(e[[1]])[1] else ""
    if (identical(fn, "ggsave")) break
    if (fn %in% skip) next
    eval(e, envir = env)
  }
  env
}

# Flatten to white RGB, crop surrounding white space (BMC asks for close
# cropping), leave a 20 px border, and write LZW TIFF at the given dpi.
finalise_tiff <- function(path, dpi, src = path) {
  if (!requireNamespace("magick", quietly = TRUE)) {
    message("magick not installed: ", basename(path),
            " saved without cropping (install.packages('magick') to crop).")
    return(invisible(path))
  }
  img <- magick::image_read(src)
  img <- magick::image_background(img, "white")
  img <- magick::image_flatten(img)
  img <- magick::image_convert(img, type = "TrueColor", colorspace = "sRGB")
  img <- magick::image_trim(img, fuzz = 1)
  img <- magick::image_border(img, "white", "20x20")
  magick::image_write(img, path, format = "tiff", compression = "LZW",
                      density = paste0(dpi, "x", dpi), depth = 8)
  invisible(path)
}

save_bmc <- function(plot, file, width, height, dpi = 300) {
  path <- file.path(out_dir, file)
  ggplot2::ggsave(path, plot, width = width, height = height, units = "in",
                  dpi = dpi, device = "tiff", compression = "lzw", bg = "white")
  finalise_tiff(path, dpi)
}

## =============================================================================
## 1. Seasonality comparison (all cohorts, England)  -- 12 x 18 in
##    source: exploratory_analyses/surveillance/
##            surveillance_comparisons_viz_all_cohorts_england.R (L216-471)
## =============================================================================

sea_env <- run_until_first_save(here::here(
  "post_check", "exploratory_analyses", "surveillance",
  "surveillance_comparisons_viz_all_cohorts_england.R"))
list2env(as.list(sea_env), envir = globalenv())   # df_all, df_surv_mute, rects, cols

plot_combined_bmc <- function(df, pathogen, phenotype) {
  
  coeff_mild <- df_surv_mute %>%
    filter(virus == !!pathogen, event == "Mild",
           codelist_type == !!phenotype) %>%
    select(coeff) %>%
    pull() %>%
    unique()
  
  limits_mild <- df %>%
    filter(virus == !!pathogen, event == "Mild",
           codelist_type == !!phenotype) %>%
    select(ylims) %>%
    pull() %>%
    unique()
  
  coeff_severe <- df_surv_mute %>%
    filter(virus == !!pathogen, event == "Severe",
           codelist_type == !!phenotype) %>%
    select(coeff) %>%
    pull() %>%
    unique()
  
  limits_severe <- df %>%
    filter(virus == !!pathogen, event == "Severe",
           codelist_type == !!phenotype) %>%
    select(ylims) %>%
    pull() %>%
    unique()
  
  surv_filt <- df_surv_mute %>%
    filter(virus == !!pathogen,
           codelist_type == !!phenotype) %>%
    mutate(type = "Surveillance")
  
  all_filt <- df %>%
    filter(virus == !!pathogen,
           codelist_type == !!phenotype) %>%
    mutate(type = "EHR")
  
  df_plot <- bind_rows(
    all_filt,
    surv_filt %>%
      select(-coeff) %>%
      mutate(codelist_type = "surveillance")
  ) %>%
    arrange(month)
  
  my_tag <- function(outcome_type, pathogen, phenotype) {

    tag <- paste0(outcome_type, " ", pathogen, " (",
                  recode(phenotype, specific = "Narrow", sensitive = "Broad"), ")")
    return(tag)

  }
  
  mild <- df_plot %>%
    filter(event == "Mild") %>%
    ggplot() +
    geom_line(aes(x = month, y = total_events, color = virus,
                  linetype = type), linewidth = 1) +
    geom_rect(data = rects, aes(xmin = xmin, xmax = xmax,
                                ymin = ymin, ymax = ymax),
              fill = "grey", alpha = 0.25, col = NA) +
    scale_y_continuous(
      limits = c(0, limits_mild),
      sec.axis = sec_axis(trans = ~./coeff_mild, name = "",
                 labels = label_number(scale_cut = cut_si(""))),
      labels = label_number(scale_cut = cut_si(""))
    ) +
    scale_x_date(date_breaks = "1 years", date_labels = "%Y") + 
    scale_color_manual(values = c(
      "RSV" = cols[1], "Influenza" = cols[2], "COVID-19" = cols[3])) +
    scale_linetype_manual(values = c("EHR" = "solid", "Surveillance" = "11")) +
    labs(x = "", y = "", colour = "Virus",
         linetype = "Data Source") + theme_bw(base_size = 16) +
    theme(legend.position = "none",
          axis.text = element_text(size = BMC_TEXT_PT),          # BMC
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.border = element_blank(),
          axis.line = element_line(color = 'black'))
  
  if (phenotype == "specific") {

    mild <- mild + theme(axis.text.x = element_blank(),
                         axis.ticks.x = element_blank())

  }

  mild <- tag_facet(mild,
                    x = df_plot$month[[1]], y = limits_mild,
                    hjust = 0, vjust = 1,
                    open = "", close = "",
                    fontface = 4,
                    size = BMC_GEOM_SIZE,                              # BMC (was 4)
                    family = "sans",
                    tag_pool = my_tag("Mild", pathogen, phenotype))
  
  severe <- df_plot %>%
    filter(event == "Severe") %>%
    ggplot() +
    geom_line(aes(x = month, y = total_events, color = virus,
                  linetype = type), linewidth = 1) +
    geom_rect(data = rects, aes(xmin = xmin, xmax = xmax,
                                ymin = ymin, ymax = ymax),
              fill = "grey", alpha = 0.25, col = NA) +
    scale_y_continuous(
      limits = c(0, limits_severe),
      sec.axis = sec_axis(trans = ~./coeff_severe, name = "",
                 labels = scales::label_number(scale_cut = cut_si(""))),
      labels = scales::label_number(scale_cut = cut_si(""))
    ) +
    scale_x_date(date_breaks = "1 years", date_labels = "%Y") + 
    scale_color_manual(values = c(
      "RSV" = cols[1], "Influenza" = cols[2], "COVID-19" = cols[3])) +
    scale_linetype_manual(values = c("EHR" = "solid", "Surveillance" = "11")) +
    labs(x = "", y = "", colour = "Virus",
         linetype = "Data Source") + theme_bw(base_size = 16) +
    theme(legend.position = "none",
          axis.text = element_text(size = BMC_TEXT_PT),          # BMC
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.border = element_blank(),
          axis.line = element_line(color = 'black'))
  
    if (phenotype == "specific") {

      severe <- severe + theme(axis.text.x = element_blank(),
                               axis.ticks.x = element_blank())

    }

    severe <- tag_facet(severe,
                        x = df_plot$month[[1]], y = limits_severe,
                        hjust = 0, vjust = 1,
                        open = "", close = "",
                        fontface = 4,
                        size = BMC_GEOM_SIZE,                              # BMC (was 4)
                        family = "sans",
                        tag_pool = my_tag("Severe", pathogen, phenotype))
  
  # # Create a text label grob with the phenotype name
  # label <- ggdraw() + 
  #   draw_label(
  #     str_to_sentence(phenotype),
  #     fontface = "bold", 
  #     size = 8
  #   )
  
  # Combine plots with text label in the middle
  plot_grid(
    mild, 
    #label,  # the text label
    severe, 
    nrow = 1, 
    rel_widths = c(1, 1)
  )
  
}

spec_rsv <- plot_combined_bmc(df_all, "RSV", "specific")
spec_flu <- plot_combined_bmc(df_all, "Influenza", "specific")
spec_covid <- plot_combined_bmc(df_all, "COVID-19", "specific")
sens_rsv <- plot_combined_bmc(df_all, "RSV", "sensitive")
sens_flu <- plot_combined_bmc(df_all, "Influenza", "sensitive")
sens_covid <- plot_combined_bmc(df_all, "COVID-19", "sensitive")

get_legend_bmc <- function(df1, df2) {
  
  surv_filt <- df1 %>%
    mutate(type = "Surveillance")
  
  all_filt <- df2 %>%
    mutate(type = "EHR")
  
  df_plot <- bind_rows(
    all_filt,
    surv_filt %>%
      select(-coeff)
  ) %>%
    arrange(month)
  
  legend <- get_legend(
    df_plot %>%
      filter(virus != "Overall Respiratory Viruses") %>%
      ggplot() +
      geom_line(aes(x = month, y = total_events, color = factor(
        virus, levels = c("RSV", "Influenza", "COVID-19")),
        linetype = factor(type, levels = c("EHR", "Surveillance"))),
        linewidth = 1) +
      scale_color_manual(values = c(
        "RSV" = cols[1], "Influenza" = cols[2], "COVID-19" = cols[3])) +
      scale_linetype_manual(values = c("EHR" = "solid", "Surveillance" = "11")) +
      guides(colour = guide_legend("Virus", order = 1,
                                  override.aes = list(linetype = "solid")),
             linetype = guide_legend("Data Source", order = 2)) +
      theme_bw(base_size = 12) +
      theme(legend.position = "bottom",
            legend.box = "horizontal",
            legend.title = element_text(size = BMC_TEXT_PT),   # BMC
            legend.text = element_text(size = BMC_TEXT_PT))   # BMC (was 10)
  )
  
  return(legend)
  
}

legend <- get_legend_bmc(df_surv_mute, df_all)

plot <- plot_grid(
  plot_grid(spec_rsv, NULL, sens_rsv, nrow = 3, rel_heights = c(0.85, -0.1, 1)),
  NULL,
  plot_grid(spec_flu, NULL, sens_flu, nrow = 3, rel_heights = c(0.85, -0.1, 1)),
  NULL,
  plot_grid(spec_covid, NULL, sens_covid, nrow = 3, rel_heights = c(0.85, -0.1, 1)),
  ncol = 1,
  rel_heights = c(1, -0.05, 1, -0.05, 1),
  label_size = 14
) %>% annotate_figure(
  left = text_grob("Monthly Events Identified", rot = 90, vjust = 1, size = BMC_TEXT_PT),
  right = text_grob("Monthly Surveillance Data", rot = 270, vjust = 1, size = BMC_TEXT_PT),
)

# Dummy data for the grey box
legend_df <- data.frame(
  xmin = 0.2, xmax = 0.4,
  ymin = 0.45, ymax = 0.55
)

transmission_legend <- ggplot() +
  # Grey square box
  geom_rect(data = legend_df,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = "grey", alpha = 0.25, color = NA) +
  # Label to the right
  annotate("text", x = 0.5, y = 0.5,
           label = "Usual Transmission Period (Nov–Mar)",
           hjust = 0, vjust = 0.5, size = BMC_GEOM_SIZE) +   # BMC (was 5)
  xlim(0, 3) + ylim(0, 0.75) +  # Give horizontal space
  theme_void() +
  theme(plot.margin = margin(3, -10, -75, -10))

bottom_row <- plot_grid(
  NULL, transmission_legend, ncol = 2, rel_widths = c(0.25, 0.8)
)

fig_seasonality <- plot_grid(
  legend,
  plot,
  NULL,
  bottom_row,
  ncol = 1,
  rel_heights = c(0.02, 1, -0.025, 0.05)
) %>% annotate_figure(
  # top = text_grob(
  #   "Monthly Counts of RSV, Influenza and COVID-19 in All Cohorts ",
  #   face = "bold", size = 14),
  bottom = text_grob("Year", vjust = -5 * 15 / BMC_TEXT_PT, size = BMC_TEXT_PT)   # BMC (was 15)
)

save_bmc(fig_seasonality, "all_cohorts_seasonality_comparisons_england.tiff",
         width = 12, height = 18)

## =============================================================================
## 2-3. Phenotype sensitivity UpSet plots (older adults, infants) -- 12 x 18 in
##      source: functions/phenotype_upset.R (make_upset L72-91,
##              upset_plot L94-504); exploratory_analyses/phenotype_sensitivity_upset.R
## =============================================================================

# helpers (COMBO_ORDER, UPSET_INTERSECTIONS, relabel_upset_covid,
# overflow_y_labels, ...) and libraries; defines functions only
source(here::here("post_check", "functions", "phenotype_upset.R"))

# -- BMC UpSet layout settings -------------------------------------------------
UPSET_MATRIX_HEIGHT <- 1.5    # was 1   (dot-matrix share of each season row)
UPSET_BAR_HEIGHT    <- 2.25   # was 2.75 (bar-chart share)
UPSET_HEADROOM      <- 1.45   # intersection y-axis max = tallest bar x this (was 1.25)
UPSET_MATRIX_GAP_PT <- 9      # blank space between dot matrix and bar panel (pt; was 4)
TOTAL_HEADROOM      <- 0.50   # Total Cases: extra space above tallest bar
UPSET_TITLE_GAP_MM  <- -2.5   # gap between "Intersection Cases" and tick labels (negative = closer; was 1.5)
UPSET_TITLE_LINEHEIGHT <- 0.9 # line spacing within the two-line title (grid default 1.2)
UPSET_LABEL_VJUST   <- -0.3   # bar-number offset above bar (UpSetR default -1)
LABEL_VJUST_HIGH    <- -1.4   # raised position for a bar number that would collide
STAGGER_MIN_CHARS   <- 4      # neighbouring labels longer than this (together) may collide (was 5)
STAGGER_Y_FRAC      <- 0.35   # ...if their bars are within this fraction of the tallest bar
RAISE_MAX_FRAC      <- 0.7    # labels on bars taller than this fraction of the max are never raised
NUDGE_HJUST         <- 0.25   # sideways push for colliding pairs that cannot be raised (0 = none)
TOTAL_SHIFT_CM      <- 0.7    # move Total Cases panels right by this much (was 0.3); width unchanged
TOTAL_RIGHT_SPACE   <- 14     # pt right of Total Cases panels so end labels are not cut off (was 5.5)
TOTAL_CELL_FRAC     <- 0.17   # share of each Narrow/Broad block given to Total Cases (was 0.20);
                              # the rest widens the matrix + intersection bars. The Total Cases
                              # panel itself keeps its size and position (its right margin
                              # shrinks by the same amount).
COLUMN_GAP          <- 0.04   # space between the Narrow (left) and Broad (right) columns (was 0.01; blocks are 0.8 each)
BLOCK_WIDTH_IN      <- 12 / 1.05 * 0.8 / (1.6 + COLUMN_GAP)   # width of one Narrow/Broad block (in)
# Sideways nudge for each "Total Cases" heading (fraction of figure width;
# negative = left, positive = right)
TOTAL_HEADING_NUDGE <- list(
  Mild   = c(narrow =  0,     broad = -0.016),
  Severe = c(narrow = -0.007, broad = -0.015)
)
TOTAL_HEADING_RAISE_SEVERE_PT <- 4.5   # raise the Severe "Total Cases" headings to the C/D title line (pt)
TOTAL_HEADING_RAISE_MILD_PT   <- 0     # same for the Mild half, if wanted
SEASON_LABEL_SPACE  <- 20     # pt (scaled with season labels) above Total Cases panels

# -- Text sizing: grow with UPSET_K, but stop at the BMC minimum ----------------
# Each text element starts at its original size and is multiplied by UPSET_K,
# but never beyond the canvas size that prints at MIN_PRINT_PT (text already
# that large stays as it was). At UPSET_K >= ~2.15 all text sits at the minimum.
MIN_PRINT_PT      <- 7
UPSET_PRINT_SCALE <- 190 / (18 * 25.4)   # 12 x 18 in figure printed ~190 mm tall
fit_pt <- function(orig_pt) {
  max(orig_pt, min(orig_pt * UPSET_K, MIN_PRINT_PT / UPSET_PRINT_SCALE))
}
fit_mm <- function(orig_mm) fit_pt(orig_mm * ggplot2::.pt) / ggplot2::.pt
# UpSetR base sizes (pt): intersection title, ticks, set-size title, ticks,
# set names, numbers above bars (2.2 mm); original text.scale was 1.25
upset_text_scale <- function() {
  base <- c(8.3, 7, 8.3, 7, 7, 2.2 * ggplot2::.pt)
  sapply(base * 1.25, fit_pt) / base
}

# Compact SI labels for numbers on bars: 21395 -> "21k", 4495 -> "4.5k", 305 -> "305"
si_short <- function(x) {
  x <- as.numeric(x)
  ifelse(abs(x) >= 1e3,
         paste0(trimws(formatC(x / 1e3, digits = 2, format = "fg")), "k"),
         format(x, trim = TRUE, scientific = FALSE))
}

# Rewrite every all-numeric text grob inside a grob tree with fmt()
relabel_numbers <- function(grob, fmt) {
  if (inherits(grob, "gtable")) {
    grob$grobs <- lapply(grob$grobs, relabel_numbers, fmt = fmt)
  } else if (inherits(grob, "text") && !is.null(grob$label)) {
    x <- suppressWarnings(as.numeric(grob$label))
    if (length(x) > 0 && !anyNA(x)) grob$label <- fmt(x)
  } else if (inherits(grob, "gTree") && !is.null(grob$children)) {
    grob$children <- lapply(grob$children, relabel_numbers, fmt = fmt)
  }
  grob
}

# Stagger numeric bar labels only where needed. Two neighbouring labels
# "collide" when together they are long (> STAGGER_MIN_CHARS characters) AND
# their bars are of similar height (within STAGGER_Y_FRAC of the tallest bar),
# so the labels sit at about the same level. For each colliding pair, the label
# on the TALLER bar is raised (unless its other neighbour is already raised),
# but never a label on a bar above RAISE_MAX_FRAC of the tallest, so nothing
# is pushed up behind the dot matrix.
stagger_vjust <- function(x, labels, y, low = UPSET_LABEL_VJUST, high = LABEL_VJUST_HIGH) {
  ord <- order(x)
  lab <- as.character(labels)[ord]
  yy  <- as.numeric(y)[ord]
  n   <- length(lab)
  raised <- logical(n)
  hj  <- rep(0.5, n)
  ymax <- max(yy, na.rm = TRUE)
  if (n < 2 || !is.finite(ymax) || ymax <= 0) {
    return(list(vjust = rep(low, length(x)), hjust = rep(0.5, length(x))))
  }
  for (j in 2:n) {
    i <- j - 1
    if (raised[i] || raised[j]) next
    long  <- (nchar(lab[i]) + nchar(lab[j])) > STAGGER_MIN_CHARS
    level <- abs(yy[i] - yy[j]) < STAGGER_Y_FRAC * ymax
    if (!(long && level)) next
    # raise the TALLER of the pair (adds to the existing height gap); fall
    # back to the shorter one if the taller is too near the top of the panel
    k <- if (yy[i] >= yy[j]) i else j
    if (yy[k] > RAISE_MAX_FRAC * ymax) k <- if (k == i) j else i
    other <- if (k == i) i - 1 else j + 1
    if (yy[k] > RAISE_MAX_FRAC * ymax ||
        (other >= 1 && other <= n && raised[other])) {
      # cannot raise either: push the two labels apart sideways instead
      hj[i] <- 0.5 + NUDGE_HJUST
      hj[j] <- 0.5 - NUDGE_HJUST
      next
    }
    raised[k] <- TRUE
  }
  vj <- numeric(n); hjo <- numeric(n)
  vj[ord]  <- ifelse(raised, high, low)
  hjo[ord] <- hj
  list(vjust = vj, hjust = hjo)
}

stagger_number_labels <- function(grob) {
  if (inherits(grob, "gtable")) {
    grob$grobs <- lapply(grob$grobs, stagger_number_labels)
  } else if (inherits(grob, "text") && !is.null(grob$label)) {
    if (length(grob$label) > 1 &&
        !anyNA(suppressWarnings(as.numeric(sub("k$", "", grob$label))))) {
      st <- stagger_vjust(as.numeric(grob$x), grob$label, as.numeric(grob$y))
      grob$vjust <- st$vjust
      grob$hjust <- st$hjust
    }
  } else if (inherits(grob, "gTree") && !is.null(grob$children)) {
    grob$children <- lapply(grob$children, stagger_number_labels)
  }
  grob
}

# Remove the blank margin rows between the dot matrix (above) and the bar
# panel (below), leaving gap_pt in total. The numbers above the bars are not
# clipped, so they can still use this space.
tighten_matrix_gap <- function(matrix_gt, bar_gt, gap_pt = UPSET_MATRIX_GAP_PT) {
  if (!inherits(matrix_gt, "gtable") || !inherits(bar_gt, "gtable")) {
    warning("UpSet gap not tightened: grobs are not gtables")
    return(list(matrix = matrix_gt, bar = bar_gt))
  }
  half <- unit(gap_pt / 2, "pt")
  # rows of the bar chart above its panel
  p_bar <- grep("^panel", bar_gt$layout$name)
  top <- min(bar_gt$layout$t[p_bar])
  if (top > 1) {
    bar_gt$heights[seq_len(top - 1)] <- unit(0, "pt")
    bar_gt$heights[1] <- half
  }
  # rows of the matrix below its panel
  p_mat <- grep("^panel", matrix_gt$layout$name)
  bot <- max(matrix_gt$layout$b[p_mat])
  n <- length(matrix_gt$heights)
  if (bot < n) {
    matrix_gt$heights[(bot + 1):n] <- unit(0, "pt")
    matrix_gt$heights[n] <- half
  }
  list(matrix = matrix_gt, bar = bar_gt)
}

# Make a gtable's plot background transparent, so the empty margin to the left
# of the dot matrix / intersection bars does not paint white over the Total
# Cases panel next to it.
drop_background <- function(gt) {
  if (!inherits(gt, "gtable")) return(gt)
  idx <- grep("^background", gt$layout$name)
  for (i in idx) gt$grobs[[i]] <- ggplot2::zeroGrob()
  gt
}

# BMC changes to the UpSet intersection bar chart (a gtable):
#  * y tick labels in SI form ("20 k"), as on the Total Cases axis
#  * numbers above bars in compact SI form ("21.4k")
#  * y title drawn inside the axis column, right next to the tick labels,
#    so it stays close to the axis when cowplot widens that column to line
#    up with the virus names in the matrix above
format_main_bar <- function(main_bar, title, title_pt) {
  layout_names <- main_bar$layout$name
  axis_i <- grep("^axis-l", layout_names)
  if (length(axis_i) != 1) {
    warning("UpSet main bar: left axis not found; labels left unchanged")
    return(main_bar)
  }
  # tick labels and bar numbers
  main_bar$grobs[[axis_i]] <- relabel_numbers(
    main_bar$grobs[[axis_i]], scales::label_number(scale_cut = scales::cut_si("")))
  for (i in grep("^panel", layout_names)) {
    main_bar$grobs[[i]] <- relabel_numbers(main_bar$grobs[[i]], si_short)
    main_bar$grobs[[i]] <- stagger_number_labels(main_bar$grobs[[i]])
    main_bar$layout$clip[i] <- "off"   # numbers above the tallest bar are not cut off
  }
  # remove UpSetR's own y title and its column width
  for (i in grep("^ylab-l", layout_names)) {
    main_bar$grobs[[i]] <- ggplot2::zeroGrob()
    main_bar$widths[main_bar$layout$l[i]] <- unit(0, "pt")
  }
  # draw the title just left of the tick labels, inside the axis column
  axis_col <- main_bar$layout$l[axis_i]
  axis_w   <- main_bar$widths[axis_col]
  gap      <- unit(UPSET_TITLE_GAP_MM, "mm")
  n_lines  <- length(strsplit(title, "\n", fixed = TRUE)[[1]])
  title_w  <- unit(n_lines * UPSET_TITLE_LINEHEIGHT * title_pt, "pt")
  title_grob <- grid::textGrob(
    title, x = unit(1, "npc") - axis_w - gap, y = unit(0.5, "npc"),
    rot = 90, vjust = 0, gp = grid::gpar(fontsize = title_pt, col = "black",
                                         lineheight = UPSET_TITLE_LINEHEIGHT))
  main_bar$grobs[[axis_i]] <- grid::grobTree(main_bar$grobs[[axis_i]], title_grob)
  main_bar$widths[axis_col] <- axis_w + gap + title_w
  main_bar
}

make_upset_bmc <- function(input_expr, mainbar.y.label, sets.bar.color) {
  uu <- upset(
    fromExpression(to_upset_expression(input_expr)),
    nsets = 3,
    keep.order = TRUE,
    order.by = "degree",
    decreasing = FALSE,
    group.by = "degree",
    intersections = UPSET_INTERSECTIONS,
    mb.ratio = c(0.8, 0.2),
    text.scale = upset_text_scale(),   # BMC: capped at the 7 pt minimum
    point.size = 2 * fit_pt(8.75) / 8.75,   # BMC: dots scale with set names
    line.size = 1,
    mainbar.y.label = "",   # BMC: title drawn by format_main_bar()
    mainbar.y.max = max(as.numeric(input_expr), 1) * UPSET_HEADROOM,   # BMC: headroom
    sets.bar.color = sets.bar.color
  )
  uu$Matrix <- relabel_upset_covid(uu$Matrix)
  uu$Main_bar <- relabel_upset_covid(uu$Main_bar)
  uu$Main_bar <- format_main_bar(uu$Main_bar, mainbar.y.label,
                                 title_pt = fit_pt(8.3 * 1.25))   # UpSetR's title size
  tight <- tighten_matrix_gap(uu$Matrix, uu$Main_bar)   # BMC
  uu$Matrix <- drop_background(tight$matrix)   # BMC: transparent margins
  uu$Main_bar <- drop_background(tight$bar)
  uu
}

upset_plot_bmc <- function(input, seasons) {
  
  filtered_input_all <- input %>%
    filter(subset %in% seasons) %>%
    mutate(n = `n (midpoint 10 rounded)`)
  
  # Helper function to safely extract count or return 0 if not found
  safe_pull <- function(df, codelist, combo_spec) {
    
    count <- df %>% 
      filter(codelist_type == codelist) %>%
      filter(combo == !!combo_spec) %>% select(n) %>% pull()
    if (length(count) == 0) return(0) else return(as.numeric(count))
    if (is.na(count)) return(0) else return(as.numeric(count))
    
  }
  
  # Define all possible combinations
  full_combos <- c("RSV", "Flu", "COVID", "RSV & Flu", "RSV & COVID",
                   "Flu & COVID", "RSV & Flu & COVID")
  
  # Define all codelist types
  codelist_types <- c("Specific", "Sensitive")
  
  # Initialize empty list to collect results
  plot_list <- list()
  
  # Loop over each season and outcome
  for (season in seasons) {
    
    # Filter input data by season
    filtered_input <- filtered_input_all %>% filter(subset == season)
    
    if (season %in% c("2019_20", "2020_21", "2021_22", "2022_23", 
                      "2023_24")) {
      
      rsv_spec <- safe_pull(
        filtered_input, "specific", "RSV_Mild_0_0")
      flu_spec <- safe_pull(
        filtered_input, "specific", "0_Flu_Mild_0")
      covid_spec <- safe_pull(
        filtered_input, "specific", "0_0_COVID_Mild")
      rsv_flu_spec <- safe_pull(
        filtered_input, "specific", "RSV_Mild_Flu_Mild_0")
      rsv_covid_spec <- safe_pull(
        filtered_input, "specific", "RSV_Mild_0_COVID_Mild")
      flu_covid_spec <- safe_pull(
        filtered_input, "specific", "0_Flu_Mild_COVID_Mild")
      rsv_flu_covid_spec <- safe_pull(
        filtered_input, "specific", "RSV_Mild_Flu_Mild_COVID_Mild")
      
      rsv_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Mild_0_0")
      flu_sens <- safe_pull(
        filtered_input, "sensitive", "0_Flu_Mild_0")
      covid_sens <- safe_pull(
        filtered_input, "sensitive", "0_0_COVID_Mild")
      rsv_flu_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Mild_Flu_Mild_0")
      rsv_covid_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Mild_0_COVID_Mild")
      flu_covid_sens <- safe_pull(
        filtered_input, "sensitive", "0_Flu_Mild_COVID_Mild")
      rsv_flu_covid_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Mild_Flu_Mild_COVID_Mild")
      
      df_plot_mild <- tibble(
        combo = factor(rep(full_combos, times = 2), levels = full_combos),
        n = c(rsv_spec, flu_spec, covid_spec, rsv_flu_spec, rsv_covid_spec,
              flu_covid_spec, rsv_flu_covid_spec, rsv_sens, flu_sens,
              covid_sens, rsv_flu_sens, rsv_covid_sens, flu_covid_sens,
              rsv_flu_covid_sens),
        codelist_type = fct_rev(
          factor(rep(c("Specific", "Sensitive"), each = 7),
                 levels = codelist_types, ordered = TRUE)),
        outcome_type = "Mild",
        subset = season
      )
      
      rsv_spec <- safe_pull(
        filtered_input, "specific", "RSV_Severe_0_0")
      flu_spec <- safe_pull(
        filtered_input, "specific", "0_Flu_Severe_0")
      covid_spec <- safe_pull(
        filtered_input, "specific", "0_0_COVID_Severe")
      rsv_flu_spec <- safe_pull(
        filtered_input, "specific", "RSV_Severe_Flu_Severe_0")
      rsv_covid_spec <- safe_pull(
        filtered_input, "specific", "RSV_Severe_0_COVID_Severe")
      flu_covid_spec <- safe_pull(
        filtered_input, "specific", "0_Flu_Severe_COVID_Severe")
      rsv_flu_covid_spec <- safe_pull(
        filtered_input, "specific", "RSV_Severe_Flu_Severe_COVID_Severe")
      
      rsv_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Severe_0_0")
      flu_sens <- safe_pull(
        filtered_input, "sensitive", "0_Flu_Severe_0")
      covid_sens <- safe_pull(
        filtered_input, "sensitive", "0_0_COVID_Severe")
      rsv_flu_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Severe_Flu_Severe_0")
      rsv_covid_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Severe_0_COVID_Severe")
      flu_covid_sens <- safe_pull(
        filtered_input, "sensitive", "0_Flu_Severe_COVID_Severe")
      rsv_flu_covid_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Severe_Flu_Severe_COVID_Severe")
      
      df_plot_severe <- tibble(
        combo = factor(rep(full_combos, times = 2), levels = full_combos),
        n = c(rsv_spec, flu_spec, covid_spec, rsv_flu_spec, rsv_covid_spec,
              flu_covid_spec, rsv_flu_covid_spec, rsv_sens, flu_sens,
              covid_sens, rsv_flu_sens, rsv_covid_sens, flu_covid_sens,
              rsv_flu_covid_sens),
        codelist_type = fct_rev(
          factor(rep(c("Specific", "Sensitive"), each = 7),
                 levels = codelist_types, ordered = TRUE)),
        outcome_type = "Severe",
        subset = season
      )
      
    } else {
      
      rsv_spec <- safe_pull(
        filtered_input, "specific", "RSV_Mild_0")
      flu_spec <- safe_pull(
        filtered_input, "specific", "0_Flu_Mild")
      rsv_flu_spec <- safe_pull(
        filtered_input, "specific", "RSV_Mild_Flu_Mild")
      
      rsv_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Mild_0")
      flu_sens <- safe_pull(
        filtered_input, "sensitive", "0_Flu_Mild")
      rsv_flu_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Mild_Flu_Mild")
      
      df_plot_mild <- tibble(
        combo = factor(rep(full_combos, times = 2), levels = full_combos),
        n = c(rsv_spec, flu_spec, 0, rsv_flu_spec, 0, 0, 0,
              rsv_sens, flu_sens, 0, rsv_flu_sens, 0, 0, 0),
        codelist_type = fct_rev(
          factor(rep(c("Specific", "Sensitive"), each = 7),
                 levels = codelist_types, ordered = TRUE)),
        outcome_type = "Mild",
        subset = season
      )
      
      rsv_spec <- safe_pull(
        filtered_input, "specific", "RSV_Severe_0")
      flu_spec <- safe_pull(
        filtered_input, "specific", "0_Flu_Severe")
      rsv_flu_spec <- safe_pull(
        filtered_input, "specific", "RSV_Severe_Flu_Severe")
      
      rsv_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Severe_0")
      flu_sens <- safe_pull(
        filtered_input, "sensitive", "0_Flu_Severe")
      rsv_flu_sens <- safe_pull(
        filtered_input, "sensitive", "RSV_Severe_Flu_Severe")
      
      df_plot_severe <- tibble(
        combo = factor(rep(full_combos, times = 2), levels = full_combos),
        n = c(rsv_spec, flu_spec, 0, rsv_flu_spec, 0, 0, 0,
              rsv_sens, flu_sens, 0, rsv_flu_sens, 0, 0, 0),
        codelist_type = fct_rev(
          factor(rep(c("Specific", "Sensitive"), each = 7),
                 levels = codelist_types, ordered = TRUE)),
        outcome_type = "Severe",
        subset = season
      )
      
    }
    
    df_plot <- rbind(df_plot_mild, df_plot_severe)
    
    # Add to list
    plot_list[[season]] <- df_plot
    
  }
  
  # Combine all
  final_df <- bind_rows(plot_list)
  
  df_plot <- final_df %>%
    mutate(
      n = if_else(is.na(n), 0, n),
      codelist_type = factor(
        codelist_type, levels = c("Specific", "Sensitive")),
      subset = gsub("_", "-", subset),
      combo = factor(case_when(
        combo == "RSV & COVID" ~ "RSV&COVID",
        combo == "RSV & Flu" ~ "RSV&Flu",
        combo == "Flu & COVID" ~ "Flu&COVID",
        combo == "RSV & Flu & COVID" ~ "RSV&Flu&COVID",
        TRUE ~ as.character(combo)
      ), levels = c("RSV", "Flu", "COVID", "RSV&Flu", "RSV&COVID",
                    "Flu&COVID", "RSV&Flu&COVID"))
    )
  
  combo_order <- COMBO_ORDER

  df_plot <- df_plot %>%
    mutate(
      combo = gsub("COVID", "COVID-19", gsub("Flu", "Influenza", as.character(combo))),
      combo = factor(combo, levels = combo_order)
    )
  
  outcomes <- c("Mild", "Severe")
  codelists <- c("Specific", "Sensitive")
  subsets <- unique(df_plot$subset)
  
  plots <- list()
  
  for (outcome in outcomes) {
    
    plot_list <- list()
    
    for (season in subsets) {
      
      plot <- list()
      
      for (phenotype in codelists) {
        
        input2 <- as.data.table(df_plot %>%
                                  filter(outcome_type == outcome, subset == season,
                                         codelist_type == phenotype) %>%
                                  select(combo, n) %>%
                                  arrange(combo))
        input_expr <- tibble::deframe(input2)
        input_expr <- input_expr[combo_order]
        input_expr[is.na(input_expr)] <- 0
        
        col <- if_else(phenotype == "Specific", "#71797E", "#71797E")
        f <- function(pal) brewer.pal(3, pal)
        cols <- f("Set2")
        
        uu <- make_upset_bmc(
          input_expr,
          mainbar.y.label = "Intersection\nCases",   # BMC: two lines
          sets.bar.color = cols
        )

        sizes_data <- data.frame(
          set = names(input_expr),
          size = as.numeric(input_expr)
        )
        sizes_data <- sizes_data %>% 
          mutate(
            size = case_when(
              str_detect(set, "RSV") ~ sum(
                sizes_data %>% filter(str_detect(set, "RSV")) %>% pull(size)
              ),
              str_detect(set, "Influenza") ~ sum(
                sizes_data %>% filter(str_detect(set, "Influenza")) %>% pull(size)
              ),
              str_detect(set, "COVID-19") ~ sum(
                sizes_data %>% filter(str_detect(set, "COVID-19")) %>% pull(size)
              )
            )
          ) %>% 
          filter(set %in% c("RSV", "Influenza", "COVID-19")) %>% 
          mutate(
            set = factor(set, levels = c("RSV", "Influenza", "COVID-19"))
          )
        
        cols_dat <- tibble(
          set = c("RSV", "Influenza", "COVID-19"),
          cols = cols
        )

        sizes_data <- merge(sizes_data, cols_dat, by = "set")

        sizes_plot <- ggplot(sizes_data, aes(x = set, y = size)) +
          geom_col(aes(fill = set), show.legend = TRUE) +
          scale_fill_manual(values = cols,
            labels = c("RSV", "Influenza", "COVID-19"),
            name = "Virus"
          ) +
          geom_text(aes(label = si_short(size)), size = fit_mm(3),
                    angle = 90, hjust = -0.15, vjust = 0.5) +   # BMC: vertical labels, was geom_text_repel
          coord_cartesian(clip = "off") +
          labs(x = NULL) +
          scale_y_continuous(
            name = NULL,
            expand = expansion(mult = c(0, TOTAL_HEADROOM)),   # BMC (was 0.1)
            labels = scales::label_number(scale_cut = cut_si(""))
          ) +
          #expand_limits(x = c(-0.1, 4)) +
          theme_bw() + theme(
            axis.line = element_line(colour = "black"),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            panel.border = element_blank(),
            panel.background = element_blank(),
            axis.text.x = element_blank(),
            axis.ticks.x = element_blank(),
            legend.direction = "horizontal",
            plot.margin = margin(t = SEASON_LABEL_SPACE * fit_pt(12) / 12, r = TOTAL_RIGHT_SPACE - (0.20 - TOTAL_CELL_FRAC) * BLOCK_WIDTH_IN * 72,
                                 b = 5.5, l = 5.5),   # BMC
            legend.position = "bottom",
            legend.title = element_text(size = fit_pt(14)),   # BMC: capped at minimum
            legend.text = element_text(size = fit_pt(8.8)),   # theme_bw default 8.8 pt
            axis.text.y = element_text(size = fit_pt(8.8))
          ) +
          guides(fill = guide_legend(label.position = "left"))
        
        legend <- get_legend(sizes_plot)

        plot[[phenotype]] <- plot_grid(
          plot_grid(overflow_y_labels(sizes_plot + theme(legend.position = "none"),
                                      shift = unit(TOTAL_SHIFT_CM, "cm")),   # BMC
                    NULL, nrow = 2, rel_heights = c(0.95, 0.05)),
          plot_grid(uu$Matrix, uu$Main_bar, NULL, nrow = 3,
                    rel_heights = c(UPSET_MATRIX_HEIGHT, UPSET_BAR_HEIGHT, 0.05), align = 'hv'),   # BMC
          ncol = 2, align = 'hv', rel_widths = c(TOTAL_CELL_FRAC, 1 - TOTAL_CELL_FRAC)   # BMC (was 0.20, 0.80)
        )
        
      }
      
      plot_list[[season]] <- plot_grid(
        plot[["Specific"]],
        NULL,
        plot[["Sensitive"]],
        ncol = 3, rel_widths = c(0.8, COLUMN_GAP, 0.8)   # BMC
      )
      
    }

    plot_label <- list()

    plot_label[["Mild"]] <- ggdraw() +
      draw_label(
        "A. Narrow Mild",
        x = 0.39, y = 0.5, hjust = 0.5, vjust = 0.5,   # BMC: centred over UpSet
        fontface = 'bold', size = fit_pt(14)# color = "#71797E"
      ) +
      draw_label(
        "B. Broad Mild",
        x = 0.86, y = 0.5, hjust = 0.5, vjust = 0.5,
        fontface = 'bold', size = fit_pt(14)#, color = "#71797E"
      ) +
      theme(plot.background = element_rect(
        fill = "white", colour = "white"))

    plot_label[["Severe"]] <- ggdraw() +
      draw_label(
        "C. Narrow Severe",
        x = 0.40, y = 0.5, hjust = 0.5, vjust = 0.5,   # BMC: centred over UpSet
        fontface = 'bold', size = fit_pt(14)# color = "#71797E"
      ) +
      draw_label(
        "D. Broad Severe",
        x = 0.87, y = 0.5, hjust = 0.5, vjust = 0.5,
        fontface = 'bold', size = fit_pt(14)#, color = "#71797E"
      ) +
      theme(plot.background = element_rect(
        fill = "white", colour = "white"))
    
    heading_x_narrow <- 1 + TOTAL_HEADING_NUDGE[[outcome]][["narrow"]]   # BMC
    heading_x_broad  <- 1 + TOTAL_HEADING_NUDGE[[outcome]][["broad"]]
    heading_raise <- if (outcome == "Severe") TOTAL_HEADING_RAISE_SEVERE_PT else TOTAL_HEADING_RAISE_MILD_PT
    heading_vjust <- -1.2 * 12 / fit_pt(12) - heading_raise / fit_pt(12)   # BMC
    other_plot_label <- ggdraw() +
      draw_label(
        "Total Cases",
        x = heading_x_narrow, y = 0, hjust = 12.68 * 12 / fit_pt(12), vjust = heading_vjust, size = fit_pt(12)
      ) +
      draw_label(
        "Total Cases",
        x = heading_x_broad, y = 0, hjust = 5.9 * 12 / fit_pt(12), vjust = heading_vjust, size = fit_pt(12)
      ) +
      theme(plot.background = element_rect(
        fill = "white", colour = "white"))
    
    plots[[outcome]] <- plot_grid(
      other_plot_label,
      plot_grid(
        plotlist = plot_list,
        ncol = 1, align = "v",
        axis = "tb",
        labels = gsub("_", "-", seasons),
        vjust = 1.1,   # BMC: label inside its own row (was 0.2)
        hjust = 0.5,
        label_size = fit_pt(12)
      ), ncol = 1, rel_heights = c(0.01, 0.99)
    )
    
  }
  
  plot_final2 <- plot_grid(
    plot_label[["Mild"]],
    plot_grid(NULL, plots[["Mild"]], ncol = 2, rel_widths = c(0.05, 1)),
    plot_label[["Severe"]],
    plot_grid(NULL, plots[["Severe"]], ncol = 2, rel_widths = c(0.05, 1)),
    nrow = 5,
    rel_heights = c(0.025, 0.5, 0.025, 0.5),
    labels = c("", "", "", ""),
    label_size = 14,
    label_fontface = "bold",
    hjust = c(0, -0.1, 0, -0.1), 
    vjust = -2
  )
  plot_final <- plot_grid(
    legend,
    plot_final2,
    nrow = 2, rel_heights = c(0.025, 0.925)
  ) #%>%
    # annotate_figure(
    #   top = text_grob(
    #     paste0("Identification of Outcomes in ",
    #            str_to_title(gsub("_", " ", cohort)),
    #            " by Season of Interest"),
    #     color = "black", face = "bold", size = 16, 
    #     vjust = 1.25)
    # )
  
  return(plot_final)
  
}

seasons <- c("2017_18", "2018_19", "2020_21", "2023_24")

# -- Text-size search ----------------------------------------------------------
# All UpSet text is set to the size that prints at MIN_PRINT_PT (text that is
# already larger keeps its original size; see fit_pt above).
# Step 1: leave MIN_PRINT_PT_FINAL as NA and run. One trial per value in
#         MIN_PRINT_PT_TRIALS is saved to <out_dir>/upset_size_trials/ as PNG.
#         Open them and pick the largest size with no overlapping text.
# Step 2: set MIN_PRINT_PT_FINAL to that value and re-run to write the TIFFs.
# Printed size assumes the 12 x 18 in figure prints ~190 mm tall (x 0.416).
UPSET_K             <- 3   # large enough that every element sits at the minimum
#MIN_PRINT_PT_TRIALS <- c(6.75, 7)
MIN_PRINT_PT_FINAL  <- 7  # e.g. 6.5 once chosen

upset_inputs <- lapply(c(older_adults = "older_adults", infants = "infants"),
  function(cohort) read_csv(here::here(
    "post_check", "output", "collated", "descriptive",
    paste0(cohort, "_phenotype_sensitivity_collated.csv"))))

if (is.na(MIN_PRINT_PT_FINAL)) {
  trial_dir <- file.path(out_dir, "upset_size_trials")
  dir.create(trial_dir, showWarnings = FALSE)
  for (pt in MIN_PRINT_PT_TRIALS) {
    MIN_PRINT_PT <- pt
    for (cohort in names(upset_inputs)) {
      ggplot2::ggsave(
        file.path(trial_dir, sprintf("%s_print%.2fpt.png", cohort, pt)),
        upset_plot_bmc(upset_inputs[[cohort]], seasons),
        width = 12, height = 18, dpi = 150, bg = "white")
    }
    message(sprintf("trial: smallest text prints at ~%.2f pt", pt))
  }
  MIN_PRINT_PT <- 7   # reset for anything after this section
} else {
  MIN_PRINT_PT <- MIN_PRINT_PT_FINAL
  for (cohort in names(upset_inputs)) {
    save_bmc(upset_plot_bmc(upset_inputs[[cohort]], seasons),
             paste0(cohort, "_both_phenotype_sensitivity_seasons.tiff"),
             width = 12, height = 18)
  }
}

## =============================================================================
## 4. Pearson correlation over time -- 15 x 10 in
##    source: exploratory_analyses/surveillance/surviellance_comparisons_england.R
##            (L551-594)
## =============================================================================

pea_env <- run_until_first_save(here::here(
  "post_check", "exploratory_analyses", "surveillance",
  "surviellance_comparisons_england.R"))
list2env(as.list(pea_env), envir = globalenv())   # df_clean

f <- function(pal) brewer.pal(3, pal)
cols <- f("Set2")

fig_pearson <- ggplot(df_clean, aes(x = season, y = pearson, alpha = codelist_type,
                     group = interaction(season_or_allseason, codelist_type),
                     col = pathogen, shape = season_or_allseason)) +
  geom_line(linewidth = 1) +
  geom_point(size = 6, stroke = NA) + #, alpha = p_value < 0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  facet_grid(pathogen ~ severity, scales = "fixed") +
  scale_color_manual(values = c(
      "RSV" = cols[1], "Influenza" = cols[2],
      "COVID-19" = cols[3])) +
  scale_alpha_manual(values = c("Broad" = 0.5, "Narrow" = 1),
                       na.translate = FALSE) +
  #scale_shape_manual(values = c("Seasonal" = 16, "All Seasons" = 3)) + 
  # geom_point(aes(x = 8.45, y = pearson_overall, shape = 2), size = 4) +
  # ggrepel::geom_label_repel(aes(x = 8.5, y = pearson_overall, label = pearson_overall),
  #                           segment.color = NA, show.legend = FALSE,
  #                           direction = "y") +
  theme_bw(base_size = PEARSON_BASE_SIZE) +   # BMC (was 20)
  labs(
    #title = "Pearson Correlation Between EHR and Surveillance Data Over Time",
    #subtitle = "By pathogen, severity, and codelist type",
    x = "Annual Cohort (1st September-31st August)",
    y = "Correlation (r)",
    alpha = "Codelist type",
    color = "Virus",
    shape = "Correlation Type"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    strip.text.y = element_blank(),
    strip.background.x = element_blank(),
    strip.text.x = element_text(face = "bold"),
    panel.border = element_blank(),
    axis.line = element_line(color = 'black')
  ) + 
  guides(
    color = guide_legend(order = 1, override.aes = list(size = 6)),
    alpha = guide_legend(order = 2, override.aes = list(size = 6)),
    shape = guide_legend(order = 3)
  )

save_bmc(fig_pearson, "pearson_overtime.tiff", width = 15, height = 10)

## =============================================================================
## 5. Methods figure (made outside R) -- conversion only
##    Fonts are NOT fixed here: enlarge the italic labels in the source slide
##    and re-export to post_check/plots/comms/methods_fig.png first.
## =============================================================================

methods_src <- here::here("post_check", "plots", "comms", "methods_fig.png")
if (file.exists(methods_src) && requireNamespace("magick", quietly = TRUE)) {
  finalise_tiff(file.path(out_dir, "methods_fig.tiff"), dpi = 330,
                src = methods_src)
} else {
  message("methods_fig not converted: needs ", methods_src,
          " and the magick package.")
}

## -- check against BMC limits --------------------------------------------------

files <- list.files(out_dir, pattern = "\\.tiff$", full.names = TRUE)
sizes_mb <- round(file.size(files) / 1e6, 1)
print(data.frame(file = basename(files), MB = sizes_mb))
if (any(sizes_mb > 10)) warning("Some files exceed BMC's 10 MB limit.")
