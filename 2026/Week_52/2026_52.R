## Challenge: #MakeoverMonday 2026 week 52
## Data:      US measles cases by year (CDC via Our World in Data)
## Author:    Steven Ponce
## Date:      2026-12-28

## Article
# https://ourworldindata.org/measles-vaccines-save-lives

## Data
# https://ourworldindata.org/grapher/number-of-measles-cases
# Frozen copy: data/2026/measles_us_annual.csv (CDC counts through December 17, 2026).
# The live file updates weekly, so the chart reads the frozen copy.

## Citation
# Centers for Disease Control and Prevention, processed by Our World in Data.
# "Measles cases in the United States" (2026).

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details.
## Checks behind the copy and the figure live in
## decisions/mm_2026_52_decision_record.R, section "HERO GUARDS".

## 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext, scales, glue, ggview, here
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure settings ----
fig_w    <- 10
fig_h    <- 7.4
fig_dpi  <- 320
out_file <- "2026/Week_52/2026_52.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
text_family  <- fonts$text
title_size   <- 42
subtitle_size <- 14.5


## 2. READ IN THE DATA ----
## Every cell as text, no NA tokens; numbers parsed explicitly.
raw_data <- read_csv(
  here::here("data/2026/measles_us_annual.csv"),
  col_types = cols(.default = col_character()), na = character()
)


## 3. EXAMINING THE DATA ----
glimpse(raw_data)


## 4. TIDY DATA ----
annual <- raw_data |>
  mutate(year = as.integer(year), cases = as.numeric(cases))

### |- reader-facing numbers (built from the data) ----
n_2026 <- annual |>
  filter(year == 2026) |>
  pull(cases)
n_since <- annual |>
  filter(between(year, 2000, 2025)) |>
  pull(cases) |>
  sum()
n_years <- annual |>
  filter(between(year, 2000, 2025)) |>
  nrow()
pre_year <- annual |>
  filter(between(year, 1953, 1962)) |>
  pull(cases) |>
  mean()
share_2026 <- n_2026 / pre_year # part of the old year that 2026 would fill
weeks_2026 <- 52 * share_2026

### |- layout: plot width = 1; every mark starts at x = 0 ----
bar_max <- 0.8 # drawn length of the 2026 bar
bars <- tibble(
  period = c("since", "now"),
  value  = c(n_since, n_2026),
  xmax   = bar_max * value / n_2026,
  ymin   = c(8.2, 6.3),
  ymax   = ymin + 1.6
)
strip_y <- c(1.1, 2.7) # the old year: one strip, full width
weeks <- tibble(xmin = (0:51) / 52, xmax = xmin + 1 / 52)

# Two lines carry the 2026 bar down to its size on the old year's scale
links <- tibble(
  x = c(0, bar_max), xend = c(0, share_2026),
  y = bars$ymin[2], yend = strip_y[2]
)


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(accent = "#722F37", mark = "#7A7068", outline = "#8C847C")
)
col_ink <- clrs$title
col_label <- clrs$label
col_second <- clrs$caption
col_accent <- clrs$palette$accent
col_mark <- clrs$palette$mark
col_outline <- clrs$palette$outline

### |- titles and caption ----
title_text <- "Measles came back. How far back?"

subtitle_text <- glue(
  "So far in 2026, the US has reported more measles cases than in the previous {n_years} years combined."
)

caption_note <- glue(
  "2026 is provisional, through December 17. Average year = mean of 1953\u201362; actual weeks varied.<br>",
  "Reported case counts are unadjusted for population growth. Before the vaccine, most infections were never reported."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    mm_year = 2026,
    mm_week = 52,
    source_text = "CDC, with major processing by Our World in Data"
  )
)

### |- in-plot labels ----
lab_2026 <- "2026, through December 17"
lab_since <- "2000\u20132025 combined"
lab_link1 <- glue("Those same {comma(n_2026)} cases would have represented")
lab_link2 <- "about one week"
lab_link3 <- "of an average pre-vaccine year."
lab_year <- glue("One average year before the 1963 vaccine: {comma(pre_year, accuracy = 1)} reported cases")
lab_weeks <- "52 weeks"

### |- plot theme ----
base_theme <- create_base_theme(clrs)

weekly_theme <- extend_weekly_theme(
  base_theme,
  theme(
    plot.title = element_text(
      face = "bold", family = title_family, size = title_size,
      color = col_ink, margin = margin(b = 8)
    ),
    plot.subtitle = element_text(
      family = fonts$subtitle, size = subtitle_size, color = col_second,
      lineheight = 1.3, margin = margin(b = 16)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 8.5, color = col_second,
      lineheight = 1.4, margin = margin(t = 14), width = unit(1, "npc")
    ),
    panel.grid = element_blank(),
    axis.ticks = element_blank(),
    axis.ticks.length = unit(0, "pt"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    plot.margin = margin(16, 20, 10, 20)
  )
)

theme_set(weekly_theme)

### |- plot ----
label_layer <- function(x, y, label, size, color, hjust = 0, ...) {
  annotate("text", x = x, y = y, label = label, size = size, color = color, hjust = hjust, ...)
}
bar_mid <- (bars$ymin + bars$ymax) / 2

p <- ggplot() +
  # Geoms: two totals
  geom_rect(
    data = bars, aes(xmin = 0, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = c(col_mark, col_accent)
  ) +
  # Geoms: connecting lines
  geom_segment(
    data = links, aes(x = x, xend = xend, y = y, yend = yend),
    color = col_accent, linewidth = 0.5
  ) +
  # Geoms: the old year, and the part of it 2026 would fill
  geom_rect(
    data = weeks, aes(xmin = xmin, xmax = xmax, ymin = strip_y[1], ymax = strip_y[2]),
    fill = NA, color = col_outline, linewidth = 0.4
  ) +
  annotate("rect", xmin = 0, xmax = share_2026, ymin = strip_y[1], ymax = strip_y[2], fill = col_accent) +
  # Annotate
  label_layer(0.014, bar_mid[1], lab_since, 5.2, "white", family = text_family) +
  label_layer(0.014, bar_mid[2], lab_2026, 5.2, "white", fontface = "bold", family = text_family) +
  label_layer(bars$xmax[1] + 0.014, bar_mid[1], comma(n_since), 17, col_label, fontface = "bold", family = title_family) +
  label_layer(bars$xmax[2] + 0.014, bar_mid[2], comma(n_2026), 17, col_accent, fontface = "bold", family = title_family) +
  label_layer(0.02, 5.82, lab_link1, 4.8, col_ink, family = text_family) +
  label_layer(0.02, 5.14, lab_link2, 11, col_accent, fontface = "bold", family = title_family) +
  label_layer(0.02, 4.46, lab_link3, 4.8, col_ink, family = text_family) +
  label_layer(0, 0.58, lab_year, 4.8, col_ink, fontface = "bold", family = text_family) +
  label_layer(1, 0.58, lab_weeks, 4.8, col_label, hjust = 1, family = text_family) +
  # Scales
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0.2, 9.8), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  # Labs
  labs(title = title_text, subtitle = subtitle_text, caption = caption_text)

### |-  preview ----
p + ggview::canvas(width = fig_w, height = fig_h, units = "in", dpi = fig_dpi)


## 6. SAVE ----
save_ggplot(
  plot = p, file = here::here(out_file),
  width = fig_w, height = fig_h, units = "in", dpi = fig_dpi
)


# 7. HELPER FUNCTIONS DOCUMENTATION ----

## ============================================================================ ##
##                     CUSTOM HELPER FUNCTIONS                                  ##
## ============================================================================ ##
#
# This analysis uses custom helper functions for consistent theming, fonts,
# and formatting across all my #MakeoverMonday projects. The core analysis logic
# (data tidying and visualization) uses only standard tidyverse packages.
#
# -----------------------------------------------------------------------------
# FUNCTIONS USED IN THIS SCRIPT:
# -----------------------------------------------------------------------------
#
# R/utils/fonts.R
#    - setup_fonts()       - Initialize Google Fonts with showtext
#    - get_font_families() - Return standardized font family names
#
# R/utils/social_icons.R
#    - create_social_caption() - Generate formatted caption with social handles
#                                and #MakeoverMonday attribution
#
# R/themes/base_theme.R
#    - create_base_theme()   - Create consistent base ggplot2 theme
#    - extend_weekly_theme() - Add weekly-specific theme customizations
#    - get_theme_colors()    - Get color palettes for highlight/text
#
# -----------------------------------------------------------------------------
# VIEW SOURCE CODE:
# -----------------------------------------------------------------------------
# All helper functions are open source on GitHub:
# https://github.com/poncest/MakeoverMonday/tree/master/R
#
## ============================================================================ ##


# 8. SESSION INFO ----
sessioninfo::session_info(include_base = TRUE)

# ─ Session info ───────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Golden Gate 27.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  C.UTF-8
# ctype    C.UTF-8
# tz       America/Puerto_Rico
# date     2026-12-28
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ───────────────────────────────────────────────────────────
# ! package      * version date (UTC) lib source
# base         * 4.6.1   2026-06-25 [?] local
# bit            4.6.0   2025-03-06 [1] CRAN (R 4.6.0)
# bit64          4.8.2   2026-05-19 [1] CRAN (R 4.6.0)
# cli            3.6.6   2026-04-09 [1] CRAN (R 4.6.0)
# commonmark     2.0.0   2025-07-07 [1] CRAN (R 4.6.0)
# P compiler       4.6.1   2026-06-25 [1] local
# crayon         1.5.3   2024-06-20 [1] CRAN (R 4.6.0)
# curl           7.1.0   2026-04-22 [1] CRAN (R 4.6.0)
# P datasets     * 4.6.1   2026-06-25 [1] local
# dplyr        * 1.2.1   2026-04-03 [1] CRAN (R 4.6.0)
# farver         2.1.2   2024-05-13 [1] CRAN (R 4.6.0)
# forcats      * 1.0.1   2025-09-25 [1] CRAN (R 4.6.0)
# generics       0.1.4   2025-05-09 [1] CRAN (R 4.6.0)
# ggplot2      * 4.0.3   2026-04-22 [1] CRAN (R 4.6.0)
# ggtext       * 0.2.0   2026-08-28 [1] CRAN (R 4.6.1)
# ggview       * 0.2.2   2025-07-05 [1] CRAN (R 4.6.0)
# glue         * 1.8.1   2026-04-17 [1] CRAN (R 4.6.0)
# P graphics     * 4.6.1   2026-06-25 [1] local
# P grDevices    * 4.6.1   2026-06-25 [1] local
# P grid           4.6.1   2026-06-25 [1] local
# gridtext       0.1.6   2026-02-19 [1] CRAN (R 4.6.0)
# gtable         0.3.6   2024-10-25 [1] CRAN (R 4.6.0)
# here         * 1.0.2   2025-09-15 [1] CRAN (R 4.6.0)
# hms            1.1.4   2025-10-17 [1] CRAN (R 4.6.0)
# jsonlite       2.0.0   2025-03-27 [1] CRAN (R 4.6.0)
# labeling       0.4.3   2023-08-29 [1] CRAN (R 4.6.0)
# lifecycle      1.0.5   2026-01-08 [1] CRAN (R 4.6.0)
# litedown       0.10    2026-07-11 [1] CRAN (R 4.6.1)
# lubridate    * 1.9.5   2026-02-04 [1] CRAN (R 4.6.0)
# magrittr       2.0.5   2026-04-04 [1] CRAN (R 4.6.0)
# markdown       2.0     2025-03-23 [1] CRAN (R 4.6.0)
# P methods      * 4.6.1   2026-06-25 [1] local
# pacman       * 0.5.1   2019-03-11 [1] CRAN (R 4.6.0)
# P parallel       4.6.1   2026-06-25 [1] local
# pillar         1.11.1  2025-09-17 [1] CRAN (R 4.6.0)
# pkgconfig      2.0.3   2019-09-22 [1] CRAN (R 4.6.0)
# purrr        * 1.2.2   2026-04-10 [1] CRAN (R 4.6.0)
# R6             2.6.1   2025-02-15 [1] CRAN (R 4.6.0)
# ragg           1.5.2   2026-03-23 [1] CRAN (R 4.6.0)
# RColorBrewer   1.1-3   2022-04-03 [1] CRAN (R 4.6.0)
# Rcpp           1.1.2   2026-07-05 [1] CRAN (R 4.6.1)
# readr        * 2.2.0   2026-02-19 [1] CRAN (R 4.6.0)
# rlang          1.3.0   2026-07-05 [1] CRAN (R 4.6.1)
# rprojroot      2.1.1   2025-08-26 [1] CRAN (R 4.6.0)
# rstudioapi     0.19.0  2026-06-11 [1] CRAN (R 4.6.0)
# S7             0.2.2   2026-04-22 [1] CRAN (R 4.6.0)
# scales       * 1.4.0   2025-04-24 [1] CRAN (R 4.6.0)
# sessioninfo    1.2.4   2026-06-04 [1] CRAN (R 4.6.0)
# showtext     * 0.9-8   2026-03-21 [1] CRAN (R 4.6.0)
# showtextdb   * 3.0     2020-06-04 [1] CRAN (R 4.6.0)
# P stats        * 4.6.1   2026-06-25 [1] local
# stringi        1.8.7   2025-03-27 [1] CRAN (R 4.6.0)
# stringr      * 1.6.0   2025-11-04 [1] CRAN (R 4.6.0)
# sysfonts     * 0.8.9   2024-03-02 [1] CRAN (R 4.6.0)
# systemfonts    1.3.2   2026-03-05 [1] CRAN (R 4.6.0)
# textshaping    1.0.5   2026-03-06 [1] CRAN (R 4.6.0)
# tibble       * 3.3.1   2026-01-11 [1] CRAN (R 4.6.0)
# tidyr        * 1.3.2   2025-12-19 [1] CRAN (R 4.6.0)
# tidyselect     1.2.1   2024-03-11 [1] CRAN (R 4.6.0)
# tidyverse    * 2.0.0   2023-02-22 [1] CRAN (R 4.6.0)
# timechange     0.4.0   2026-01-29 [1] CRAN (R 4.6.0)
# P tools          4.6.1   2026-06-25 [1] local
# tzdb           0.5.0   2025-03-15 [1] CRAN (R 4.6.0)
# P utils        * 4.6.1   2026-06-25 [1] local
# vctrs          0.7.3   2026-04-11 [1] CRAN (R 4.6.0)
# vroom          1.7.1   2026-03-31 [1] CRAN (R 4.6.0)
# withr          3.0.3   2026-06-19 [1] CRAN (R 4.6.0)
# xfun           0.60    2026-07-09 [1] CRAN (R 4.6.1)
# xml2           1.6.0   2026-06-22 [1] CRAN (R 4.6.1)
# 
# [1] /Library/Frameworks/R.framework/Versions/4.6/Resources/library
# 
# * ── Packages attached to the search path.
# P ── Loaded and on-disk path mismatch.
# 
# ──────────────────────────────────────────────────────────────────────
# > 
