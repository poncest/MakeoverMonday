## Challenge: #MakeoverMonday 2026 week 49
## Data:      Airline Delays and Cancellations During the U.S. Grounding

## Author:    Steven Ponce
## Date:      2026-12-06

## Article
# https://www.flightaware.com/miserymap/usall/1796428800

## Data
# https://www.flightaware.com/live/cancelled

## Citation
# 

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details.

## Checks behind the copy (guards, text measurement, export checks) live in
## decisions/mm_2026_49_decision_record.R.

## 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext, scales, glue,
  ggview, readxl, here
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure settings ----
fig_w    <- 10
fig_h    <- 7
fig_dpi  <- 320
out_file <- "2026/Week_49/2026_49.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
text_family  <- fonts$text
title_size   <- 30


## 2. READ IN THE DATA ----
## Excel workbook: only the Aggregates sheet carries the totals this chart uses.
## Typed read (dates, counts); no NA tokens are involved. Column names, size
## and the absence of blanks are guarded in the decision record.
agg_raw <- read_excel(
  here::here("data/2026/Airline Delays FlightAware.xlsx"),
  sheet = "Aggregates"
)


## 3. EXAMINING THE DATA ----
glimpse(agg_raw)


## 4. TIDY DATA ----
## "Other flights" = FlightAware's worldwide totals minus its flights within,
## into or out of the United States. Nov 14 is held out: its cancellations do
## not reconcile with FlightAware's later count (decision record, section 5).
agg <- agg_raw |>
  set_names(c("day", "delay_all", "delay_us", "cancel_all", "cancel_us")) |>
  mutate(
    day          = as.Date(day),
    delay_other  = delay_all - delay_us,
    cancel_other = cancel_all - cancel_us
  ) |>
  filter(day <= as.Date("2026-11-13"))

disrupt <- agg |>
  select(day, cancel_us, delay_us, cancel_other, delay_other) |>
  pivot_longer(-day, names_to = c("measure", "pop"), names_sep = "_", values_to = "n") |>
  pivot_wider(names_from = measure, values_from = n) |>
  mutate(
    per100 = 100 * cancel / delay,
    day_lab = format(day, "Nov %d"),
    event = case_when( # U.S. events: shown in the U.S. panel only
      pop == "us" & day == as.Date("2026-11-12") ~ "New York weather disruptions",
      pop == "us" & day == as.Date("2026-11-13") ~ "Nationwide ground stop",
      .default = ""
    )
  )

### |- layout: one shared count scale; two populations at 55:45 ----
x_ratio  <- 20600                 # fixed ratio column
x_day    <- -400                  # day labels, right-aligned to the left of zero
us_y     <- c(10.0, 8.8, 7.6)     # Nov 11 / 12 / 13
other_y  <- c(5.0, 4.05, 3.1)
y_head_us    <- 11.05
y_head_other <- 6.0

disrupt <- disrupt |>
  arrange(pop, day) |>
  mutate(
    row_y = if_else(pop == "us", us_y[match(day, sort(unique(day)))],
      other_y[match(day, sort(unique(day)))]
    ),
    off = if_else(pop == "us", 0.20, 0.15), # pair offset
    half = if_else(pop == "us", 0.17, 0.12) # bar half-height (other panel thinner)
  )

bars <- disrupt |>
  select(day, pop, row_y, off, half, cancel, delay) |>
  pivot_longer(c(cancel, delay), names_to = "measure", values_to = "n") |>
  mutate(
    y = row_y + if_else(measure == "cancel", off, -off),
    ymin = y - half, ymax = y + half
  )

### |- reader-facing numbers (built from the data) ----
us13 <- disrupt |> filter(pop == "us", day == as.Date("2026-11-13"))
first_pair <- disrupt |> filter(pop == "us", day == min(day))
bars <- bars |>
  mutate(lab = case_when(
    pop == "us" & day == min(day) & measure == "cancel" ~ as.character(glue("{comma(n)} cancellations")),
    pop == "us" & day == min(day) & measure == "delay" ~ as.character(glue("{comma(n)} delays")),
    .default = comma(n)
  ))
ratios <- disrupt |>
  mutate(
    lab   = number(per100, accuracy = 0.1),
    focal = pop == "us" & day == as.Date("2026-11-13")
  )


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    us    = "#722F37",   
    other = "#7A7068"    
  )
)
col_ink    <- clrs$title
col_label  <- clrs$label
col_second <- clrs$caption
col_bg     <- clrs$background
col_us     <- clrs$palette$us
col_other  <- clrs$palette$other
pop_mark   <- c(us = col_us, other = col_other)
pop_text   <- c(us = col_us, other = col_label) 

### |- titles and caption ----
title_text <- "When cancellations outnumbered delays"

us12 <- disrupt |> filter(pop == "us", day == as.Date("2026-11-12"))
delay_rise <- number(100 * (us13$delay / us12$delay - 1), accuracy = 0.1)   # 8.5

subtitle_text <- glue(
  "From November 12 to 13, 2026, recorded cancellations of flights within, into or out of the U.S. rose nearly\n",
  "ninefold, while their recorded delays rose {delay_rise}%. All other flights kept recording far more delays than cancellations."
)

caption_note <- paste0(
  "Right column compares recorded cancellations with recorded delays, not scheduled flights: the supplied aggregate data ",
  "contain no scheduled-flight totals.<br>",
  "November 14 is excluded: its cancellation count differs from FlightAware's later reported total.<br>",
  "The time zone used to define each day is not specified in the supplied data. ",
  "Event notes: FAA statements and contemporary reports."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    mm_year = 2026,
    mm_week = 49,
    source_text = "FlightAware"
  )
)

### |- plot theme ----
base_theme <- create_base_theme(clrs)

weekly_theme <- extend_weekly_theme(
  base_theme,
  theme(
    plot.title = element_text(
      family = title_family, size = title_size, color = col_ink,
      margin = margin(b = 8)
    ),
    plot.subtitle = element_text(
      family = fonts$subtitle, size = 11, color = col_second,
      lineheight = 1.3, margin = margin(b = 12)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 6.4, color = col_second,
      lineheight = 1.35, margin = margin(t = 10), width = unit(1, "npc")
    ),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(16, 20, 10, 20)
  )
)

theme_set(weekly_theme)

### |- main plot ----
p <- ggplot() +
  # zero baselines, one per population
  annotate("segment",
    x = 0, xend = 0, y = c(min(us_y) - 0.5, min(other_y) - 0.4),
    yend = c(max(us_y) + 0.5, max(other_y) + 0.4), color = col_second, linewidth = 0.3
  ) +
  # bars: solid = cancellations, outlined = delays (never nested)
  geom_rect(
    data = bars,
    aes(
      xmin = 0, xmax = n, ymin = ymin, ymax = ymax,
      fill = I(if_else(measure == "cancel", pop_mark[pop], col_bg)),
      color = I(pop_mark[pop])
    ),
    linewidth = 0.55
  ) +
  geom_text(
    data = bars,
    aes(x = n + 180, y = y, label = lab, color = I(pop_text[pop])),
    family = text_family, size = 3.3, hjust = 0
  ) +
  # day labels and short event notes
  geom_text(
    data = disrupt, aes(x = x_day, y = row_y + if_else(event == "", 0, 0.14), label = day_lab),
    family = text_family, fontface = "bold", size = 3.9, hjust = 1, color = col_ink
  ) +
  geom_text(
    data = filter(disrupt, event != ""), aes(x = x_day, y = row_y - 0.20, label = event),
    family = text_family, size = 2.9, hjust = 1, color = col_second
  ) +
  # population headings
  annotate("text",
    x = x_day - 5000, y = y_head_us, label = "Flights within, into or out of the U.S.",
    family = text_family, fontface = "bold", size = 4.3, hjust = 0, color = col_us
  ) +
  annotate("text",
    x = x_day - 5000, y = y_head_other, label = "All other flights worldwide",
    family = text_family, fontface = "bold", size = 4.3, hjust = 0, color = col_label
  ) +
  # ratio column
  annotate("text",
    x = x_ratio, y = y_head_us, label = "Cancellations per\n100 recorded delays",
    family = text_family, size = 3.3, hjust = 0, lineheight = 0.95, color = col_second
  ) +
  geom_text(
    data = filter(ratios, !focal), aes(x = x_ratio, y = row_y, label = lab, color = I(pop_text[pop])),
    family = text_family, size = 4.4, hjust = 0
  ) +
  geom_text(
    data = filter(ratios, focal), aes(x = x_ratio, y = row_y, label = lab),
    family = text_family, fontface = "bold", size = 8, hjust = 0, color = col_us
  ) +
  scale_x_continuous(limits = c(x_day - 5100, 25000), expand = c(0, 0)) +
  scale_y_continuous(limits = c(2.6, 11.4), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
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
# Also used (packages, not custom helpers):
#    - ggview::canvas(), ggview::save_ggplot() - preview at final size; save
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

# ─ Session info ──────────────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Tahoe 26.7.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/New_York
# date     2026-12-06
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ──────────────────────────────────────────────────────────────────────────────────
# ! package      * version date (UTC) lib source
# base         * 4.6.1   2026-06-25 [?] local
# cellranger     1.1.0   2016-07-27 [1] CRAN (R 4.6.0)
# cli            3.6.6   2026-04-09 [1] CRAN (R 4.6.0)
# commonmark     2.0.0   2025-07-07 [1] CRAN (R 4.6.0)
# P compiler       4.6.1   2026-06-25 [1] local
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
# pillar         1.11.1  2025-09-17 [1] CRAN (R 4.6.0)
# pkgconfig      2.0.3   2019-09-22 [1] CRAN (R 4.6.0)
# purrr        * 1.2.2   2026-04-10 [1] CRAN (R 4.6.0)
# R6             2.6.1   2025-02-15 [1] CRAN (R 4.6.0)
# ragg           1.5.2   2026-03-23 [1] CRAN (R 4.6.0)
# RColorBrewer   1.1-3   2022-04-03 [1] CRAN (R 4.6.0)
# Rcpp           1.1.2   2026-07-05 [1] CRAN (R 4.6.1)
# readr        * 2.2.0   2026-02-19 [1] CRAN (R 4.6.0)
# readxl       * 1.5.0   2026-05-16 [1] CRAN (R 4.6.0)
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
# withr          3.0.3   2026-06-19 [1] CRAN (R 4.6.0)
# xfun           0.60    2026-07-09 [1] CRAN (R 4.6.1)
# xml2           1.6.0   2026-06-22 [1] CRAN (R 4.6.1)
# 
# [1] /Library/Frameworks/R.framework/Versions/4.6/Resources/library
# 
# * ── Packages attached to the search path.
# P ── Loaded and on-disk path mismatch.
# 
# ─────────────────────────────────────────────────────────────────────────────────────────────
# > 
