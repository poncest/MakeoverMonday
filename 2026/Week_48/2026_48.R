## Challenge: #MakeoverMonday 2026 week 48
## Data:      Himalayan Mountaineering (1905-2019)

## Author:    Steven Ponce
## Date:      2026-11-29

## Article
# https://www.alexcookson.com/post/how-dangerous-is-climbing-mount-everest

## Data
# https://public.tableau.com/app/profile/makeovermonday/datasources
# https://github.com/rfordatascience/tidytuesday/tree/main/data/2020/2020-09-22

## Citation
# The Himalayan Database (Salisbury, Hawley et al.), TidyTuesday 2020 week 39
#   extract curated by Alex Cookson.

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details.

## Checks behind the copy (guards, text measurement, export checks) live in
## decisions/mm_2026_48_decision_record.R.

## 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext, scales, glue,
  ggview, magick
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure size ----
fig_w <- 10
fig_h <- 7
fig_dpi <- 320

### |- fonts ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
text_family <- fonts$text
cap_family <- fonts$caption

## 2. READ IN THE DATA ----
read_raw <- function(file) {
  read_csv(
    here::here("data/2026", file),
    col_types = cols(.default = col_character()), na = character()
  )
}

expeditions_raw <- read_raw("himalayan_expeditions.csv")
members_raw <- read_raw("himalayan_members.csv")

## 3. EXAMINING THE DATA ----
glimpse(expeditions_raw)
glimpse(members_raw)

## 4. TIDY DATA ----
na_num <- function(x) suppressWarnings(as.numeric(na_if(x, "NA")))

expeditions <- expeditions_raw |>
  mutate(
    across(c(year, members, member_deaths, hired_staff, hired_staff_deaths), na_num),
    decade = year %/% 10 * 10
  )

members <- members_raw |>
  mutate(
    year   = na_num(year),
    hired  = hired == "TRUE",
    died   = died == "TRUE",
    decade = year %/% 10 * 10
  )

### |- decade ledger: same deaths, two denominators ----
ledger <- members |>
  summarise(
    hired_rows = sum(hired), member_rows = sum(!hired),
    hired_d = sum(died & hired), member_d = sum(died & !hired),
    .by = decade
  ) |>
  full_join(
    expeditions |>
      summarise(
        hired_tot = sum(hired_staff), member_tot = sum(members),
        hired_d_tot = sum(hired_staff_deaths), member_d_tot = sum(member_deaths),
        .by = decade
      ),
    by = "decade"
  ) |>
  filter(decade >= 1970) |>
  arrange(decade) |>
  mutate(
    hired_pct_rec  = hired_d / hired_rows * 100,
    hired_pct_tot  = hired_d / hired_tot * 100,
    member_pct_rec = member_d / member_rows * 100,
    member_pct_tot = member_d / member_tot * 100,
    gap_x          = hired_pct_rec / hired_pct_tot, # how much higher the records version looks
    decade_lab     = if_else(decade == 2010, "2010s*", paste0(decade, "s")),
    y              = rev(seq_along(decade)) # 1970s on top
  )

### |- formatted cells ----
pct1 <- \(x) paste0(number(x, accuracy = 0.1), "%")
ledger <- ledger |>
  mutate(
    lab_deaths = as.character(hired_d),
    lab_rec    = comma(hired_rows),
    lab_rpct   = pct1(hired_pct_rec),
    lab_tot    = comma(hired_tot),
    lab_tpct   = pct1(hired_pct_tot),
    lab_mem    = glue("{pct1(member_pct_rec)} / {pct1(member_pct_tot)}")
  )

### |- layout (x in table units) ----
show_tracks <- FALSE # dot tracks tested and removed (the % already carry the value)
track_max <- 18 # shared 0-18% track
track_w <- 0.95 # track width in x units

x_dec <- 0.00
x_deaths <- 1.75
x_rec <- 3.55
x_rpct <- 4.85
x_tot <- 6.45
x_tpct <- 7.75
x_mem <- 9.22
grp_a <- c(2.85, 5.55) # "Divided by individual records"
grp_b <- c(5.75, 8.45) # "Divided by expedition totals"
y_grp <- 6.20
y_col <- 5.58

## 5. VISUALIZATION ----

### |- plot aesthetics ----
colors <- get_theme_colors(
  palette = list(
    records = "#722F37",   
    totals  = "#655C55",      
    ink     = "#2C2825",
    muted   = "#72685F",
    rule    = "#DDD7CC",
    track   = "#E4DFD6"
  )
)
clrs <- colors$palette
col_records <- clrs$records
col_totals <- clrs$totals
col_ink <- clrs$ink
col_muted <- clrs$muted
col_rule <- clrs$rule
col_track <- clrs$track

### |- titles and caption ----
title_text <- "The same deaths tell two different stories\nabout Himalayan climbing risk"

subtitle_text <- paste0(
  "The Himalayan Database lists expedition members individually, but hired staff (such as high-altitude\n",
  "workers) mainly when something significant happens: a summit, death, accident or rescue. Both of its tables\n",
  "report the same hired-staff deaths, so dividing them by the individual records gives a higher death share:\n",
  "about six times as high in the 1970s, about 25% higher by the 2010s. All recorded Nepal Himalaya peaks."
)

limit_text <- paste0(
  "Expedition totals count all expedition members, and the hired staff who went above base camp.\n",
  "Neither calculation establishes which group faces greater underlying risk."
)

note_text <- "*2010s = through spring 2019."

caption_text <- paste0(
  note_text, "<br>",
  create_social_caption(
    mm_year = 2026,
    mm_week = 48,
    source_text = "The Himalayan Database, TidyTuesday 2020 week 39 extract"
  )
)

### |- header and cell data ----
headers <- tibble(
  x = c(x_deaths, x_rec, x_rpct, x_tot, x_tpct, x_mem),
  lab = c(
    "Hired deaths\n(same in both)", "Individual\nrecords", "Deaths as %\nof records",
    "Reported above\nbase camp", "Deaths as %\nof totals", "Non-hired members'\ndeath %, records / totals"
  ),
  col = c(col_ink, col_records, col_records, col_totals, col_totals, col_muted)
)
groups <- tibble(
  x0 = c(grp_a[1], grp_b[1]), x1 = c(grp_a[2], grp_b[2]),
  lab = c("Divided by individual records", "Divided by expedition totals"),
  col = c(col_records, col_totals)
)

### |- plot theme ----
base_theme <- create_base_theme(colors)

weekly_theme <- extend_weekly_theme(
  base_theme,
  theme(
    panel.grid = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank(),
    legend.position = "none",
    plot.title = element_text(
      family = title_family, size = rel(1.72), color = col_ink,
      lineheight = 1.05, margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      family = text_family, size = rel(0.78), color = col_muted,
      lineheight = 1.3, margin = margin(b = 6)
    ),
    plot.caption = element_textbox_simple(
      family = cap_family, size = rel(0.45), color = col_muted,
      lineheight = 1.3, margin = margin(t = 12), width = unit(1, "npc")
    ),
    plot.margin = margin(16, 24, 12, 20)
  )
)

theme_set(weekly_theme)

### |- main plot ----
p <- ggplot(ledger) +
  geom_text(
    data = groups, aes(x = (x0 + x1) / 2, y = y_grp, label = lab, color = I(col)),
    family = text_family, fontface = "bold", size = 3.9, vjust = 0
  ) +
  geom_segment(data = groups, aes(
    x = x0, xend = x1, y = y_grp - 0.08, yend = y_grp - 0.08,
    color = I(col)
  ), linewidth = 0.5) +
  geom_text(
    data = headers, aes(x = x, y = y_col, label = lab, color = I(col)),
    family = text_family, size = 3.2, lineheight = 0.95, vjust = 0
  ) +
  geom_segment(aes(x = -0.1, xend = 10.0, y = y - 0.5, yend = y - 0.5), color = col_rule, linewidth = 0.3) +
  geom_text(aes(x = x_dec, y = y, label = decade_lab),
    family = text_family,
    fontface = "bold", size = 4.4, hjust = 0, color = col_ink
  ) +
  geom_text(aes(x = x_deaths, y = y, label = lab_deaths),
    family = text_family,
    fontface = "bold", size = 5.6, color = col_ink
  ) +
  geom_text(aes(x = x_rec, y = y, label = lab_rec),
    family = text_family,
    fontface = "bold", size = 4.8, color = col_records
  ) +
  geom_text(aes(x = x_rpct, y = y + if (show_tracks) 0.12 else 0, label = lab_rpct),
    family = text_family, fontface = "bold", size = 4.8, color = col_records
  ) +
  geom_text(aes(x = x_tot, y = y, label = lab_tot),
    family = text_family,
    fontface = "bold", size = 4.8, color = col_totals
  ) +
  geom_text(aes(x = x_tpct, y = y + if (show_tracks) 0.12 else 0, label = lab_tpct),
    family = text_family, fontface = "bold", size = 4.8, color = col_totals
  ) +
  geom_text(aes(x = x_mem, y = y, label = lab_mem),
    family = text_family,
    size = 3.7, color = col_muted
  ) +
  annotate("text",
    x = -0.1, y = 0.10, label = limit_text, hjust = 0, vjust = 0.5, family = text_family,
    size = 3.5, color = col_ink, lineheight = 1.2
  ) +
  scale_x_continuous(limits = c(-0.1, 10.0), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.25, 6.65), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(title = title_text, subtitle = subtitle_text, caption = caption_text)

if (show_tracks) {
  tracks <- ledger |>
    select(y, hired_pct_rec, hired_pct_tot) |>
    pivot_longer(-y, names_to = "calc", values_to = "pct") |>
    mutate(
      x0  = if_else(calc == "hired_pct_rec", x_rpct, x_tpct) - track_w / 2,
      col = if_else(calc == "hired_pct_rec", col_records, col_totals)
    )
  p <- p +
    geom_segment(
      data = tracks, aes(x = x0, xend = x0 + track_w, y = y - 0.24, yend = y - 0.24),
      color = col_track, linewidth = 1.3, lineend = "round"
    ) +
    geom_point(
      data = tracks, aes(x = x0 + pct / track_max * track_w, y = y - 0.24, color = I(col)),
      size = 2.1
    ) +
    annotate("text",
      x = (grp_a[1] + grp_b[2]) / 2, y = 0.36,
      label = "Dots sit on one shared 0 to 18% track", family = text_family,
      size = 2.9, color = col_muted
    )
}

### |- Preview ----
p + ggview::canvas(width = fig_w, height = fig_h, units = "in")

### |- save ----
out_file <- here::here("2026/Week_48/2026_48.png")

save_ggplot(
  plot = p, file = out_file,
  width = fig_w, height = fig_h, units = "in", dpi = fig_dpi
)

# 6. HELPER FUNCTIONS DOCUMENTATION ----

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

# 7. SESSION INFO ----
sessioninfo::session_info(include_base = TRUE)

# ─ Session info ─────────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Tahoe 26.7.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/New_York
# date     2026-11-29
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ─────────────────────────────────────────────────────────────────────────────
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
# digest         0.6.39  2025-11-19 [1] CRAN (R 4.6.0)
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
# magick       * 2.9.1   2026-02-28 [1] CRAN (R 4.6.0)
# magrittr       2.0.5   2026-04-04 [1] CRAN (R 4.6.0)
# markdown       2.0     2025-03-23 [1] CRAN (R 4.6.0)
# P methods      * 4.6.1   2026-06-25 [1] local
# pacman       * 0.5.1   2019-03-11 [1] CRAN (R 4.6.0)
# P parallel       4.6.1   2026-06-25 [1] local
# pillar         1.11.1  2025-09-17 [1] CRAN (R 4.6.0)
# pkgconfig      2.0.3   2019-09-22 [1] CRAN (R 4.6.0)
# purrr        * 1.2.2   2026-04-10 [1] CRAN (R 4.6.0)
# R.cache        0.17.0  2025-05-02 [1] CRAN (R 4.6.0)
# R.methodsS3    1.8.2   2022-06-13 [1] CRAN (R 4.6.0)
# R.oo           1.27.1  2025-05-02 [1] CRAN (R 4.6.0)
# R.utils        2.13.0  2025-02-24 [1] CRAN (R 4.6.0)
# R6             2.6.1   2025-02-15 [1] CRAN (R 4.6.0)
# ragg           1.5.2   2026-03-23 [1] CRAN (R 4.6.0)
# RColorBrewer   1.1-3   2022-04-03 [1] CRAN (R 4.6.0)
# Rcpp           1.1.2   2026-07-05 [1] CRAN (R 4.6.1)
# readr        * 2.2.0   2026-02-19 [1] CRAN (R 4.6.0)
# rlang          1.3.0   2026-07-05 [1] CRAN (R 4.6.1)
# rprojroot      2.1.1   2025-08-26 [1] CRAN (R 4.6.0)
# rsconnect      1.11.2  2026-09-28 [1] CRAN (R 4.6.1)
# rstudioapi     0.19.0  2026-06-11 [1] CRAN (R 4.6.0)
# S7             0.2.2   2026-04-22 [1] CRAN (R 4.6.0)
# scales       * 1.4.0   2025-04-24 [1] CRAN (R 4.6.0)
# sessioninfo    1.2.4   2026-06-04 [1] CRAN (R 4.6.0)
# showtext     * 0.9-8   2026-03-21 [1] CRAN (R 4.6.0)
# showtextdb   * 3.0     2020-06-04 [1] CRAN (R 4.6.0)
# P stats        * 4.6.1   2026-06-25 [1] local
# stringi        1.8.7   2025-03-27 [1] CRAN (R 4.6.0)
# stringr      * 1.6.0   2025-11-04 [1] CRAN (R 4.6.0)
# styler         1.11.0  2025-10-13 [1] CRAN (R 4.6.0)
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
# ────────────────────────────────────────────────────────────────────────────────────────
# > 
