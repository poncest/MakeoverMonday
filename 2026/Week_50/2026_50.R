## Challenge: #MakeoverMonday 2026 week 50
## Data:      New Year's Resolutions (tweets, Dec 21, 2014 - Jan 2, 2015)

## Author:    Steven Ponce
## Date:      2026-12-13

## Article
# https://www.kaggle.com/datasets/andrewmvd/new-years-resolutions

## Data
# https://www.kaggle.com/datasets/andrewmvd/new-years-resolutions/data

## Citation
# CrowdFlower.com. Data for Everyone. Via Kaggle (andrewmvd), "New Year's Resolutions".

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details.

## Checks behind the copy (guards, text measurement, export checks) live in
## decisions/mm_2026_50_decision_record.R, section "HERO GUARDS".

## 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext, scales, glue,
  ggview, here
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure settings ----
fig_w    <- 10
fig_h    <- 9.2         
fig_dpi  <- 320
out_file <- "2026/Week_50/2026_50.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
text_family  <- fonts$text
title_size   <- 26


## 2. READ IN THE DATA ----
## Every field as character, no NA tokens. tweet_id is unusable (Excel export,
## 6 significant digits) and retweet_count is blank in one contiguous block:
## neither is used here (decision record, section 2).
raw_data <- read_csv(
  here::here("data/2026/New_Year_Resolutions.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)


## 3. EXAMINING THE DATA ----
glimpse(raw_data)


## 4. TIDY DATA ----
## Share of each category WITHIN each gender classification (denominator =
## all tweets in that classification).
cat_short <- c(
  "Personal Growth" = "Personal growth", "Health & Fitness" = "Health & fitness",
  "Humor" = "Humor", "Recreation & Leisure" = "Recreation & leisure",
  "Family/Friends/Relationships" = "Family & relationships", "Finance" = "Finance",
  "Career" = "Career", "Time Management/Organization" = "Time management",
  "Education/Training" = "Education", "Philanthropic" = "Philanthropic"
)

n_class <- raw_data |> count(gender)

shares <- raw_data |>
  count(gender, resolution_category) |>
  mutate(share = 100 * n / sum(n), .by = gender) |>
  select(resolution_category, gender, share) |>
  pivot_wider(names_from = gender, values_from = share) |>
  mutate(
    cat = unname(cat_short[resolution_category]),
    gap = male - female,
    role = case_when(
      cat == "Humor" ~ "focus",
      cat %in% c("Personal growth", "Health & fitness") ~ "next",
      .default = "rest"
    )
  )

### |- reader-facing numbers (built from the data) ----
hum <- filter(shares, role == "focus")
nxt <- filter(shares, role == "next")
rest <- filter(shares, role == "rest")
n_tweets <- nrow(raw_data)
rest_max <- max(abs(rest$gap))
rest_cut <- 1.5
fmt_pp <- function(x) paste0(if_else(x < 0, "\u2212", "+"), number(abs(x), accuracy = 0.1))

hum_lab <- glue(
  "**Humor**  {fmt_pp(hum$gap)} percentage points<br>",
  "{number(hum$male, accuracy = 0.1)}% of tweets classified male<br>",
  "{number(hum$female, accuracy = 0.1)}% of tweets classified female"
)
nxt <- nxt |> mutate(lab = glue("{cat}  {fmt_pp(gap)} points"))
num_word <- c("One", "Two", "Three", "Four", "Five", "Six", "Seven", "Eight", "Nine", "Ten")
## near-coincident dots near 2% (no jitter): name them in the label instead
near2 <- rest |> filter(abs(female - 2) < 0.5, abs(male - 2) < 0.6)
rest_lab <- glue(
  "{num_word[nrow(rest)]} other categories differed by less\n",
  "than {rest_cut} points each ({str_to_lower(num_word[nrow(near2)])} overlap near 2%)"
)


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    accent  = "#722F37",
    mark    = "#7A7068",
    context = "#B9B2A8"
  )
)
col_ink <- clrs$title
col_label <- clrs$label
col_second <- clrs$caption
col_accent <- clrs$palette$accent
col_mark <- clrs$palette$mark
col_context <- clrs$palette$context
role_col <- c(focus = col_accent, `next` = col_mark, rest = col_context)

### |- titles and caption ----
title_text <- "Humor was the biggest divide in New Year's resolution tweets"

subtitle_text <- glue(
  "{comma(n_tweets)} tweets about New Year's resolutions, December 21, 2014 to January 2, 2015.\n",
  "Each dot is one of {str_to_lower(num_word[nrow(shares)])} resolution categories: its share of tweets classified female (across) and male (up)."
)

caption_note <- glue(
  "Gaps are in percentage points: the share among tweets classified male minus the share among tweets classified female. ",
  "Shares are within each classification ({comma(n_class$n[n_class$gender == 'female'])} tweets classified female, ",
  "{comma(n_class$n[n_class$gender == 'male'])} classified male). Gender and resolution category are as classified ",
  "in the dataset; how they were assigned is not documented."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    mm_year = 2026,
    mm_week = 50,
    source_text = "CrowdFlower 'Data for Everyone' via Kaggle"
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
      family = fonts$subtitle, size = 11.5, color = col_second,
      lineheight = 1.3, margin = margin(b = 14)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 7, color = col_second,
      lineheight = 1.35, margin = margin(t = 12), width = unit(1, "npc")
    ),
    panel.grid = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_text(family = text_family, size = 9.5, color = col_second),
    axis.title.x = element_text(family = text_family, size = 10.5, color = col_label, face = "plain", margin = margin(t = 8)),
    axis.title.y = element_text(family = text_family, size = 10.5, color = col_label, face = "plain", margin = margin(r = 8)),
    plot.margin = margin(16, 20, 10, 20) # the title guard reads l + r from here: keep in sync
  )
)

theme_set(weekly_theme)

### |- layout constants ----
ax_max  <- 42    
x_max   <- 56    
diag_lx <- 37.5  

### |- main plot ----
p <- ggplot(shares, aes(female, male)) +
  # equal-share line
  annotate("segment", x = 0, y = 0, xend = ax_max, yend = ax_max, color = col_mark, linewidth = 0.45) +
  annotate("text",
    x = diag_lx - 0.6, y = diag_lx + 0.6, label = "Equal shares", angle = 45,
    family = text_family, size = 3.4, color = col_label, hjust = 0.5, vjust = 0
  ) +
  # vertical gap from the line: the difference in percentage points
  geom_segment(
    data = filter(shares, role != "rest"),
    aes(xend = female, yend = female, color = I(role_col[role])), linewidth = 0.5
  ) +
  geom_point(
    data = filter(shares, role != "rest"), aes(color = I(role_col[role])), size = 3.6
  ) +
  geom_point( # true positions, no jitter; outline keeps near-coincident dots countable
    data = rest, aes(fill = I(col_context)), shape = 21, size = 2.8, stroke = 0.7, color = clrs$background
  ) +
  # labels
  geom_richtext(
    data = hum, aes(label = hum_lab), hjust = 1, nudge_x = -0.9,
    family = text_family, size = 3.7, color = col_accent, fill = NA, label.color = NA,
    lineheight = 1.25
  ) +
  geom_text(
    data = nxt, aes(label = lab), hjust = 0, nudge_x = 0.9,
    family = text_family, size = 3.4, color = col_label
  ) +
  annotate("text",
    x = 10.5, y = 3.2, label = rest_lab, hjust = 0, vjust = 0.5,
    family = text_family, size = 3.4, color = col_label, lineheight = 1.1
  ) +
  # scales
  scale_x_continuous(limits = c(0, x_max), breaks = seq(0, 40, 10), labels = label_percent(scale = 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, ax_max), breaks = seq(0, 40, 10), labels = label_percent(scale = 1), expand = c(0, 0)) +
  coord_equal(clip = "off") +
  labs(
    x = "Share of tweets classified female",
    y = "Share of tweets classified male",
    title = title_text, subtitle = subtitle_text, caption = caption_text
  )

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

# ─ Session info ────────────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Tahoe 26.7.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/Puerto_Rico
# date     2026-12-13
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ────────────────────────────────────────────────────────────────────────────────
# ! package      * version date (UTC) lib source
# base         * 4.6.1   2026-06-25 [?] local
# bit            4.6.0   2025-03-06 [1] CRAN (R 4.6.0)
# bit64          4.8.2   2026-05-19 [1] CRAN (R 4.6.0)
# cli            3.6.6   2026-04-09 [1] CRAN (R 4.6.0)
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
# lifecycle      1.0.5   2026-01-08 [1] CRAN (R 4.6.0)
# lubridate    * 1.9.5   2026-02-04 [1] CRAN (R 4.6.0)
# magrittr       2.0.5   2026-04-04 [1] CRAN (R 4.6.0)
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
# styler         1.11.0  2025-10-13 [1] CRAN (R 4.6.0)
# sysfonts     * 0.8.9   2024-03-02 [1] CRAN (R 4.6.0)
# tibble       * 3.3.1   2026-01-11 [1] CRAN (R 4.6.0)
# tidyr        * 1.3.2   2025-12-19 [1] CRAN (R 4.6.0)
# tidyselect     1.2.1   2024-03-11 [1] CRAN (R 4.6.0)
# tidyverse    * 2.0.0   2023-02-22 [1] CRAN (R 4.6.0)
# timechange     0.4.0   2026-01-29 [1] CRAN (R 4.6.0)
# P tools          4.6.1   2026-06-25 [1] local
# tzdb           0.5.0   2025-03-15 [1] CRAN (R 4.6.0)
# utf8           1.2.6   2025-06-08 [1] CRAN (R 4.6.0)
# P utils        * 4.6.1   2026-06-25 [1] local
# vctrs          0.7.3   2026-04-11 [1] CRAN (R 4.6.0)
# vroom          1.7.1   2026-03-31 [1] CRAN (R 4.6.0)
# withr          3.0.3   2026-06-19 [1] CRAN (R 4.6.0)
# xml2           1.6.0   2026-06-22 [1] CRAN (R 4.6.1)
# 
# [1] /Library/Frameworks/R.framework/Versions/4.6/Resources/library
# 
# * ── Packages attached to the search path.
# P ── Loaded and on-disk path mismatch.
# 
# ───────────────────────────────────────────────────────────────────────────────────────────
# > 
