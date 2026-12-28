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
fig_h    <- 11 # coord_fixed(): set so the panel fills the width (guarded in the record)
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
n_2026    <- annual |> filter(year == 2026) |> pull(cases)
n_since   <- annual |> filter(between(year, 2000, 2025)) |> pull(cases) |> sum()
n_years   <- annual |> filter(between(year, 2000, 2025)) |> nrow()
pre_year  <- annual |> filter(between(year, 1953, 1962)) |> pull(cases) |> mean()
per_day   <- pre_year / 365
days_2026  <- n_2026 / per_day
days_since <- n_since / per_day

### |- one cell = one average pre-vaccine day; a partial day is a partial cell ----
cell <- 0.9 # drawn side of a 1 x 1 grid cell
day_cells <- function(days, x0, y0) {
  tibble(i = seq_len(ceiling(days)) - 1) |>
    mutate(
      xmin = x0 + i %/% 7, xmax = xmin + cell,
      ymin = y0 + i %% 7, ymax = ymin + cell * pmin(1, days - i)
    )
}

y_band <- 7.32 # bottom of the upper half-year band

# The old year: two half-year bands of 26 weeks; the 365th day starts week 53
year_cells <- bind_rows(
  day_cells(26 * 7, 0, y_band),
  day_cells(365 - 26 * 7, 0, 0)
)

# Modern totals: same cell, shared baseline, standing over the outlined week
x_since <- 11.5
x_2026  <- 13
y_base  <- 17.42
since_cells <- day_cells(days_since, x_since, y_base)
now_cells   <- day_cells(days_2026, x_2026, y_base)
equiv_cells <- day_cells(days_2026, x_2026, y_band) # the same total, filling one week of the old year


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(accent = "#722F37", mark = "#7A7068", context = "#C9C4BA")
)
col_ink     <- clrs$title
col_label   <- clrs$label
col_second  <- clrs$caption
col_accent  <- clrs$palette$accent
col_mark    <- clrs$palette$mark
col_context <- clrs$palette$context

### |- titles and caption ----
title_text <- "Measles came back. How far back?"

subtitle_text <- glue(
  "So far in 2026, the US has reported more measles cases than in the previous {n_years} years combined.\n",
  "In an average year before the 1963 vaccine, that was about a week's worth of reported cases."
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
lab_2026  <- "2026, through December 17"
lab_since <- "2000\u20132025 combined"
lab_year  <- glue("One average year before the vaccine: {comma(pre_year, accuracy = 1)} reported cases")
lab_cell  <- "365 squares represent one year, shown in two rows"
lab_week  <- "The 2026 total would fill about one week"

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
cells_layer <- function(data, fill) {
  geom_rect(
    data = data, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = fill
  )
}
label_layer <- function(x, y, label, size, color, ...) {
  annotate("text", x = x, y = y, label = label, size = size, color = color, ...)
}

# Numerals keep the same ratio as the totals they name
num_2026  <- 29
num_since <- num_2026 * n_since / n_2026

pad <- (1 - cell) / 2 # clearance between the bracketed week and its outline

p <- ggplot() +
  # Geoms
  cells_layer(year_cells, col_context) +
  cells_layer(since_cells, col_mark) +
  cells_layer(now_cells, col_accent) +
  cells_layer(equiv_cells, col_accent) +
  # One average week, outlined in ink; the unfilled part stays pale
  annotate(
    "rect",
    xmin = x_2026 - pad, xmax = x_2026 + cell + pad, ymin = y_band - pad, ymax = y_band + 6 + cell + pad,
    fill = NA, color = col_ink, linewidth = 1
  ) +
  label_layer(x_2026 - pad, y_band + 7.45, lab_week, 4.6, col_accent, hjust = 0, fontface = "bold", family = text_family) +
  # Modern totals
  label_layer(x_2026 + 1.5, y_base + 1.75, comma(n_2026), num_2026, col_accent, hjust = 0, vjust = 0, fontface = "bold", family = title_family) +
  label_layer(x_2026 + 1.55, y_base + 0.5, lab_2026, 5, col_accent, hjust = 0, fontface = "bold", family = text_family) +
  label_layer(x_since - 0.6, y_base + 1.75, comma(n_since), num_since, col_label, hjust = 1, vjust = 0, fontface = "bold", family = title_family) +
  label_layer(x_since - 0.6, y_base + 0.5, lab_since, 5, col_label, hjust = 1, family = text_family) +
  # The old year
  label_layer(0, y_band + 8.45, lab_year, 4.6, col_ink, hjust = 0, fontface = "bold", family = text_family) +
  label_layer(0, y_band + 7.45, lab_cell, 4.2, col_label, hjust = 0, family = text_family) +
  # Scales
  scale_x_continuous(limits = c(0, 26 + cell), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, y_base + 6.4), expand = c(0, 0)) +
  coord_fixed(clip = "off") +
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
