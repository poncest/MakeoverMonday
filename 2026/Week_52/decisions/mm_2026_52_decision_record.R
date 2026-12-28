## Challenge: #MakeoverMonday 2026 week 52
## Data:      US measles cases by year (CDC via Our World in Data)
## File:      2026/Week_52/decisions/mm_2026_52_decision_record.R
## Purpose:   build-only evidence behind the copy. Not the hero.
## Order:     run the hero first (it saves the PNG), then this file.
## Author:    Steven Ponce
## Date:      2026-12-28

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, magick, ragg, showtext)
Sys.setlocale("LC_ALL", "en_US.UTF-8")


## 1. FROZEN COPY v LIVE FILE ----
## The hero reads the frozen copy. Years to 2024 must match the live file exactly;
## 2025 and 2026 are preliminary at CDC, so changes there are printed, not failed.
frozen <- read_csv(here::here("data/2026/measles_us_annual.csv"), col_types = "in")
live_url <- "https://ourworldindata.org/grapher/number-of-measles-cases.csv?v=1&csvType=full&useColumnShortNames=false"
live <- read.csv(live_url, colClasses = "character")
live <- tibble(
  year = as.integer(live[[grep("^year$", names(live), ignore.case = TRUE)]]),
  live = as.numeric(live[[ncol(live)]])
)
both <- left_join(frozen, live, by = "year")
print(filter(both, is.na(live) | cases != live))   # empty = identical
stopifnot(!anyNA(both$live), with(filter(both, year <= 2024), all(cases == live)))
cat("frozen copy matches the live file through 2024\n")


## 2. SERIES AND CLAIMS ----
s   <- deframe(frozen)
tot <- function(a, b) sum(s[as.character(a:b)])
stopifnot(!anyDuplicated(frozen$year), all(1938:2026 %in% frozen$year), !anyNA(frozen$cases))
pre <- tot(1953, 1962) / 10
cat("2026:", s[["2026"]], " 2000-2025:", tot(2000, 2025), " ratio", round(s[["2026"]] / tot(2000, 2025), 2),
    "\n1953-62 mean:", round(pre), " range", range(s[as.character(1953:1962)]),
    "\n2026 in days: average year", round(s[["2026"]] / (pre / 365), 2),
    " highest / lowest year", round(s[["2026"]] / (range(s[as.character(1953:1962)])[2:1] / 365), 1),
    " at 11,500 cases", round(11500 / (pre / 365), 1), "\n")


## 3. NOTES ----
## Scorecard, sweep and render verdicts: mm_2026_52_evaluation.md


## 4. HERO GUARDS (run AFTER the hero has saved the PNG) ----
hero_file <- here::here("2026/Week_52/2026_52.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "subtitle_size", "raw_data", "annual",
          "n_2026", "n_since", "n_years", "pre_year", "share_2026", "weeks_2026",
          "bar_max", "bars", "strip_y", "weeks", "links",
          "title_text", "subtitle_text", "caption_note",
          "lab_2026", "lab_since", "lab_link1", "lab_link2", "lab_link3", "lab_year", "lab_weeks")
stopifnot(all(take %in% assigned))
h <- new.env()
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- read and numbers ----
stopifnot(all(map_lgl(h$raw_data, is.character)), nrow(h$raw_data) == 89)
stopifnot(h$n_2026 == 9210, h$n_since == 6774, h$n_years == 26, round(h$pre_year) == 530216)
stopifnot(h$n_2026 > h$n_since)                         # "more than in the previous 26 years combined"
stopifnot(h$weeks_2026 > 0.8, h$weeks_2026 < 1.2)       # "about one week"

### |- geometry (G2): bars share one scale, strip is one full year, lines join the same 9,210 ----
b <- h$bars
stopifnot(abs(b$xmax[1] / b$xmax[2] - h$n_since / h$n_2026) < 1e-9, diff(b$ymax - b$ymin) < 1e-9)
stopifnot(nrow(h$weeks) == 52, min(h$weeks$xmin) == 0, abs(max(h$weeks$xmax) - 1) < 1e-9)
stopifnot(abs(h$share_2026 - h$n_2026 / h$pre_year) < 1e-12)
stopifnot(all(h$links$x == c(0, b$xmax[2])), all(h$links$xend == c(0, h$share_2026)),
          all(h$links$y == b$ymin[2]), all(h$links$yend == h$strip_y[2]))

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_remove_all(
  paste(c(h$title_text, h$subtitle_text, h$caption_note, h$lab_2026, h$lab_since, h$lab_link1, h$lab_link2, h$lab_link3, h$lab_year, h$lab_weeks), collapse = " "),
  "<[^>]+>"
)) |> str_replace_all("\\s+", " ")
stopifnot(length(copy_all) == 1)
banned   <- c(" only a ", " just ", "since 1991", "record", "infected", "six days", "fit inside")
required <- c("through december 17", "provisional", "reported", "average year", "1963 vaccine", "26 years",
              "so far in 2026", "those same 9,210 cases would have represented about one week of an average pre-vaccine year", "unadjusted for population growth")
stopifnot(!any(str_detect(copy_all, fixed(banned))))
stopifnot(all(str_detect(copy_all, fixed(required))))

### |- title and subtitle fit on the save device (measured, real font) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families(),
          showtext::showtext_opts()$dpi == h$fig_dpi)
measure_in <- function(txt, family, size, face = "bold") {
  grid::convertWidth(grid::grobWidth(grid::textGrob(txt,
    gp = grid::gpar(fontfamily = family, fontface = face, fontsize = size))), "in", valueOnly = TRUE)
}
tmp <- tempfile(fileext = ".png")
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
title_w <- measure_in(h$title_text, title_family, h$title_size)
sub_w   <- map_dbl(str_split_1(as.character(h$subtitle_text), "\n"), measure_in,
                   family = get_font_families()$subtitle, size = h$subtitle_size, face = "plain")
link_w  <- measure_in(h$lab_link3, get_font_families()$text, 4.8 * ggplot2::.pt, face = "plain")
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72   # plot.margin l + r in pt -> keep in sync with the hero theme
cat(sprintf("title %.2f in, subtitle %s in, of %.2f in available\n", title_w, paste(round(sub_w, 2), collapse = " / "), available))
stopifnot(all(title_w <= available))
stopifnot(all(sub_w <= available))
# annotation stays clear of the diagonal: its last line (y = 4.46, bottom about 4.26) against the line there
link_end  <- 0.02 + link_w / available
diag_at   <- approx(c(h$strip_y[2], h$bars$ymin[2]), c(h$share_2026, h$bar_max), xout = 4.26)$y
cat(sprintf("annotation ends at %.2f, diagonal at %.2f\n", link_end, diag_at))
stopifnot(diag_at - link_end > 0.015)

### |- saved PNG (judge the written file, not the preview) ----
png_path <- here::here(h$out_file)
png_img  <- magick::image_read(png_path)
png_info <- magick::image_info(png_img)
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(
  png_info$width == round(h$fig_w * h$fig_dpi),
  abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
  round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi
)
# the strip spans the full text width
px   <- as.integer(magick::image_data(png_img, "rgb")[, , ]); dim(px) <- c(3, png_info$width, png_info$height)
line_px <- abs(px[1, , ] - 0x8C) + abs(px[2, , ] - 0x84) + abs(px[3, , ] - 0x7C) < 12
gx <- range(which(rowSums(line_px) > 100)); edge <- 20 / 72 * h$fig_dpi
cat("strip spans", gx[1], "to", gx[2], "px; margins at", round(edge), "and", round(png_info$width - edge), "\n")
stopifnot(gx[1] >= edge - 6, gx[1] < edge + 0.03 * png_info$width, abs(gx[2] - (png_info$width - edge)) <= 12)

cat("hero guards: all passed\n")
