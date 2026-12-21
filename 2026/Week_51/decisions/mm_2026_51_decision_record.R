## Challenge: #MakeoverMonday 2026 week 51
## Data:      Twelve Days of Christmas (PNC Christmas Price Index, 2026 estimates)
## File:      2026/Week_51/decisions/mm_2026_51_decision_record.R
## Purpose:   build-only evidence behind the copy (Phase 0 first). Not the hero.
##            Every number the copy, the post or the archive cites is printed here,
##            from a run on Steven's machine.
## Author:    Steven Ponce
## Date:      2026-12-21

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, readxl)
Sys.setlocale("LC_ALL", "en_US.UTF-8")


## 1. READ (every cell text, no NA tokens) ----
data_file <- here::here("data/2026/twelve_days_of_christmas.xlsx")
stopifnot(file.exists(data_file))
raw_data <- read_excel(data_file, col_types = "text", na = character())
stopifnot(identical(names(raw_data), c("Day", "Gift Received", "2026 Estimated Value")),
          nrow(raw_data) == 12)
print(raw_data, n = Inf)
d <- raw_data |>
  set_names(c("day", "gift", "set_price")) |>
  mutate(day = as.integer(day), set_price = as.numeric(set_price),
         times_received = 13L - day, song_cost = set_price * times_received)


## 2. PHASE 0 (printed even when clean) ----

### |- (1) field arithmetic ----
stopifnot(setequal(d$day, 1:12), all(d$set_price > 0), !anyNA(d$set_price))
print(range(d$set_price))                           # 156.16 .. 17000
# prices are per SET (PNC prices one set of each gift), not per item. DISCLOSURE.
# The partridge price includes the pear tree. DISCLOSURE at the mark / caption.
cat("index (one set each):", sum(d$set_price), "\n")                         # 52983.24
cat("true cost (every verse):", sum(d$song_cost), "\n")                      # 223602.76
cat("core index (no swans):", sum(d$set_price[d$day != 7]), "\n")            # 39595.74
cat("sets delivered:", sum(d$times_received), " gifts:", sum(d$day * d$times_received), "\n")  # 78  364

### |- (2) NA meaning ----
print(map_int(raw_data, ~ sum(str_trim(.x) %in% c("", "NA", "N/A"))))      # all 0

### |- (3) coverage: all 12 gifts, one row each ----
print(count(d, day) |> filter(n != 1))                                       # 0 rows

### |- (4) provenance ----
# PNC Christmas Price Index page (read 2026-12-21): 2026 set prices match all 12
# rows exactly. PNC publishes the index ($52,983.24, +2.7%), the True Cost of
# Christmas (364 gifts, $223,602.76, +2.1%) and the core index without swans
# ($39,595.74). Maids are priced from USDA wage growth (2025 restated). PNC does
# NOT publish each gift's share of the True Cost or a goods / services split.

### |- (5) tails ----
d |> arrange(desc(set_price)) |> select(gift, set_price, song_cost) |> print()
d |> arrange(desc(song_cost)) |> select(gift, set_price, song_cost) |> print()
# lords top once ($17,000); swans top across every verse ($80,325)

### |- (6) reconciliation against PNC's published totals ----
stopifnot(round(sum(d$set_price), 2) == 52983.24,
          round(sum(d$song_cost), 2) == 223602.76,
          round(sum(d$set_price[d$day != 7]), 2) == 39595.74)

## Routing (Constraint / Disclosure / Candidate): see the session table; mirrored
## in the archive entry. Candidate B (2025 changes) rejected before enrichment.


## 3. CANDIDATE A AND ITS CHECKS ----
g <- read_csv(here::here("2026/Week_51/decisions/mm_2026_51_gift_groups.csv"),
              col_types = cols(.default = col_character()), na = character()) |>
  mutate(day = as.integer(day))
stopifnot(identical(g$gift, d$gift))               # generator output matches the workbook
dg <- left_join(d, select(g, day, group), by = "day")
shares <- dg |>
  summarise(once = sum(set_price), song = sum(song_cost), n_sets = sum(times_received),
            n_gifts = sum(day * times_received), .by = group) |>
  mutate(once_pct = 100 * once / sum(once), song_pct = 100 * song / sum(song))
print(shares)
# Services 65.8 -> 45.2; Bird gifts 31.1 -> 48.9; Gold rings 3.1 -> 5.9
# share vs dollars (Key takeaways bullet 2): services' dollars grow, their share falls
svc <- filter(shares, group == "Services")
cat(sprintf("services: %s one set -> %s every verse (x%.1f); total x%.1f\n",
            dollar(svc$once, accuracy = 1), dollar(svc$song, accuracy = 1),
            svc$song / svc$once, sum(shares$song) / sum(shares$once)))
# expected: $34,876 -> $101,157 (x2.9); total x4.2
cat("leader margin, every verse: birds - services =",
    round(diff(rev(shares$song_pct[shares$group %in% c("Services", "Bird gifts")])), 1), "pp\n")
# 3.7 pp: birds may be named the largest group; "mostly birds" is FALSE (48.9 < 50)

# rank stability (pasted readout, reproduced here)
cat("Spearman, once vs every verse:", round(cor(d$set_price, d$song_cost, method = "spearman"), 3), "\n")  # 0.811
pairs <- combn(12, 2)
cat("pairs in the same order:", sum(sign(d$set_price[pairs[1, ]] - d$set_price[pairs[2, ]]) ==
                                     sign(d$song_cost[pairs[1, ]] - d$song_cost[pairs[2, ]])), "of 66\n")   # 56


## 4. HERO GUARDS (run AFTER the hero has saved the PNG) ----
## Hero promoted to 2026_51.R on 2026-12-21.
hero_file <- here::here("2026/Week_51/2026_51.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "raw_data", "groups", "gift_lab",
          "gifts", "cells", "grp_levels", "shares", "index_usd", "song_usd", "n_sets", "n_gifts",
          "svc_once", "svc_song", "fmt_pct", "fmt_usd", "fmt_cents", "basis_lab", "span",
          "title_text", "subtitle_text", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
h$col_svc <- "#722F37"; h$col_bird <- "#7A7068"; h$col_ring <- "#A8843C"   # used by span() calls
for (i in which(assigned %in% take)) eval(hero[[i]], envir = h)

### |- counts and claims ----
stopifnot(
  round(h$index_usd, 2) == 52983.24, round(h$song_usd, 2) == 223602.76,
  h$n_sets == 78, h$n_gifts == 364, nrow(h$cells) == 78,
  !anyNA(h$gifts$group), identical(h$gifts$gift, h$gifts$gift_check),
  # "nearly two-thirds" and "under half"
  h$svc_once < 2 / 3, h$svc_once > 0.6, h$svc_song < 0.5,
  round(100 * h$svc_once, 1) == 65.8, round(100 * h$svc_song, 1) == 45.2,
  # swans overtake lords across every verse (shown in the bars, not in the title)
  h$gifts$song_cost[h$gifts$day == 7] > h$gifts$song_cost[h$gifts$day == 10]
)

### |- rounding agreement ----
pct_disp <- h$shares |> mutate(p = round(100 * pct, 1)) |> summarise(s = sum(p), .by = basis)
print(pct_disp)                                     # 100.0 and 100.0
stopifnot(all(abs(pct_disp$s - 100) < 1e-9))
# cost labels: rounded dollars of the exact product; caption says "rounded to the dollar"
stopifnot(identical(h$gifts$cost_lab, dollar(h$gifts$set_price * h$gifts$times_received, accuracy = 1)))

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_squish(str_remove_all(
  paste(c(h$title_text, h$subtitle_text, h$caption_note, h$basis_lab), collapse = " "),
  "<[^>]+>|\\*\\*"
)))
stopifnot(length(copy_all) == 1)
banned <- c("wage", " paid", "mostly", "surprising", "substantial", "performer",
            "human services", "inflation", "spend more")
required <- c("one set of each gift", "every verse", "364 gifts", "78 sets", "pear tree",
              "rounded to the dollar", "estimated prices", "nearly two-thirds", "under half")
print(banned[str_detect(copy_all, fixed(banned))])           # expected: character(0)
stopifnot(!any(str_detect(copy_all, fixed(banned))))
stopifnot(all(str_detect(copy_all, fixed(required))))

### |- title fits in two lines on the save device (measured, real font) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families(),
          showtext::showtext_opts()$dpi == h$fig_dpi)
measure_in <- function(txt, family, size) {
  grid::convertWidth(grid::grobWidth(grid::textGrob(txt,
    gp = grid::gpar(fontfamily = family, fontsize = size))), "in", valueOnly = TRUE)
}
tmp <- tempfile(fileext = ".png")
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
title_w <- measure_in(h$title_text, family = title_family, size = h$title_size)
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72   # plot.margin l + r in pt -> keep in sync with the hero theme
cat(sprintf("title width %.2f in = %.2f lines of %.2f in\n", title_w, title_w / available, available))
stopifnot(title_w / available <= 1.85)  # textbox wraps; keep it to two lines with room

### |- saved PNG (judge the written file, not the preview) ----
png_info <- magick::image_info(magick::image_read(here::here(h$out_file)))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(
  png_info$width == round(h$fig_w * h$fig_dpi),
  abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
  round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi
)

cat("hero guards: all passed\n")
