## Challenge: #MakeoverMonday 2026 week 50
## Data:      New Year's Resolutions (tweets, Dec 21 2014 - Jan 2 2015)
## File:      2026/Week_50/decisions/mm_2026_50_decision_record.R
## Purpose:   build-only evidence behind the copy (Phase 0 first). Not the hero.
##            Every number the copy, the post or the archive cites is printed here,
##            from a run on Steven's machine.
## Author:    Steven Ponce
## Date:      2026-12-13

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, janitor)
Sys.setlocale("LC_ALL", "en_US.UTF-8")


## 1. READ (every field character, no NA tokens) ----
data_file <- here::here("data/2026/New_Year_Resolutions.csv")
stopifnot(basename(data_file) == "New_Year_Resolutions.csv", file.exists(data_file))

raw_data <- read_csv(
  data_file,
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
) |>
  clean_names()

### |- read guard ----
stopifnot(
  all(map_lgl(raw_data, is.character)),
  identical(names(raw_data), c(
    "gender", "resolution_category", "retweet_count", "text",
    "tweet_date", "tweet_id", "tweet_state", "tweet_region"
  ))
)
print(problems(raw_data))
literal_na <- map_int(raw_data, ~ sum(str_to_upper(str_trim(.x)) %in% c("NA", "N/A", "NULL")))
print(literal_na)          # expected: all 0
blank <- map_int(raw_data, ~ sum(str_trim(.x) == ""))
print(blank)               # expected: retweet_count 1866, everything else 0
print(nrow(raw_data))      # expected: 5002 (Kaggle page states 5,011 tweets)


## 2. PHASE 0 (printed even when clean) ----

### |- (1) field arithmetic ----
# tweet_id is TEXT like "5,50363E+17": an Excel export in a decimal-comma locale,
# rounded to 6 significant digits. A default read_csv() treats the comma as a
# grouping mark -> 5.50363e+22. The real ids (18 digits) are not recoverable.
raw_data |>
  count(id_shape = str_replace_all(tweet_id, "[0-9]", "9"), sort = TRUE) |>
  print()
cat("unique tweet_id strings:", n_distinct(raw_data$tweet_id), "of", nrow(raw_data), "\n")
# expected 1559 of 5002 -> tweet_id cannot identify, deduplicate or join. CONSTRAINT.

rt_n <- suppressWarnings(as.numeric(raw_data$retweet_count))
print(summary(rt_n))
print(quantile(rt_n, c(.5, .9, .95, .99, 1), na.rm = TRUE))

### |- (2) NA meaning: retweet_count blanks are ONE contiguous block ----
rc_runs <- raw_data |>
  mutate(row = row_number(), blank = retweet_count == "") |>
  mutate(run = consecutive_id(blank)) |>
  summarise(blank = first(blank), n = n(), first_row = min(row), last_row = max(row), .by = run)
print(rc_runs)   # expected: 2 runs -- rows 1-3136 filled, rows 3137-5002 blank

raw_data |>
  mutate(date = mdy(tweet_date), blank = retweet_count == "") |>
  summarise(n = n(), blank = sum(blank), .by = date) |>
  arrange(date) |>
  print(n = Inf)
# expected: Dec 21-29 all blank; Dec 30 310/383 blank; Dec 31 113/1529; Jan 1-2 none.
# Blank = systematic missingness (one contiguous block, dated), not zero. The
# mechanism (e.g. a second collection batch) is a hypothesis, NOT verified.
# CONSTRAINT: retweets deprioritised; any retweet figure is limited to the
# filled rows (mostly Dec 31 - Jan 2) and still faces repeated original-tweet
# counts on "RT @" rows and the one-tweet tail below.

rt_prefix <- str_detect(raw_data$text, "^\\s*RT @")
print(table(rt_prefix = rt_prefix, rc_blank = raw_data$retweet_count == ""))
# expected 635 "RT @" rows; their retweet_count is the ORIGINAL tweet's count,
# so the same count can appear on the original and on its retweets. DISCLOSURE.

### |- (3) coverage by the main groupings ----
raw_data |> count(gender) |> print()                  # expected 2490 female / 2512 male
raw_data |> count(resolution_category, sort = TRUE) |> print()   # 10 classes
raw_data |> count(tweet_region, sort = TRUE) |> print()
raw_data |> count(tweet_state, sort = TRUE) |> print(n = Inf)    # 51 incl. DC
raw_data |>
  distinct(tweet_state, tweet_region) |>
  count(tweet_state) |>
  filter(n > 1) |>
  print()                                             # expected: 0 rows
raw_data |>
  count(date = mdy(tweet_date)) |>
  print(n = Inf)                                      # 13 days, Dec 21 - Jan 2

### |- (4) provenance ----
# Kaggle (andrewmvd/new-years-resolutions), downloaded 2026-12-13: BYTE-IDENTICAL
# to the MM file (SHA-256 d54874e486d4c20c02bea975297d78bb661da3311b19aa5cf98a1d68b4ff5459,
# 769,745 bytes). So MM dropped no fields and no rows; the Excel round trip
# (tweet_id above), BOM and comma delimiter are in the Kaggle file itself.
# The Kaggle page text is stale against its own file: it says ';' delimiter
# (the file is comma-delimited) and 5,011 tweets (the file has 5,002).
# Kaggle's column-profile card (the MM "original") shows fields the file does
# not have (name, resolution_topics) and 5,589 rows; its values look like a
# mis-split of a fuller version. UNEXPLAINED -- no claim rests on it.
# The CrowdFlower original (credited by Kaggle) is not available to us.
# Field definitions not documented: how gender and resolution_category were
# assigned, how tweets were sampled, the reference time zone of tweet_date.
# -> "recorded" / "classified as" in copy.
cat("Kaggle file identical:",
    identical(unname(tools::md5sum(data_file)), "2448821780ac0217199cf2b71d1ee3e4"), "\n")  # MD5 of the Kaggle download
cat("texts with embedded newlines:", sum(str_detect(raw_data$text, "\n")), "\n")      # 353
cat("texts with '??' mojibake:", sum(str_detect(raw_data$text, fixed("??"))), "\n")   # 797
cat("duplicate texts:", sum(duplicated(raw_data$text)), "\n")                         # 1

### |- (5) tails ----
raw_data |>
  mutate(rt = rt_n) |>
  slice_max(rt, n = 8, with_ties = TRUE) |>
  select(rt, resolution_category, tweet_date, text) |>
  print(width = Inf)
# expected: one Finance retweet (4,234) = ~30% of all recorded retweets ->
# any category-level retweet total is one tweet. CONSTRAINT.
cat("top tweet share of recorded retweets:",
    round(max(rt_n, na.rm = TRUE) / sum(rt_n, na.rm = TRUE) * 100, 1), "%\n")

### |- (6) reconciliation ----
# MM file = Kaggle file (exact match, section 4 above). The page's "5,011
# tweets" does not match its own file (5,002): a description discrepancy, not
# rows removed by MM. Kaggle profile figures (5,589 rows / 86% missing) do not
# reproduce from the file and stay off the chart.

## Routing (Constraint / Disclosure / Candidate) and the stopping rule:
## see the Phase 0 table in the session; mirrored in the archive entry.


## 3. EVIDENCE SCORECARD / ROBUSTNESS CHECKS ----
## Criteria E1-E5 declared in decisions/mm_2026_50_evaluation.md before scoring.
## Sandbox (pandas) values noted beside each check; copy cites THIS script's output.
set.seed(50)
n_perm <- 10000

sc <- raw_data |>
  mutate(
    date   = mdy(tweet_date),
    block  = if_else(retweet_count == "", "blank", "filled"),
    is_rt  = str_detect(text, "^\\s*RT @"),
    src    = str_match(text, "^\\s*RT @(\\w+)")[, 2],
    humor  = resolution_category == "Humor",
    late   = date >= ymd("2014-12-31"),
    male   = gender == "male"
  )

humor_gap <- function(d) (mean(d$humor[d$male]) - mean(d$humor[!d$male])) * 100
humor_ci <- function(d) {
  m <- d$humor[d$male]; f <- d$humor[!d$male]
  g <- mean(m) - mean(f)
  se <- sqrt(mean(m) * (1 - mean(m)) / length(m) + mean(f) * (1 - mean(f)) / length(f))
  round(c(gap = g, lo = g - 1.96 * se, hi = g + 1.96 * se) * 100, 2)
}

### |- A: Humor share, male minus female ----
sc |>
  summarise(n = n(), share = mean(humor) * 100, n_humor = sum(humor), .by = gender) |>
  print()                                   # 640 / 2512 = 25.5%; 369 / 2490 = 14.8%
print(humor_ci(sc))                          # 10.66 [8.46, 12.86]

# E1 instrument base rate: gender-label permutation null
null_a <- replicate(n_perm, {
  p <- sample(sc$male)
  (mean(sc$humor[p]) - mean(sc$humor[!p])) * 100
})
cat("E1 share of null >= observed:", mean(null_a >= humor_gap(sc)),
    " null 99th:", round(quantile(null_a, .99), 2), "\n")      # 0 ; ~2.6
# ... and what the coding makes typical: the male-female gap in every category
sc |>
  count(gender, resolution_category) |>
  mutate(share = n / sum(n) * 100, .by = gender) |>
  select(-n) |>
  pivot_wider(names_from = gender, values_from = share) |>
  mutate(gap_pp = male - female) |>
  arrange(gap_pp) |>
  print()                                    # Humor +10.7 largest; Personal Growth -7.1

# E2 strata (same direction, >= half of 10.66 = 5.33)
list(
  filled = filter(sc, block == "filled"), blank = filter(sc, block == "blank"),
  non_rt = filter(sc, !is_rt), rt_only = filter(sc, is_rt),
  before_dec31 = filter(sc, !late), dec31_jan2 = filter(sc, late)
) |>
  map_dbl(humor_gap) |>
  round(2) |>
  print()   # 9.60 12.07 11.21 7.69 12.56 9.36
lodo <- map_dbl(unique(sc$date), ~ humor_gap(filter(sc, date != .x)))
cat("leave-one-day-out range:", round(range(lodo), 2), "\n")   # 10.05 11.62
sc |>
  summarise(n = n(), gap = humor_gap(pick(everything())), .by = date) |>
  arrange(date) |>
  print(n = Inf)   # small days swing (-2.3 to 36.4): DISCLOSURE, never a per-day claim

# E4 one member: drop every RT whose source account repeats + duplicate texts
shared_src <- !is.na(sc$src) & (duplicated(sc$src) | duplicated(sc$src, fromLast = TRUE))
sc_e4 <- sc[!shared_src, ] |> distinct(text, .keep_all = TRUE)
cat("E4 n =", nrow(sc_e4), "\n"); print(humor_ci(sc_e4))      # 4975 ; 10.66 [8.45, 12.87]

### |- B: category mix, before Dec 31 vs Dec 31 - Jan 2 ----
mix <- function(d, by) {
  d |>
    count(resolution_category, grp = {{ by }}) |>
    mutate(share = n / sum(n) * 100, .by = grp) |>
    select(-n) |>
    pivot_wider(names_from = grp, values_from = share) |>
    mutate(diff = `TRUE` - `FALSE`) |>
    arrange(diff)
}
print(mix(sc, late))                                         # max |diff| 4.0 (Humor) -> E3 FAIL
print(chisq.test(table(sc$resolution_category, sc$late)))    # E1 pass
print(mix(filter(sc, block == "filled"), date >= ymd("2015-01-01")))  # Humor +1.1 -> E2 FAIL
print(mix(filter(sc, block == "blank"), date >= ymd("2014-12-30")))   # Humor +4.2

### |- C: regional sameness needs a null ----
overall <- sc |> count(resolution_category) |> mutate(o = n / sum(n) * 100) |> select(-n)
max_dev <- function(region) {
  tibble(resolution_category = sc$resolution_category, region = region) |>
    count(region, resolution_category) |>
    mutate(s = n / sum(n) * 100, .by = region) |>
    left_join(overall, by = "resolution_category") |>
    summarise(m = max(abs(s - o))) |>
    pull(m)
}
obs_c <- max_dev(sc$tweet_region)
null_c <- replicate(2000, max_dev(sample(sc$tweet_region)))
cat("C max deviation", round(obs_c, 2), "| share of null <= obs:", mean(null_c <= obs_c),
    "| null median", round(median(null_c), 2), "\n")   # 2.03 | ~0.53 | ~1.97 -> no narrower than chance


## 4. HERO GUARDS (run AFTER the hero has saved the PNG) ----
## Hero promoted 2026-12-13 from 2026_50_hero.R (temporary name) to 2026_50.R;
## hero_file changed in the same step.
hero_file <- here::here("2026/Week_50/2026_50.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
# Every object the guards need; evaluated in file order (nxt is assigned twice)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "raw_data", "cat_short",
          "n_class", "shares", "hum", "nxt", "rest", "n_tweets", "rest_max", "rest_cut",
          "fmt_pp", "hum_lab", "num_word", "near2", "rest_lab", "title_text", "subtitle_text", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
for (i in which(assigned %in% take)) eval(hero[[i]], envir = h)

### |- read and counts (values printed in sections 2-3) ----
stopifnot(
  nrow(h$raw_data) == 5002,
  identical(sort(h$n_class$n), c(2490L, 2512L)),
  nrow(h$shares) == 10, !anyNA(h$shares$cat),
  nrow(h$rest) == 7,
  round(h$hum$male, 1) == 25.5, round(h$hum$female, 1) == 14.8, round(h$hum$gap, 1) == 10.7,
  isTRUE(all.equal(sort(round(h$nxt$gap, 1)), c(-7.1, -3.9))),
  h$rest_max < h$rest_cut, round(h$rest_max, 2) == 1.34,
  # Humor is the largest absolute gap (the title's "biggest")
  h$shares$cat[which.max(abs(h$shares$gap))] == "Humor",
  nrow(h$near2) == 3   # the "three overlap near 2%" label
)
# rounding agreement: displayed gap = displayed male - displayed female
stopifnot(round(round(h$hum$male, 1) - round(h$hum$female, 1), 1) == round(h$hum$gap, 1))

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_squish(str_remove_all(
  paste(c(h$title_text, h$subtitle_text, h$caption_note, h$hum_lab, h$rest_lab, h$nxt$lab), collapse = " "),
  "<[^>]+>|\\*\\*"
)))
stopifnot(length(copy_all) == 1)
banned <- c(" men ", " women", "funnier", "funny", "serious", "more likely", "joke", "behav",
            "prefer", "all resolutions", "americans", "people")
required <- c("classified female", "classified male", "within each classification",
              "percentage points", "not documented", "tweets", "less than 1.5 points")
print(banned[str_detect(copy_all, fixed(banned))])           # expected: character(0)
stopifnot(!any(str_detect(copy_all, fixed(banned))))
stopifnot(all(str_detect(copy_all, fixed(required))))

### |- title fits on the save device (measured, real font) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families(),
          showtext::showtext_opts()$dpi == h$fig_dpi)
measure_in <- function(txt, family, size, face = "plain") {
  grid::convertWidth(grid::grobWidth(grid::textGrob(txt,
    gp = grid::gpar(fontfamily = family, fontface = face, fontsize = size))), "in", valueOnly = TRUE)
}
tmp <- tempfile(fileext = ".png")
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
title_w <- measure_in(h$title_text, family = title_family, size = h$title_size)
# plain element_text subtitle does not wrap: every line must fit too
sub_w <- map_dbl(str_split_1(h$subtitle_text, "\n"), measure_in,
                 family = get_font_families()$subtitle, size = 11.5, face = "plain")
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72   # plot.margin l + r in pt -> keep in sync with the hero theme
cat(sprintf("title width %.2f in of %.2f in available\n", title_w, available))
cat(sprintf("subtitle line widths %s in\n", paste(round(sub_w, 2), collapse = " / ")))
stopifnot(title_w <= available, all(sub_w <= available))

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
# coord_equal(): no horizontal letterbox. The left edge of the drawing should sit at
# the plot margin (20 pt = ~89 px at 320 dpi); a letterboxed layout starts far right of it.
bmp <- as.integer(magick::image_data(png_img, channels = "rgb"))
ink <- apply(abs(sweep(bmp, 3, c(245, 243, 238))), c(1, 2), sum) > 30
left_px <- min(which(colSums(ink) > 0))
cat("left edge", left_px, "px (margin ~89)\n")
stopifnot(left_px <= 89 + 25)

cat("hero guards: all passed\n")
