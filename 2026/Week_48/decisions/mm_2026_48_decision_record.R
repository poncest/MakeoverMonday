## Challenge: #MakeoverMonday 2026 week 48 -- DECISION RECORD (build-only)
## Data:      Himalayan Mountaineering (1905-2019), TT 2020 W39 extract
## Author:    Steven Ponce
## Date:      2026-11-29
##
## Purpose: the Phase 0 findings and Evidence Scorecard falsification checks
## that govern the copy. Every number cited in the post must come from this
## script (or the hero script) run on Steven's machine. Build-only: not part
## of the published clean copy.
##
## Sections
##   0. Setup and guarded read
##   1. Phase 0 -- field arithmetic, keys, reconciliation (check 1, 6)
##   2. Phase 0 -- NA meaning and coverage (check 2, 3)
##   3. Candidate A -- Everest crude fatality ratio by decade (two denominators)
##   4. Candidate B -- objective-hazard share of Everest deaths by role
##   5. Candidate D -- hired:member ratio under two denominators + identity
##   6. Candidate D -- falsification (leave-Everest-out, disasters, top exped)
##   7. Denominator diagnostics (records vs expedition totals)
##   8. Hero guards, moved from the build copy of 2026_48.R: printed numbers,
##      copy wording, measured text widths, saved PNG (run AFTER the hero)

## 0. SETUP AND GUARDED READ ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, here)

Sys.setlocale("LC_ALL", "C.UTF-8")

read_raw <- function(file) {
  read_csv(
    here::here("data/2026", file),
    col_types = cols(.default = col_character()),
    na = character()
  )
}

peaks_raw       <- read_raw("himalayan_peaks.csv")
expeditions_raw <- read_raw("himalayan_expeditions.csv")
members_raw     <- read_raw("himalayan_members.csv")

# read guard: shapes and literal-"NA" counts as printed at Phase 0
stopifnot(
  nrow(peaks_raw) == 468, nrow(expeditions_raw) == 10364, nrow(members_raw) == 76519,
  sum(members_raw$death_cause == "NA") == 75413,
  sum(expeditions_raw$highpoint_metres == "NA") == 414
)

na_num <- function(x) suppressWarnings(as.numeric(na_if(x, "NA")))
na_lgl <- function(x) case_when(x == "TRUE" ~ TRUE, x == "FALSE" ~ FALSE, .default = NA)

expeditions <- expeditions_raw |>
  mutate(
    across(c(year, members, member_deaths, hired_staff, hired_staff_deaths,
             highpoint_metres), na_num),
    exp_key = str_c(expedition_id, "_", year),
    decade  = year %/% 10 * 10
  )

members <- members_raw |>
  mutate(
    across(c(year, age, highpoint_metres, death_height_metres), na_num),
    across(c(hired, success, solo, oxygen_used, died, injured), na_lgl),
    exp_key = str_c(expedition_id, "_", year),
    decade  = year %/% 10 * 10
  )

## 1. PHASE 0 -- FIELD ARITHMETIC, KEYS, RECONCILIATION ----
# expedition_id is NOT unique: KANG10101 = 1910 and 2010 -> key = id + year
stopifnot(
  sum(duplicated(expeditions$expedition_id)) == 1,
  !anyDuplicated(expeditions$exp_key),
  !anyDuplicated(str_c(members$member_id, "_", members$year))
)
# unmatched peak code (do not drop silently in joins)
print(setdiff(expeditions$peak_id, peaks_raw$peak_id))   # "SPHU"
# typo: SPH2 first ascent year 201 (expedition id SPH218301)
print(filter(peaks_raw, peak_id == "SPH2") |> select(peak_id, first_ascent_year))

# deaths reconcile between tables; participation does not (hired)
recon <- tibble(
  member_deaths_exp  = sum(expeditions$member_deaths),
  member_deaths_rows = sum(members$died & !members$hired),
  hired_deaths_exp   = sum(expeditions$hired_staff_deaths),
  hired_deaths_rows  = sum(members$died & members$hired),
  members_exp        = sum(expeditions$members),
  member_rows        = sum(!members$hired),
  hired_exp          = sum(expeditions$hired_staff),
  hired_rows         = sum(members$hired)
)
print(recon)
stopifnot(
  recon$member_deaths_exp == 788, recon$member_deaths_rows == 788,
  recon$hired_deaths_exp == 318,  recon$hired_deaths_rows == 318,
  recon$hired_rows == 15731, recon$hired_exp == 28780,
  recon$member_rows == 60788, recon$members_exp == 61700
)

# check 6: the original's labelled Everest totals reproduce
ever_deaths <- members |>
  filter(peak_id == "EVER") |>
  summarise(deaths = sum(died), .by = year)
orig <- c(`1922` = 7, `1996` = 15, `2014` = 17, `2019` = 11)
stopifnot(all(ever_deaths$deaths[match(as.numeric(names(orig)), ever_deaths$year)] == orig))

# who died in the labelled years
members |>
  filter(peak_id == "EVER", died, year %in% c(1922, 1996, 2014)) |>
  count(year, hired, death_cause) |>
  print()

# years with no activity, three definitions (1921-2019): 25 / 26 / 27
ev_exp <- filter(expeditions, peak_id == "EVER")
yrs <- 1921:2019
gap_years <- c(
  no_expedition_rows    = sum(!yrs %in% ev_exp$year),
  no_member_rows        = sum(!yrs %in% members$year[members$peak_id == "EVER"]),
  no_positive_particip. = sum(!yrs %in% ev_exp$year[ev_exp$members + ev_exp$hired_staff > 0])
)
print(gap_years)
stopifnot(identical(unname(gap_years), c(25L, 26L, 27L)))

## 2. PHASE 0 -- NA MEANING AND COVERAGE ----
# missing member highpoint: never marked successful, but the TT cleaning
# script recodes 0 -> NA, so the copy says "no recorded summit", not "no attempt"
stopifnot(
  sum(is.na(members$highpoint_metres)) == 21833,
  !any(members$success[is.na(members$highpoint_metres)]),
  sum(members$died & is.na(members$highpoint_metres)) == 273
)
# 2019 = spring only (partial final year)
stopifnot(all(expeditions$season[expeditions$year == 2019] == "Spring"))

## 3. CANDIDATE A -- EVEREST CRUDE FATALITY RATIO BY DECADE ----
# denominator 1: individual records (hired selectively recorded -> biased)
# denominator 2: expedition totals (members + hired staff above base camp)
cand_a <- ev_exp |>
  filter(decade >= 1980) |>
  summarise(
    deaths = sum(member_deaths + hired_staff_deaths),
    participants_exp = sum(members + hired_staff),
    .by = decade
  ) |>
  left_join(
    members |> filter(peak_id == "EVER") |> count(decade, name = "rows"),
    by = "decade"
  ) |>
  mutate(
    pct_exp  = round(deaths / participants_exp * 100, 2),
    pct_rows = round(deaths / rows * 100, 2)
  ) |>
  arrange(decade)
print(cand_a)
stopifnot(all.equal(cand_a$pct_exp, c(2.01, 1.30, 0.67, 0.82)))

## 4. CANDIDATE B -- OBJECTIVE-HAZARD SHARE OF EVEREST DEATHS ----
objective <- c("Avalanche", "Icefall collapse", "Falling rock / ice", "Crevasse")
cand_b <- members |>
  filter(peak_id == "EVER", died) |>
  summarise(deaths = n(), objective = sum(death_cause %in% objective), .by = hired) |>
  mutate(share = round(objective / deaths * 100, 1))
print(cand_b)
stopifnot(
  cand_b$objective[cand_b$hired] == 79,  cand_b$deaths[cand_b$hired] == 120,
  cand_b$objective[!cand_b$hired] == 27, cand_b$deaths[!cand_b$hired] == 186
)
# precedent: Largent, BMJ 2014;349:g5113, Table 1 (1922-2013): 52/77 vs 23/157

## 5. CANDIDATE D -- HIRED:MEMBER RATIO UNDER TWO DENOMINATORS ----
d_ratios <- function(m, e, from = 1970) {
  rows <- m |>
    summarise(
      hired_rows = sum(hired), member_rows = sum(!hired),
      hired_d = sum(died & hired), member_d = sum(died & !hired),
      .by = decade
    )
  tots <- e |>
    summarise(
      hired_exp = sum(hired_staff), members_exp = sum(members),
      hired_d_exp = sum(hired_staff_deaths), member_d_exp = sum(member_deaths),
      .by = decade
    )
  full_join(rows, tots, by = "decade") |>
    filter(decade >= from) |>
    arrange(decade) |>
    mutate(
      R_records = (hired_d / hired_rows) / (member_d / member_rows),
      R_totals  = (hired_d_exp / hired_exp) / (member_d_exp / members_exp),
      C_hired   = hired_rows / hired_exp,      # record-to-total ratio, hired
      C_member  = member_rows / members_exp,   # record-to-total ratio, members
      multiplier = C_member / C_hired,
      deaths_reconcile = hired_d == hired_d_exp & member_d == member_d_exp,
      identity_ok = deaths_reconcile &
        abs(R_records - R_totals * multiplier) < 1e-9,
      reversal  = R_records > 1 & R_totals < 1
    )
}

# every ratio table must keep its decades, reconcile, satisfy the identity,
# have positive denominators and finite ratios
guard_ratios <- function(d, decades = seq(1970, 2010, 10)) {
  stopifnot(
    identical(d$decade, as.numeric(decades)),
    all(d$deaths_reconcile), all(d$identity_ok),
    all(d$hired_rows > 0), all(d$member_rows > 0),
    all(d$hired_exp > 0), all(d$members_exp > 0),
    all(is.finite(c(d$R_records, d$R_totals, d$multiplier))),
    all(d$multiplier > 1)
  )
  invisible(d)
}

cand_d <- d_ratios(members, expeditions) |> guard_ratios()
print(cand_d |> select(decade, C_member, C_hired, R_records, R_totals, multiplier, reversal), width = Inf)
stopifnot(
  all(cand_d$reversal),                                   # all peaks: 5 of 5
  # member record-to-total ratio is high but not 1: the effect is
  # PREDOMINANTLY (not entirely) in the hired denominator
  all.equal(round(cand_d$C_member, 3), c(0.960, 0.957, 0.993, 0.997, 0.998)),
  all.equal(round(cand_d$R_records, 3), c(5.868, 2.886, 2.712, 1.483, 1.037)),
  all.equal(round(cand_d$R_totals, 3),  c(0.960, 0.771, 0.905, 0.936, 0.832)),
  all.equal(round(cand_d$C_hired, 3),   c(0.157, 0.256, 0.331, 0.629, 0.800))
)

# MECHANISM: every hired death is in the individual records (deaths reconcile),
# but only a share of hired SURVIVORS are. Aggregate record-to-total ratios,
# not person-level coverage (76 expeditions have more hired rows than total).
mechanism <- cand_d |>
  transmute(
    decade,
    hired_deaths_recorded = hired_d / hired_d_exp,
    hired_survivors_ratio = (hired_rows - hired_d) / (hired_exp - hired_d_exp),
    member_survivors_ratio = (member_rows - member_d) / (members_exp - member_d_exp)
  )
print(mechanism)
stopifnot(
  all(mechanism$hired_deaths_recorded == 1),
  all.equal(round(mechanism$hired_survivors_ratio, 3), c(0.134, 0.244, 0.324, 0.626, 0.798)),
  all(mechanism$member_survivors_ratio > 0.95)
)

# mutation test: the guard must FAIL when deaths stop reconciling
broken <- members
broken$died[which(broken$hired & !broken$died & broken$decade == 1980)[1]] <- TRUE
guard_fails <- tryCatch({guard_ratios(d_ratios(broken, expeditions)); FALSE},
                        error = function(e) TRUE)
stopifnot(guard_fails)

# PERIOD RATIONALE: the series starts in the 1970s because the 1950s and 1960s
# hold only 9 and 10 hired deaths, too few for a stable ratio -- NOT because
# the 1970s have the largest multiplier. Disclosed: the effect and the
# reversal both hold there too (records 2.12x / 2.00x, totals 0.64x / 0.47x).
early <- d_ratios(members, expeditions, from = 1950) |> filter(decade < 1970)
print(early |> select(decade, hired_d, member_d, R_records, R_totals, multiplier))
stopifnot(
  identical(early$hired_d, c(9L, 10L)),
  all(early$identity_ok), all(early$multiplier > 1), all(early$reversal)
)

## 6. CANDIDATE D -- FALSIFICATION ----
# The DENOMINATOR EFFECT (multiplier > 1) is what must survive; the ranking
# REVERSAL is a demonstration and is NOT claimed universally.
disasters <- c(1996, 2014, 2015)
top_exp <- expeditions |>
  filter(decade >= 1970) |>
  slice_max(hired_staff_deaths, n = 1, by = decade, with_ties = FALSE) |>
  pull(exp_key)
# the top hired-death expedition is unique in each decade (no tie arbitrariness)
expeditions |>
  filter(decade >= 1970) |>
  filter(hired_staff_deaths == max(hired_staff_deaths), .by = decade) |>
  count(decade) |>
  pull(n) |>
  (\(n) stopifnot(all(n == 1)))()

falsification <- list(
  full          = d_ratios(members, expeditions),
  excl_everest  = d_ratios(filter(members, peak_id != "EVER"), filter(expeditions, peak_id != "EVER")),
  excl_disaster = d_ratios(filter(members, !year %in% disasters), filter(expeditions, !year %in% disasters)),
  excl_top_exp  = d_ratios(filter(members, !exp_key %in% top_exp), filter(expeditions, !exp_key %in% top_exp))
) |>
  map(guard_ratios) |>                                   # decades, identity, finiteness
  imap(\(d, nm) tibble(
    test = nm,
    min_multiplier = min(d$multiplier),
    decades_reversed = sum(d$reversal)
  )) |>
  list_rbind()
print(falsification)
stopifnot(
  all(falsification$min_multiplier > 1),                 # effect survives every test
  identical(falsification$decades_reversed, c(5L, 2L, 4L, 4L))
)

# F10 COUNT-INTEGRITY EXCLUSION: drop expeditions where individual rows exceed
# the expedition total, or deaths exceed participants, for either group
member_by_exp <- members |>
  summarise(h_rows = sum(hired), m_rows = sum(!hired), .by = exp_key)
bad_keys <- expeditions |>
  left_join(member_by_exp, by = "exp_key") |>
  mutate(across(c(h_rows, m_rows), \(x) replace_na(x, 0L))) |>
  filter(h_rows > hired_staff | m_rows > members |
           hired_staff_deaths > hired_staff | member_deaths > members) |>
  pull(exp_key)
f10 <- d_ratios(filter(members, !exp_key %in% bad_keys),
                filter(expeditions, !exp_key %in% bad_keys)) |>
  guard_ratios()
print(length(bad_keys))
print(f10 |> select(decade, R_records, R_totals, multiplier, reversal))
stopifnot(
  length(bad_keys) == 104,
  all(f10$reversal),
  all.equal(round(f10$multiplier, 2), c(6.47, 3.90, 3.01, 1.59, 1.25))
)

## 7. DENOMINATOR DIAGNOSTICS ----
# expedition totals are an alternative denominator, NOT a corrected one
hired_by_exp <- members |>
  filter(hired) |>
  summarise(rows = n(), .by = exp_key)
diag <- expeditions |>
  left_join(hired_by_exp, by = "exp_key") |>
  mutate(rows = replace_na(rows, 0L)) |>
  summarise(
    rows_exceed_total      = sum(rows > hired_staff),
    rows_with_zero_total   = sum(rows > 0 & hired_staff == 0),
    deaths_with_zero_total = sum(hired_staff_deaths > 0 & hired_staff == 0),
    member_deaths_gt_members = sum(member_deaths > members),
    hired_deaths_gt_hired    = sum(hired_staff_deaths > hired_staff)
  )
print(diag)
stopifnot(identical(unlist(diag, use.names = FALSE), c(76L, 50L, 12L, 2L, 14L)))

# hired deaths below base camp elevation on Everest (numerator wider than the
# "above base camp" denominator -> inflates the totals-based hired ratio only)
members |>
  filter(peak_id == "EVER", died, hired) |>
  summarise(n = n(), below_5300 = sum(death_height_metres < 5300, na.rm = TRUE),
            height_na = sum(is.na(death_height_metres))) |>
  print()

## 8. HERO GUARDS (moved from the build copy of 2026/Week_48/2026_48.R) ----
# Run 2026_48.R first: this section checks its copy and its saved PNG.

### |- 8a. the numbers the image prints ----
ledger <- cand_d |>
  mutate(
    hired_pct_rec  = hired_d / hired_rows * 100,
    hired_pct_tot  = hired_d_exp / hired_exp * 100,
    member_pct_rec = member_d / member_rows * 100,
    member_pct_tot = member_d_exp / members_exp * 100,
    gap_x          = hired_pct_rec / hired_pct_tot
  )
print(ledger |> select(decade, hired_d, hired_rows, hired_exp, hired_pct_rec,
                       hired_pct_tot, member_pct_rec, member_pct_tot, gap_x))
stopifnot(
  identical(as.integer(ledger$hired_d), c(58L, 47L, 47L, 55L, 74L)),
  identical(as.integer(ledger$hired_rows), c(343L, 781L, 1321L, 4518L, 8188L)),
  identical(as.integer(ledger$hired_exp), c(2184L, 3056L, 3985L, 7180L, 10236L)),
  all.equal(round(ledger$hired_pct_rec, 1), c(16.9, 6.0, 3.6, 1.2, 0.9)),
  all.equal(round(ledger$hired_pct_tot, 1), c(2.7, 1.5, 1.2, 0.8, 0.7)),
  all.equal(round(ledger$member_pct_rec, 1), c(2.9, 2.1, 1.3, 0.8, 0.9)),
  all.equal(round(ledger$member_pct_tot, 1), c(2.8, 2.0, 1.3, 0.8, 0.9)),
  # subtitle: "about six times as high in the 1970s, about 25% higher by the 2010s"
  round(ledger$gap_x[1]) == 6, round((ledger$gap_x[5] - 1) * 100) == 25
)

### |- 8b. copy wording: read the strings from the hero script itself ----
hero_file <- here::here("2026/Week_48/2026_48.R")
hero_exprs <- parse(hero_file)
copy_env <- new.env()
for (e in hero_exprs) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("title_text", "subtitle_text", "limit_text", "note_text")) {
    eval(e, envir = copy_env)
  }
}
stopifnot(all(c("title_text", "subtitle_text", "limit_text", "note_text") %in% ls(copy_env)))
copy_all <- with(copy_env, str_remove_all(paste(title_text, subtitle_text, limit_text, note_text), "<[^>]+>"))
banned <- c("missing", "omitted", "hidden", "safer", "riskier", "true rate",
            "corrected", "unrecorded", "first ", "everyone who went above",
            "mostly high-altitude", "times higher")
stopifnot(
  !any(str_detect(str_to_lower(copy_all), fixed(banned))),
  str_detect(copy_all, fixed("same hired-staff deaths")),
  str_detect(copy_all, fixed("a summit, death, accident or rescue")),
  str_detect(copy_all, fixed("Neither calculation establishes")),
  str_detect(copy_all, fixed("hired staff who went above base camp")),
  str_detect(copy_all, fixed("through spring 2019"))
)

### |- 8c. measured text widths on the save device (needs the house fonts) ----
pacman::p_load(showtext, ragg, magick)
source(here::here("R/utils/fonts.R"))
setup_fonts()
fonts <- get_font_families()
stopifnot(
  !is.null(fonts$title_1), !is.null(fonts$text),
  all(c(fonts$title_1, fonts$text, fonts$caption) %in% sysfonts::font_families())
)
fig_w <- 10; fig_h <- 7; fig_dpi <- 320
measure_in <- function(label, family, size_pt) {
  dev <- ragg::agg_png(tempfile(fileext = ".png"), width = fig_w, height = fig_h,
                       units = "in", res = fig_dpi)
  dev_id <- dev.cur()
  stopifnot(dev_id > 1)
  grid::grid.newpage()
  showtext::showtext_begin()
  w <- grid::convertWidth(
    grid::grobWidth(grid::textGrob(label, gp = grid::gpar(fontfamily = family, fontsize = size_pt))),
    "in", valueOnly = TRUE
  )
  showtext::showtext_end()
  dev.off(dev_id)
  w
}
avail_in <- fig_w - (20 + 24) / 72            # plot.margin left + right
title_w <- map_dbl(str_split_1(copy_env$title_text, "\n"), \(l) measure_in(l, fonts$title_1, 14 * 1.72))
sub_w   <- map_dbl(str_split_1(copy_env$subtitle_text, "\n"), \(l) measure_in(l, fonts$text, 14 * 0.78))
lim_w   <- map_dbl(str_split_1(copy_env$limit_text, "\n"), \(l) measure_in(l, fonts$text, 3.5 * ggplot2::.pt))
print(round(c(title = title_w, subtitle = sub_w, limitation = lim_w, available = avail_in), 2))
stopifnot(all(c(title_w, sub_w, lim_w) <= avail_in))

### |- 8d. the saved PNG ----
png_info <- magick::image_info(magick::image_read(here::here("2026/Week_48/2026_48.png")))
print(png_info[, c("width", "height", "density")])
stopifnot(
  png_info$width == fig_w * fig_dpi,
  abs(png_info$height - fig_h * fig_dpi) <= 1,
  round(png_info$width / fig_w) == showtext::showtext_opts()$dpi
)

cat("\nDecision record complete: all guards passed.\n")
