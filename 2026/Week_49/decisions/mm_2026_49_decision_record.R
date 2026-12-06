# MM-2026-W49 | Phase 0 continuation and Step 2 evidence
# Run from the MakeoverMonday repo root. Optional first argument: workbook path.
# Draft: independent Python checks reproduced; this R translation needs a Mac run.
# No hero has been selected/built; HERO GUARDS will be added at Step 6/7.
# 2026-12-06: every figure re-run independently by Claude (Python) before filing; Mac run still pending.
args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[[1L]] else here::here("data", "2026", "Airline Delays FlightAware.xlsx")
stopifnot(file.exists(path), basename(path) == "Airline Delays FlightAware.xlsx")
# Typed Excel fields (native dates, numeric Excel percentages); no CSV NA-token parsing.
read_sheet <- function(s) readxl::read_excel(path, sheet = s)
a <- read_sheet("Aggregates")
stopifnot(nrow(a) == 4L, ncol(a) == 5L)
names(a) <- c("day", "delay", "us_delay", "cancel", "us_cancel")
a$day <- as.Date(a$day, tz = "UTC")
stopifnot(identical(a$day, as.Date("2026-11-11") + 0:3), !anyNA(a),
          all(a$delay >= a$us_delay), all(a$cancel >= a$us_cancel))
a$other_delay <- a$delay - a$us_delay
a$other_cancel <- a$cancel - a$us_cancel
a$us_delay_share <- a$us_delay / a$delay
a$us_cancel_share <- a$us_cancel / a$cancel
a$gap_pp <- 100 * (a$us_cancel_share - a$us_delay_share)
cat("\n1. Aggregate arithmetic; Nov 14 printed, not eligible for recovery claims\n")
print(a, width = Inf)
i <- match(as.Date(c("2026-11-12", "2026-11-13")), a$day)
print(diff(a$cancel[i])); print(diff(a$us_cancel[i])); print(diff(a$other_cancel[i]))
print(diff(a$delay[i])); print(diff(a$us_delay[i])); print(diff(a$other_delay[i]))
stopifnot(diff(a$cancel[i]) == 8214, diff(a$us_cancel[i]) == 8175,
          diff(a$other_cancel[i]) == 39, round(a$gap_pp[i[2]], 1) == 62.8)
cat("Fraction of increase in cancellations that is US-related:", diff(a$us_cancel[i])/diff(a$cancel[i]), "\n")
ny <- c("JFK", "LGA", "EWR")
for (s in c("By Airline", "By Origin Airport", "By Destination Airport")) {
  cat("\n2. Coverage and list admission diagnostics:", s, "\n")
  d <- read_sheet(s); stopifnot(ncol(d) == 7L)
  names(d) <- c("row_id", "day", "cancel", "cancel_rate", "delay", "delay_rate", "entity")
  d$day <- as.Date(d$day, tz = "UTC")
  stopifnot(!anyNA(d), !anyDuplicated(d[c("day", "entity")]), all(d$cancel_rate >= 0 & d$cancel_rate <= 1), all(d$delay_rate >= 0 & d$delay_rate <= 1))
  for (j in seq_len(nrow(a))) {
    g <- d[d$day == a$day[j], ]
    print(data.frame(day = a$day[j], n = nrow(g), cutoff = min(g$cancel),
      cutoff_ties = sum(g$cancel == min(g$cancel)), cancel_coverage = sum(g$cancel)/a$cancel[j],
      delay_coverage = sum(g$delay)/a$delay[j], median_rate = median(g$cancel_rate),
      high_rate_listed = sum(g$cancel_rate >= .20),
      missing_cancel_count = a$cancel[j] - sum(g$cancel)))
    stopifnot(all(diff(g$cancel) <= 0), sum(g$cancel) <= a$cancel[j], sum(g$delay) <= a$delay[j])
  }
  if (s == "By Airline") next
  stopifnot(all(grepl("\\([^()]+\\)$", d$entity)))
  d$code <- sub("^.*\\(([^()]*)\\)$", "\\1", d$entity)
  stopifnot(!anyDuplicated(d[c("day", "code")]))
  x <- d[d$day == a$day[i[1]], ]; y <- d[d$day == a$day[i[2]], ]
  shared <- intersect(x$code, y$code)
  cat("\n3. Fixed cohort; same airport codes on Nov 12 and Nov 13\n")
  print(shared)
  for (exclude in list(character(), ny, c(ny, "ORD"))) {
    ids <- setdiff(shared, exclude)
    r1 <- x$cancel_rate[match(ids, x$code)]; r2 <- y$cancel_rate[match(ids, y$code)]
    print(data.frame(exclude = paste(exclude, collapse = ","), n = length(ids),
      median_12 = median(r1), median_13 = median(r2), increase = sum(r2 > r1),
      unchanged = sum(r2 == r1), decrease = sum(r2 < r1)))
    print(data.frame(threshold = seq(.10, .30, .05),
      n_12 = sapply(seq(.10, .30, .05), function(t) sum(r1 >= t - 1e-10)),
      n_13 = sapply(seq(.10, .30, .05), function(t) sum(r2 >= t - 1e-10))))
  }
  cat("\n4. NYC share and top-three shares; direction kept separate\n")
  for (j in i) {
    g <- d[d$day == a$day[j], ]; stopifnot(all(ny %in% g$code))
    z <- g[order(-g$cancel), ]; print(z[1:5, c("code", "cancel", "cancel_rate")])
    stopifnot(z$cancel[3] > z$cancel[4], all(z$code[1:3] %in% c(ny, "ORD", "ATL", "DFW")))
    ny_count <- sum(g$cancel[g$code %in% ny]); residual <- a$cancel[j] - sum(g$cancel)
    high <- sum(g$cancel_rate >= .20)
    print(data.frame(day = a$day[j], ny_cancel = ny_count, ny_share_of_us_related = ny_count/a$us_cancel[j],
      top3_share_of_us_related = sum(z$cancel[1:3])/a$us_cancel[j],
      listed_high_rate = high, omitted_cancel_count = residual,
      loose_high_rate_upper_bound = high + residual))
    # Each omitted airport with a true positive cancellation rate needs >=1 cancellation.
    # Bound is loose; cannot order the full airport populations by high-rate counts.
  }
}
cat("\n5. External reconciliation (not asserted by workbook)\n")
cat("Nov 14 workbook vs approximately 6700 reported U.S.-related cancellations; hold recovery claims.\n")
cat("https://time.com/article/2026/11/17/thanksgiving-travel-nationwide-ground-stop-flight-delays-cancellations/\n")
cat("Original screenshot: Dec 4, 5–9 pm ET; not the workbook's period or grain.\n")
cat("\n6. Cancellations per 100 recorded delays (count ratio, not a cancellation rate); Nov 11-13 eligible\n")
a$us_per100 <- 100 * a$us_cancel / a$us_delay
a$other_per100 <- 100 * a$other_cancel / a$other_delay
print(a[c("day", "us_cancel", "us_delay", "us_per100", "other_cancel", "other_delay", "other_per100")], width = Inf)
k <- a$day <= as.Date("2026-11-13")
stopifnot(round(a$us_per100[k], 1) == c(2.9, 14.9, 123.2),
          round(a$other_per100[k], 1) == c(6.1, 4.5, 4.2),
          which(a$us_cancel > a$us_delay) == 3L, !any(a$other_cancel > a$other_delay))
cat("Nov 13 ratio of ratios:", round(a$us_per100[3] / a$other_per100[3], 2), "\n")
cat("U.S. delays Nov 12 -> 13:", round(100 * (a$us_delay[3] / a$us_delay[2] - 1), 1), "% | U.S. cancellations x", round(a$us_cancel[3] / a$us_cancel[2], 1), "\n")

## 7. HERO GUARDS (run AFTER the hero has saved the PNG) ----
suppressPackageStartupMessages({
  library(tidyverse); library(glue); library(scales); library(readxl); library(magick)
})
hero_file <- here::here("2026/Week_49/2026_49.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "agg_raw", "agg", "disrupt",
          "ratios", "us13", "us12", "delay_rise", "title_text", "subtitle_text", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)   # first assignment of each

### |- read ----
stopifnot(nrow(h$agg_raw) == 4L, ncol(h$agg_raw) == 5L, !anyNA(h$agg_raw),
          identical(names(h$agg_raw)[c(1, 4, 5)],
                    c("Day", "Total Cancellations", "Total cancellations within, into, or out of the United States")))

### |- counts behind every reader-facing number ----
d <- h$disrupt
stopifnot(nrow(d) == 6L, max(h$agg$day) == as.Date("2026-11-13"),
          sum(d$cancel > d$delay) == 1L,
          d$pop[d$cancel > d$delay] == "us", d$day[d$cancel > d$delay] == as.Date("2026-11-13"))
us <- arrange(filter(d, pop == "us"), day); ot <- arrange(filter(d, pop == "other"), day)
stopifnot(us$cancel == c(99, 1026, 9201), us$delay == c(3424, 6886, 7470),
          ot$cancel == c(796, 698, 737), ot$delay == c(13027, 15657, 17573))
stopifnot(identical(arrange(filter(h$ratios, pop == "us"), day)$lab, c("2.9", "14.9", "123.2")),
          identical(arrange(filter(h$ratios, pop == "other"), day)$lab, c("6.1", "4.5", "4.2")),
          sum(h$ratios$focal) == 1L)

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_squish(str_remove_all(
  paste(c(h$title_text, h$subtitle_text, h$caption_note), collapse = " "), "<[^>]+>")))
stopifnot(length(copy_all) == 1)
banned   <- c("percent", "probab", "likely", "caused", "because of", "due to", "domestic", "normal day", "baseline")
required <- c("within, into or out of", "recorded", "nearly ninefold", "not scheduled flights",
              "november 14", "no scheduled-flight totals", "time zone used to define each day")
print(banned[str_detect(copy_all, fixed(banned))]); print(required[!str_detect(copy_all, fixed(required))])
stopifnot(!any(str_detect(copy_all, fixed(banned))), all(str_detect(copy_all, fixed(required))))
# the one "%" is the delay change, never the ratio; "nearly ninefold" must match the data
fold <- h$us13$cancel / h$us12$cancel
stopifnot(str_count(copy_all, fixed("%")) == 1L,
          str_detect(copy_all, fixed(paste0("delays rose ", h$delay_rise, "%"))),
          h$delay_rise == "8.5", fold >= 8.5, fold < 9)
stopifnot(identical(sort(unique(h$disrupt$event[h$disrupt$pop == "us"])),
                    c("", "Nationwide ground stop", "New York weather disruptions")),
          all(h$disrupt$event[h$disrupt$pop == "other"] == ""))

### |- title fits on the save device (measured, real font) ----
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
title_w <- measure_in(h$title_text, family = title_family, size = h$title_size)
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72   # plot.margin l + r in pt (hero theme: margin(16, 20, 10, 20))
cat(sprintf("title line width %.2f in of %.2f in available\n", title_w, available))
stopifnot(all(title_w <= available))

### |- saved PNG (judge the written file, not the preview) ----
png_info <- magick::image_info(magick::image_read(here::here(h$out_file)))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(png_info$width == round(h$fig_w * h$fig_dpi),
          abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
          round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi)

cat("hero guards: all passed\n")
