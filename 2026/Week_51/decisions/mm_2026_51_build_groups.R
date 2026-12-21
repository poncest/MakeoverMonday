## Challenge: #MakeoverMonday 2026 week 51
## File:      2026/Week_51/decisions/mm_2026_51_build_groups.R
## Purpose:   generator for the hand-coded gift grouping -> mm_2026_51_gift_groups.csv
##            (the hero reads the generated file, never a typed table)
## Author:    Steven Ponce
## Date:      2026-12-21
##
## RULE (from meaning, not from the day number or the outcome):
##   "Services"   = the gift is a priced group of people (a role noun)
##   "Bird gifts" = the gift is a bird (the partridge's PNC price includes the pear tree)
##   "Gold rings" = the one object
## The day number is never used: grouping by day would be circular with the
## repetition mechanism the chart shows.
## TIMING (logged, not backdated): shares for this grouping were printed in the
## session on 2026-12-21 BEFORE this rule was written down. The rule was not
## changed after seeing them. Label "Human services" -> "Services" (copy, same rule).

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, readxl, here)

data_file <- here::here("data/2026/twelve_days_of_christmas.xlsx")
raw <- read_excel(data_file, col_types = "text", na = character())
names(raw) <- c("day", "gift", "set_price")
raw <- raw |> mutate(day = as.integer(day), set_price = as.numeric(set_price))
stopifnot(nrow(raw) == 12, setequal(raw$day, 1:12), !anyNA(raw$set_price))

overrides <- tribble(
  ~key,        ~group,       ~reason,
  "partridge", "Bird gifts", "bird; PNC price includes the pear tree",
  "doves",     "Bird gifts", "bird",
  "hens",      "Bird gifts", "bird",
  "calling",   "Bird gifts", "bird",
  "rings",     "Gold rings", "object",
  "geese",     "Bird gifts", "bird",
  "swans",     "Bird gifts", "bird",
  "maids",     "Services",   "people (milking)",
  "ladies",    "Services",   "people (dancers)",
  "lords",     "Services",   "people (leapers)",
  "pipers",    "Services",   "people (musicians)",
  "drummers",  "Services",   "people (musicians)"
)

## each key matches exactly one gift string, and each gift exactly one key
hits <- sapply(overrides$key, \(k) str_detect(str_to_lower(raw$gift), fixed(k)))
stopifnot(all(colSums(hits) == 1), all(rowSums(hits) == 1))

groups <- raw |>
  mutate(key = overrides$key[apply(hits, 1, which)]) |>
  left_join(overrides, by = "key") |>
  select(day, gift, key, group, reason)

write_csv(groups, here::here("2026/Week_51/decisions/mm_2026_51_gift_groups.csv"))
print(groups, n = Inf)
