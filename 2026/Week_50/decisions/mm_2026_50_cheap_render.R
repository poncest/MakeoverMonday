## MM 2026 W50 -- Step 5 cheap renders (disposable). Rule frozen in
## decisions/mm_2026_50_evaluation.md before this script ran.
## Four finalists on identical scaffolding: R1 paired dots, W4 equal-share
## scatter, T2 per-100 unit grids, B0 Humor-only paired bars.
## Sandbox: DM Sans stand-in for every font role; no showtext.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr)
  library(purrr); library(ggplot2); library(patchwork); library(glue)
})
args <- commandArgs(trailingOnly = TRUE)
data_file <- if (length(args) >= 1) args[1] else "data/2026/New_Year_Resolutions.csv"
out_dir   <- if (length(args) >= 2) args[2] else "."

## ---- data ----
raw <- read_csv(data_file, col_types = cols(.default = col_character()),
                na = character(), show_col_types = FALSE)
stopifnot(nrow(raw) == 5002)

short <- c(
  "Personal Growth" = "Personal growth", "Health & Fitness" = "Health & fitness",
  "Humor" = "Humor", "Recreation & Leisure" = "Recreation & leisure",
  "Family/Friends/Relationships" = "Family & relationships", "Finance" = "Finance",
  "Career" = "Career", "Time Management/Organization" = "Time management",
  "Education/Training" = "Education", "Philanthropic" = "Philanthropic"
)

shares <- raw |>
  count(gender, resolution_category) |>
  mutate(share = n / sum(n) * 100, .by = gender) |>
  mutate(cat = unname(short[resolution_category]))
wide <- shares |>
  select(cat, gender, share) |>
  pivot_wider(names_from = gender, values_from = share) |>
  mutate(gap = male - female)

hum <- filter(wide, cat == "Humor")
stopifnot(round(hum$male, 1) == 25.5, round(hum$female, 1) == 14.8, round(hum$gap, 1) == 10.7)
others <- filter(wide, !cat %in% c("Humor", "Personal growth", "Health & fitness"))
stopifnot(nrow(others) == 7, max(abs(others$gap)) < 1.5)
cat("max gap of the other seven:", round(max(abs(others$gap)), 2), "\n")

## ---- scaffolding (identical for all four) ----
bg <- "#F5F3EE"; ink <- "#2C2825"; accent <- "#722F37"
stone <- "#7A7068"; stone_txt <- "#655C55"; ctx <- "#C9C4BA"
fam <- "DM Sans"
fig_w <- 10; fig_h <- 7; fig_dpi <- 320

title_txt <- "Humor was the biggest divide in New Year's resolution tweets"
subtitle_txt <- paste0(
  "Among 5,002 tweets posted Dec 21, 2014 - Jan 2, 2015, ",
  sprintf("%.1f%%", hum$male), " of those classified as male were categorized as Humor,\n",
  "compared with ", sprintf("%.1f%%", hum$female), " of those classified as female."
)
caption_txt <- "Source: CrowdFlower 'Data for Everyone' via Kaggle | Gender and category as classified in the dataset | CHEAP RENDER"

base_theme <- theme_minimal(base_family = fam, base_size = 12) +
  theme(
    plot.background = element_rect(fill = bg, color = NA),
    panel.background = element_rect(fill = bg, color = NA),
    panel.grid = element_blank(),
    plot.title = element_text(size = 19, face = "bold", color = ink, margin = margin(b = 6)),
    plot.subtitle = element_text(size = 11.5, color = stone_txt, lineheight = 1.15, margin = margin(b = 16)),
    plot.caption = element_text(size = 8, color = stone_txt, hjust = 0, margin = margin(t = 14)),
    plot.title.position = "plot", plot.caption.position = "plot",
    plot.margin = margin(24, 30, 18, 30),
    axis.text = element_text(color = stone_txt), axis.title = element_text(color = stone_txt, size = 10)
  )
lab <- function(p, extra = theme()) {
  wrap_elements(full = p + base_theme + extra) +
    plot_annotation(title = title_txt, subtitle = subtitle_txt, caption = caption_txt, theme = base_theme) &
    theme(plot.background = element_rect(fill = bg, color = NA))
}
gap_lbl <- sprintf("+%.1f points", hum$gap)
note_seven <- "The other seven categories differed by under 1.5 points each"

## ---- R1: paired dots, all ten categories ----
r1_d <- wide |>
  mutate(cat = reorder(cat, (male + female) / 2), is_h = cat == "Humor") |>
  pivot_longer(c(female, male), names_to = "g", values_to = "s")
r1 <- ggplot(r1_d, aes(s, cat)) +
  geom_line(aes(group = cat, color = is_h), linewidth = 0.5) +
  geom_point(aes(shape = g, color = is_h, fill = is_h), size = 3.4, stroke = 0.9) +
  scale_shape_manual(values = c(female = 21, male = 16), guide = "none") +
  scale_color_manual(values = c(`TRUE` = accent, `FALSE` = stone), guide = "none") +
  scale_fill_manual(values = c(`TRUE` = bg, `FALSE` = bg), guide = "none") +
  annotate("text", x = hum$female - 0.8, y = "Humor", label = sprintf("classified female %.1f%%", hum$female),
           hjust = 1, family = fam, size = 3.5, color = accent) +
  annotate("text", x = hum$male + 0.8, y = "Humor", label = sprintf("classified male %.1f%%  (%s)", hum$male, gap_lbl),
           hjust = 0, family = fam, size = 3.5, color = accent) +
  scale_x_continuous(limits = c(0, 45), labels = function(x) paste0(x, "%"), expand = expansion(0)) +
  labs(x = "% of tweets in each classification (open = classified female, filled = classified male)", y = NULL) +
  coord_cartesian(clip = "off")
r1 <- lab(r1)

## ---- W4: equal-share scatter ----
w4_d <- wide |> mutate(role = case_when(cat == "Humor" ~ "h", cat %in% c("Personal growth", "Health & fitness") ~ "m", TRUE ~ "o"))
lim <- 42
w4 <- ggplot(w4_d, aes(female, male)) +
  geom_abline(slope = 1, intercept = 0, color = stone, linewidth = 0.5) +
  annotate("text", x = 36, y = 37.6, label = "same share in both", angle = 45, family = fam, size = 3.3, color = stone_txt) +
  geom_segment(data = filter(w4_d, role != "o"), aes(xend = female, yend = female, color = role), linewidth = 0.4, linetype = "solid") +
  geom_point(aes(color = role), size = 3.4) +
  scale_color_manual(values = c(h = accent, m = stone, o = ctx), guide = "none") +
  annotate("text", x = hum$female - 0.9, y = hum$male, hjust = 1, family = fam, size = 3.6, color = accent,
           label = sprintf("Humor  %s\n%.1f%% classified male\n%.1f%% classified female", gap_lbl, hum$male, hum$female)) +
  geom_text(data = filter(w4_d, role == "m"), aes(label = sprintf("%s  %.1f points", cat, gap)),
            hjust = 0, nudge_x = 0.9, family = fam, size = 3.3, color = stone_txt) +
  annotate("text", x = 10.5, y = 4, hjust = 0, family = fam, size = 3.3, color = stone_txt,
           label = "seven other categories,\neach within 1.5 points of the line") +
  scale_x_continuous(limits = c(0, lim), labels = function(x) paste0(x, "%"), expand = expansion(0)) +
  scale_y_continuous(limits = c(0, lim), labels = function(x) paste0(x, "%"), expand = expansion(0)) +
  coord_equal(clip = "off") +
  labs(x = "% of tweets classified female", y = "% of tweets classified male")
w4 <- lab(w4)

## ---- T2: per-100 unit grids, largest remainder within each classification ----
lr <- function(p) { f <- floor(p); r <- 100 - sum(f); f[order(p - f, decreasing = TRUE)[seq_len(r)]] <- f[order(p - f, decreasing = TRUE)[seq_len(r)]] + 1; f }
cells <- shares |>
  mutate(k = lr(share), .by = gender) |>
  arrange(gender, cat != "Humor") |>
  reframe(cell = rep(cat, k), .by = gender) |>
  mutate(i = row_number() - 1, .by = gender) |>
  mutate(col = i %% 10, row = 9 - i %/% 10, h = cell == "Humor")
k_h <- cells |> summarise(k = sum(h), .by = gender)
stopifnot(all(cells |> count(gender) |> pull(n) == 100))
cat("T2 Humor cells:", paste(k_h$gender, k_h$k), "\n")
glab <- c(female = sprintf("Classified female: %.1f%% Humor", hum$female),
          male = sprintf("Classified male: %.1f%% Humor", hum$male))
t2_note <- paste0("Each grid = 100 tweets in that classification; squares rounded (",
                  k_h$k[k_h$gender == "female"], " and ", k_h$k[k_h$gender == "male"], ").  ",
                  gap_lbl, " for Humor.\n", note_seven, ".")
t2 <- ggplot(cells, aes(col, row)) +
  geom_tile(aes(fill = h), width = 0.86, height = 0.86) +
  scale_fill_manual(values = c(`TRUE` = accent, `FALSE` = ctx), guide = "none") +
  facet_wrap(~gender, labeller = as_labeller(glab)) +
  coord_equal(clip = "off") +
  labs(x = t2_note, y = NULL)
t2 <- lab(t2, theme(axis.text = element_blank(),
                    strip.text = element_text(family = fam, size = 13, color = accent, hjust = 0),
                    axis.title.x = element_text(size = 10.5, color = stone_txt, hjust = 0, lineheight = 1.25, margin = margin(t = 14)),
                    panel.spacing = unit(3, "lines")))

## ---- B0: Humor-only paired bars ----
b0_d <- filter(shares, cat == "Humor") |> mutate(g = recode(gender, female = "Classified female", male = "Classified male"))
b0 <- ggplot(b0_d, aes(share, g)) +
  geom_col(fill = accent, width = 0.5) +
  geom_text(aes(label = if_else(gender == "male", sprintf("%.1f%%  (%s)", share, gap_lbl), sprintf("%.1f%%", share))),
            hjust = -0.08, family = fam, size = 4.5, color = accent) +
  annotate("text", x = 0, y = 2.62, hjust = 0, family = fam, size = 3.5, color = stone_txt, label = paste0(note_seven, ".")) +
  scale_x_continuous(limits = c(0, 40), expand = expansion(0)) +
  labs(x = "% of tweets in each classification categorized as Humor", y = NULL) +
  coord_cartesian(clip = "off")
b0 <- lab(b0, theme(axis.text.x = element_blank(), axis.text.y = element_text(size = 12, color = ink, hjust = 0)))

## ---- save ----
for (nm in c("R1", "W4", "T2", "B0")) {
  f <- file.path(out_dir, glue("mm_2026_50_cheap_{nm}.png"))
  ggsave(f, get(tolower(nm)), width = fig_w, height = fig_h, dpi = fig_dpi, device = ragg::agg_png, bg = bg)
  cat("saved", f, "\n")
}
