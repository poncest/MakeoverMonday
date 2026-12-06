# MM-2026-W49 | Step 5 cheap renders (disposable; sandbox, stand-in fonts)
# Rule frozen in decisions/mm_2026_49_evaluation.md BEFORE this script ran.
# Identical scaffold for G1 / G2 / G3: title, subtitle, count strip, caption,
# palette, canvas 10 x 7 in, 320 dpi, ragg export. No connectors.
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
  library(glue); library(scales); library(magick)
})
path <- here::here("data", "2026", "Airline Delays FlightAware.xlsx")
a <- read_excel(path, sheet = "Aggregates")
names(a) <- c("day", "delay", "us_delay", "cancel", "us_cancel")
a <- a |>
  mutate(day = as.Date(day), other_delay = delay - us_delay, other_cancel = cancel - us_cancel) |>
  filter(day <= as.Date("2026-11-13"))           # Nov 14 quarantined
stopifnot(nrow(a) == 3)

pts <- bind_rows(
  a |> transmute(day, pop = "U.S.-related", cancel = us_cancel, delay = us_delay),
  a |> transmute(day, pop = "Other flights", cancel = other_cancel, delay = other_delay)
) |>
  mutate(per100 = 100 * cancel / delay,
         day_lab = format(day, "Nov %d"),
         pop = factor(pop, levels = c("U.S.-related", "Other flights")))
stopifnot(nrow(pts) == 6, sum(pts$cancel > pts$delay) == 1)

us12 <- filter(pts, pop == "U.S.-related", day == as.Date("2026-11-12"))
us13 <- filter(pts, pop == "U.S.-related", day == as.Date("2026-11-13"))

col_us <- "#722F37"; col_oth <- "#7A7068"; bg <- "#F5F3EE"; ink <- "#2C2825"; muted <- "#72685F"
pal <- c("U.S.-related" = col_us, "Other flights" = col_oth)
fam <- "DM Sans"

# ---- shared copy (identical in all three) ----
title_txt <- "When cancellations outnumbered delays"
sub_txt <- paste0(
  "Recorded cancellations per 100 recorded delays, November 11-13, 2026. Burgundy: flights within, into or out of\n",
  "the United States. Grey: all other flights. ",
  glue("U.S.-related, Nov 12 to 13: cancellations {comma(us12$cancel)} to {comma(us13$cancel)} ",
       "(x{number(us13$cancel / us12$cancel, .1)}); delays {comma(us12$delay)} to {comma(us13$delay)} ",
       "(x{number(us13$delay / us12$delay, .01)}).")
)
cap_txt <- paste0(
  "A count ratio, not a cancellation rate: the denominator is recorded delays, not scheduled flights. ",
  "Nov 14 not shown: its counts do not match FlightAware's later total.\n",
  "Source: FlightAware, via #MakeoverMonday 2026 W49 | cheap render, stand-in fonts"
)

scaffold <- function(p) {
  p + labs(title = title_txt, subtitle = sub_txt, caption = cap_txt) +
    theme_minimal(base_family = fam, base_size = 12) +
    theme(plot.background = element_rect(fill = bg, color = NA),
          panel.grid.minor = element_blank(),
          legend.position = "none",
          plot.title = element_text(face = "bold", size = 20, color = ink),
          plot.subtitle = element_text(color = muted, size = 11, lineheight = 1.15, margin = margin(b = 14)),
          plot.caption = element_text(color = muted, size = 8.5, hjust = 0, lineheight = 1.15),
          plot.title.position = "plot", plot.caption.position = "plot",
          plot.margin = margin(20, 28, 14, 20))
}

pts <- pts |> mutate(lab = glue("{day_lab}: {number(per100, .1)}"),
  # G1 offsets: grey cluster fanned out; G2: Nov 11 pair split above/below
  g1_dx = c(1.07, 1.07, 0.93, 0.93, 1.0, 1.07)[seq_len(n())],
  g1_dy = c(1, 1, 1, 1.18, 0.80, 1.18)[seq_len(n())],
  g1_hj = c(0, 0, 1, 1, 0.5, 0)[seq_len(n())],
  g2_vj = c(1.6, 0.5, 0.5, -0.6, 0.5, 0.5)[seq_len(n())])

# ---- G1: log-log scatter, parity diagonal + iso guides ----
guides <- tibble(k = c(1, 10, 100), lab = c("1 per 100", "10 per 100", "100 per 100: cancellations = delays"))
xr <- c(2000, 30000)
gl <- guides |> crossing(x = xr) |> mutate(y = x * k / 100)
g1 <- ggplot(pts, aes(delay, cancel)) +
  geom_line(data = gl, aes(x, y, group = k), color = "#B8B1A6",
            linewidth = ifelse(gl$k == 100, 0.8, 0.4)) +
  annotate("text", x = 25000, y = 25000 * guides$k / 100 * 1.12, label = guides$lab,
           family = fam, size = 3.2, color = muted, hjust = 1, vjust = 0) +
  geom_point(aes(color = pop), size = 3.6) +
  geom_text(aes(x = delay * g1_dx, y = cancel * g1_dy, label = lab, color = pop, hjust = g1_hj),
            family = fam, size = 3.4, vjust = 0.5) +
  scale_color_manual(values = pal) +
  scale_x_log10("Recorded delays (log scale)", labels = comma, limits = xr) +
  scale_y_log10("Recorded cancellations (log scale)", labels = comma, limits = c(20, 30000)) +
  coord_cartesian(clip = "off")

# ---- G2: linear ratio dot plot, parity line at 100 ----
g2 <- ggplot(pts, aes(day, per100)) +
  geom_hline(yintercept = 100, color = ink, linewidth = 0.8) +
  annotate("text", x = min(pts$day) - 0.45, y = 104, label = "100 per 100: as many cancellations as delays",
           family = fam, size = 3.4, color = ink, hjust = 0, vjust = 0) +
  geom_point(aes(color = pop), size = 3.6) +
  geom_text(aes(label = number(per100, .1), color = pop, vjust = g2_vj), family = fam, size = 3.6, hjust = -0.35) +
  scale_color_manual(values = pal) +
  scale_x_date(NULL, breaks = unique(pts$day), labels = function(d) format(d, "%b %d"),
               expand = expansion(add = 0.45)) +
  scale_y_continuous("Cancellations per 100 recorded delays", limits = c(0, 135), breaks = seq(0, 125, 25)) +
  coord_cartesian(clip = "off")

# ---- G3: ledger (control) ----
led <- pts |> mutate(col = as.numeric(factor(day_lab)), row = ifelse(pop == "U.S.-related", 2, 1),
                     val = number(per100, .1), big = per100 >= 100)
g3 <- ggplot(led) +
  annotate("text", x = 1:3, y = 2.8, label = sort(unique(led$day_lab)), family = fam, size = 4.4, color = ink, fontface = "bold") +
  annotate("text", x = 0.3, y = c(2, 1), label = c("U.S.-related", "Other flights"), family = fam,
           size = 4.4, color = c(col_us, col_oth), hjust = 1, fontface = "bold") +
  geom_text(aes(col, row, label = val, color = pop, size = big), family = fam, fontface = "bold") +
  annotate("text", x = 2, y = 0.3, label = "Values are cancellations per 100 recorded delays. Above 100 = more cancellations than delays.",
           family = fam, size = 3.4, color = muted) +
  scale_size_manual(values = c(`FALSE` = 7, `TRUE` = 11)) +
  scale_color_manual(values = pal) +
  scale_x_continuous(limits = c(-0.8, 3.5)) + scale_y_continuous(limits = c(0, 3.1)) +
  theme_void()


# ---- G4 (POST-HOC, added after Steven's first read of G1-G3; logged by timing) ----
cnt <- pts |>
  select(day, day_lab, pop, cancel, delay, per100) |>
  pivot_longer(c(cancel, delay), names_to = "measure", values_to = "n") |>
  mutate(measure = factor(measure, levels = c("delay", "cancel")),
         row = 4 - as.numeric(factor(day_lab)),
         y = row + ifelse(measure == "cancel", 0.17, -0.17))
xmax <- max(cnt$n)
g4 <- ggplot(cnt) +
  geom_rect(aes(xmin = 0, xmax = n, ymin = y - 0.15, ymax = y + 0.15,
                fill = ifelse(measure == "cancel", as.character(pop), NA), color = pop),
            linewidth = 0.5) +
  geom_text(aes(x = n, y = y, label = comma(n), color = pop), hjust = -0.15, family = fam, size = 3.2) +
  geom_text(data = distinct(cnt, pop, row, day_lab), aes(x = 0, y = row, label = day_lab),
            hjust = 1.15, family = fam, size = 3.6, color = ink) +
  geom_text(data = distinct(cnt, pop, row, per100),
            aes(x = xmax * 1.22, y = row, label = paste0(number(per100, .1), " per 100"), color = pop),
            hjust = 0, family = fam, size = 3.8, fontface = "bold") +
  geom_text(data = tibble(pop = factor("U.S.-related", levels(pts$pop)), x = 9201, y = 1.17),
            aes(x = x, y = y), label = "solid = cancellations, outlined = delays",
            hjust = -0.42, vjust = 0.5, family = fam, size = 3.2, color = muted) +
  facet_wrap(~pop, ncol = 1) +
  scale_fill_manual(values = pal, na.value = NA) +
  scale_color_manual(values = pal) +
  scale_x_continuous(NULL, limits = c(0, xmax * 1.55), labels = comma, breaks = seq(0, 15000, 5000)) +
  scale_y_continuous(NULL, breaks = NULL) +
  coord_cartesian(clip = "off") +
  theme(strip.text = element_text(hjust = 0, face = "bold", size = 12))

dir.create(here::here("_scratch", "cheap"), showWarnings = FALSE)
for (nm in c("G1", "G2", "G3", "G4")) {
  p <- scaffold(get(tolower(nm)))
  if (nm == "G4") p <- p + theme(panel.grid.major.y = element_blank(), strip.text = element_text(hjust = 0, face = "bold", size = 12, family = fam), plot.margin = margin(20, 28, 14, 60))
  if (nm == "G3") p <- p + theme(panel.grid = element_blank(), axis.text = element_blank(), axis.title = element_blank())
  f <- here::here("_scratch", "cheap", glue("mm_2026_49_cheap_{nm}.png"))
  ggsave(f, p, width = 10, height = 7, units = "in", dpi = 320, device = ragg::agg_png, bg = bg)
  info <- image_info(image_read(f)); cat(nm, info$width, "x", info$height, "\n")
  stopifnot(info$width == 3200, info$height == 2240)
  image_write(image_resize(image_read(f), "400x"), sub("\\.png$", "_400.png", f))
}
print(pts |> select(day, pop, cancel, delay, per100))
