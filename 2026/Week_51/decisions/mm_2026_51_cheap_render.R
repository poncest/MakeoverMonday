# Disposable cheap renders, MM 2026 W51 -- no theme, minimal labels.
# Identical scaffolding: 10 x 7 in, ragg, 200 dpi, same colours, same share strip.
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(patchwork); library(glue)})

g <- read.csv("gift_groups.csv") |> arrange(day)
short <- c("Partridge\n(with pear tree)", "Doves", "Hens", "Calling\nbirds", "Rings", "Geese",
           "Swans", "Maids", "Ladies", "Lords", "Pipers", "Drummers")
g$short <- short
cols <- c("Human services" = "#B5523B", "Bird gifts" = "#6E6A64", "Gold rings" = "#C9C2B6")
fig_w <- 10; fig_h <- 7; dpi <- 200
base <- theme_minimal(base_family = "DM Sans", base_size = 11) +
  theme(legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())

shares <- g |> group_by(group) |>
  summarise(`One set of each` = sum(set_price), `Every verse (364 gifts)` = sum(song_cost)) |>
  tidyr::pivot_longer(-group, names_to = "basis", values_to = "usd") |>
  group_by(basis) |> mutate(pct = usd / sum(usd)) |> ungroup() |>
  mutate(basis = factor(basis, c("Every verse (364 gifts)", "One set of each")),
         group = factor(group, names(cols)))

share_strip <- ggplot(shares, aes(pct, basis, fill = group)) +
  geom_col(width = 0.6, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(pct > 0.05, sprintf("%.1f%%", 100 * pct), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            color = "white", family = "DM Sans", size = 3.6, fontface = "bold") +
  scale_fill_manual(values = cols, guide = "none") +
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  labs(x = "Share of spending", y = NULL) + base

save <- function(p, f) ggsave(f, p, width = fig_w, height = fig_h, dpi = dpi, device = ragg::agg_png)

# ---- F1: price x repetitions rectangles --------------------------------------
f1 <- g |> mutate(xmax = cumsum(times_received), xmin = xmax - times_received)
p1 <- ggplot(f1) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = set_price, fill = group),
            color = "white", linewidth = 0.4) +
  geom_text(aes((xmin + xmax) / 2, set_price + ifelse(day == 11, 2200, 0),
                label = paste0(short, "\n", scales::dollar(round(song_cost)))), vjust = -0.2,
            family = "DM Sans", size = 2.7, lineheight = 0.9) +
  annotate("text", x = 0, y = 15500, hjust = 0, family = "DM Sans", size = 3.2,
           label = glue("Height = price of one set; width = verses it arrives in.\n",
                        "Area = whole-song cost (swans: 6 x ${scales::comma(g$set_price[7], accuracy = 0.01)} = ",
                        "${scales::comma(g$song_cost[7], accuracy = 0.01)})")) +
  scale_fill_manual(values = cols, name = NULL) +
  scale_x_continuous(breaks = NULL) +
  scale_y_continuous(labels = scales::dollar, expand = expansion(c(0, 0.2))) +
  labs(title = "F1 - price x repetitions", x = "Width = verses each set arrives in (12 down to 1)",
       y = "Price of one set") + base
save(p1 / share_strip + plot_layout(heights = c(2.6, 1)), "F1.png")

# ---- F2: the song's triangle (cell area ~ set price) -------------------------
tri <- tidyr::expand_grid(verse = 1:12, day = 1:12) |> filter(day <= verse) |>
  left_join(g, by = "day") |> mutate(side = sqrt(set_price / max(g$set_price)) * 0.92)
p2 <- ggplot(tri) +
  geom_tile(aes(day, verse, width = side, height = side, fill = group)) +
  geom_text(data = g, aes(day, 12.7, label = scales::dollar(round(song_cost))),
            family = "DM Sans", size = 2.5, angle = 45, hjust = 1, vjust = 1) +
  geom_text(data = g, aes(day, 0.4, label = gsub("\n", " ", short)), family = "DM Sans",
            size = 2.4, angle = 45, hjust = 0, vjust = 0) +
  annotate("text", x = 13.2, y = 6, hjust = 0, family = "DM Sans", size = 3.2, lineheight = 1,
           label = "Each square = one set arriving\nin a verse; square area = price\nof one set. Below each column:\nwhole-song cost") +
  scale_fill_manual(values = cols, name = NULL) +
  scale_y_reverse(breaks = 1:12, labels = paste("Verse", 1:12), limits = c(15.2, -3.2)) +
  scale_x_continuous(breaks = NULL) + coord_fixed(clip = "off") +
  labs(title = "F2 - the song's triangle", x = NULL, y = NULL) + base +
  theme(plot.margin = margin(5, 190, 5, 5))
save(p2 / share_strip + plot_layout(heights = c(2.6, 1)), "F2.png")

# ---- F3: control, two 100% columns + repetition companion --------------------
p3a <- ggplot(mutate(shares, basis = forcats::fct_rev(basis)), aes(basis, pct, fill = group)) +
  geom_col(width = 0.55, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * pct)),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            color = "white", family = "DM Sans", size = 3.8, fontface = "bold") +
  scale_fill_manual(values = cols, name = NULL) +
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  labs(title = "F3 - control: composition columns", x = NULL, y = "Share of spending") + base
p3b <- ggplot(g, aes(times_received, reorder(short, -day), fill = group)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = times_received), hjust = -0.3, family = "DM Sans", size = 3) +
  scale_fill_manual(values = cols, guide = "none") +
  labs(x = "Verses each set arrives in", y = NULL) + base + theme(axis.text.y = element_text(size = 8))
save(p3a + p3b + plot_layout(widths = c(1.2, 1)), "F3.png")

# ---- F4 (late challenger, designed after F1-F3 were seen; logged by timing) ----
# Equal cells: gift rows (song order) x verse columns; whole-song cost as a bar.
cells <- tidyr::expand_grid(day = 1:12, verse = 1:12) |> filter(verse >= day) |>
  left_join(g, by = "day")
row_lab <- g |> mutate(lab = gsub("\n", " ", short))
p4a <- ggplot(cells, aes(verse, day, fill = group)) +
  geom_tile(width = 0.86, height = 0.86) +
  geom_text(data = row_lab, aes(x = 0.3, y = day, label = lab), inherit.aes = FALSE,
            hjust = 1, family = "DM Sans", size = 3) +
  geom_text(data = row_lab, aes(x = 13, y = day, label = paste0("x", times_received)),
            inherit.aes = FALSE, hjust = 0, family = "DM Sans", size = 2.8, color = "grey35") +
  scale_fill_manual(values = cols, name = NULL) +
  scale_x_continuous(breaks = 1:12, labels = paste0("V", 1:12), position = "top",
                     expand = expansion(add = c(5.6, 1.2))) +
  scale_y_reverse(breaks = NULL) +
  labs(title = "F4 - gift ledger (late challenger)", x = "Verse", y = NULL,
       subtitle = "One square = one set arriving in a verse") + base +
  coord_cartesian(clip = "off") + theme(panel.grid = element_blank())
p4b <- ggplot(g, aes(song_cost, day, fill = group)) +
  geom_col(orientation = "y", width = 0.72) +
  geom_text(aes(label = glue("{scales::dollar(round(song_cost))}  ({scales::dollar(set_price, accuracy = 1)} a set)")),
            hjust = -0.05, family = "DM Sans", size = 2.8) +
  scale_fill_manual(values = cols, guide = "none") +
  scale_y_reverse(breaks = NULL) +
  scale_x_continuous(labels = scales::dollar, expand = expansion(c(0, 0.55))) +
  labs(x = "Whole-song cost", y = NULL, subtitle = "Cost across every verse") + base +
  theme(panel.grid.major.y = element_blank())
save((p4a + p4b + plot_layout(widths = c(1.25, 1))) / share_strip +
       plot_layout(heights = c(2.6, 1)), "F4.png")
