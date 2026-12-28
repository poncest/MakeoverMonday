# MM 2026 W52: cheap renders F1-F3 (disposable). Arguments: series CSV, output folder.
library(ggplot2); library(patchwork)
a <- commandArgs(trailingOnly = TRUE)
url <- "https://ourworldindata.org/grapher/number-of-measles-cases.csv?v=1&csvType=full&useColumnShortNames=false"
raw <- read.csv(if (length(a)) a[1] else url, colClasses = "character")
out <- if (length(a) > 1) a[2] else "."
d <- data.frame(year = as.integer(raw[[grep("^year$", names(raw), ignore.case = TRUE)]]), n = as.numeric(raw[[ncol(raw)]]))
now <- d$n[d$year == 2026]; since <- sum(d$n[d$year %in% 2000:2025]); pre <- mean(d$n[d$year %in% 1953:1962]); day <- pre / 365
k <- function(x) formatC(round(x), format = "d", big.mark = ",")
acc <- "#722F37"; mid <- "#7A7068"; pale <- "#C9C4BA"; ink <- "#2C2825"; bg <- "#F5F3EE"; ff <- "DM Sans"
ttl <- "Measles came back. How far back?"
sbt <- "In 2026, the US reported more measles cases than in the previous 26 years combined.\nBefore vaccination, that was about a week's worth."
cpt <- "Reported cases. 2026 is provisional, through December 17. Pre-vaccine year = 1953-62 average.\nData: CDC via Our World in Data"
l26 <- paste0("2026, through Dec 17: ", k(now)); l00 <- paste0("2000-2025 combined: ", k(since)); lpre <- paste0("Average pre-vaccine year: ", k(pre))
th <- theme_void(base_family = ff) + theme(plot.background = element_rect(fill = bg, color = NA),
  plot.title = element_text(size = 24, face = "bold", color = ink, margin = margin(b = 8)),
  plot.subtitle = element_text(size = 13, color = ink, lineheight = 1.2, margin = margin(b = 14)),
  plot.caption = element_text(size = 9, color = "#72685F", hjust = 0, lineheight = 1.2, margin = margin(t = 12)),
  plot.title.position = "plot", plot.caption.position = "plot", plot.margin = margin(20, 20, 16, 20))
tx <- function(x, y, lab, col = ink, ...) annotate("text", x = x, y = y, label = lab, color = col, family = ff, size = 4.6, ...)
save <- function(p, id) ggsave(file.path(out, paste0("mm_2026_52_cheap_", id, ".png")), p, width = 10, height = 7, dpi = 320, device = ragg::agg_png, bg = bg)

## F1: one column = one week; modern totals stand above the old year at the same cell size ----
g <- 0.90
cells <- function(days, x0, y0) { i <- seq_len(ceiling(days)) - 1; f <- pmin(1, days - i)
  data.frame(xmin = x0 + i %/% 7, ymin = y0 + i %% 7, h = f * g) }
yr <- cells(365, 0, 0); A <- cells(since / day, 0, 16); B <- cells(now / day, 20, 16)
r <- function(df, fill) geom_rect(data = df, aes(xmin = xmin, xmax = xmin + g, ymin = ymin, ymax = ymin + h), fill = fill)
f1 <- ggplot() + r(yr, pale) + r(A, mid) + r(B, acc) +
  tx(2, 19, l00, hjust = 0) + tx(22, 19, l26, acc, hjust = 0, fontface = "bold") +
  tx(0, 9.0, paste0(lpre, ", drawn as 365 days"), hjust = 0) +
  tx(0, -1.6, paste0("1 column = 1 week, about ", k(round(7 * day, -2)), " cases"), "#655C55", hjust = 0) +
  coord_equal(xlim = c(0, 53), ylim = c(-2.4, 25.6), expand = FALSE, clip = "off") + labs(title = ttl, subtitle = sbt, caption = cpt) + th
save(f1, "F1")

## F2: full series, then 2000-2026 magnified, with the combined total as a reference ----
s <- d[d$year >= 1938, ]; z <- d[d$year >= 2000, ]; ax <- theme(axis.text.x = element_text(size = 10, color = "#72685F", margin = margin(t = 4)), plot.title = element_text(size = 13), plot.margin = margin(4, 14, 4, 0))
p1 <- ggplot(s, aes(year, n)) + annotate("segment", x = 1953, xend = 1962, y = pre, yend = pre, color = ink, linewidth = 1) +
  geom_line(color = mid, linewidth = 0.7) + geom_point(data = s[s$year == 2026, ], color = acc, size = 3) +
  tx(1964, pre + 1.2e5, sub(": ", ":\n", lpre), hjust = 0, lineheight = 1) + tx(2026, 6e4, sub(": ", ":\n", l26), acc, hjust = 1, fontface = "bold", vjust = 0, lineheight = 1) +
  scale_x_continuous(breaks = c(1940, 1963, 2000, 2026)) + scale_y_continuous(limits = c(0, 9.6e5), expand = c(0, 0)) + coord_cartesian(clip = "off") +
  labs(title = "1938-2026") + th + ax
p2 <- ggplot(z, aes(year, n)) + geom_hline(yintercept = since, color = mid, linetype = "22", linewidth = 0.8) + geom_line(color = mid, linewidth = 0.7) +
  geom_point(data = z[z$year == 2026, ], color = acc, size = 3) + tx(2000, since + 420, l00, hjust = 0) + tx(2025.3, now + 100, l26, acc, hjust = 1, fontface = "bold") +
  scale_x_continuous(breaks = c(2000, 2013, 2026)) + scale_y_continuous(limits = c(0, 1e4), expand = c(0, 0)) + coord_cartesian(clip = "off") +
  labs(title = "2000-2026, magnified 96 times") + th + ax
stopifnot(9.6e5 / 1e4 == 96)
save(p2 + p1 + plot_annotation(title = ttl, subtitle = sbt, caption = cpt, theme = th), "F2")

## F3: areas on one scale ----
q <- function(v, x0) data.frame(xmin = x0, xmax = x0 + sqrt(v), ymin = 0, ymax = sqrt(v))
S <- rbind(q(since, 0), q(now, 370), q(pre, 749)); S$f <- c(mid, acc, pale)
f3 <- ggplot(S) + geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = S$f) +
  tx(0, sqrt(since) + 18, sub(": ", ":\n", l00), hjust = 0, vjust = 0, lineheight = 1) + tx(370, sqrt(now) + 18, sub(": ", ":\n", l26), acc, hjust = 0, vjust = 0, fontface = "bold", lineheight = 1) +
  tx(769, sqrt(pre) - 45, sub(": ", ":\n", lpre), hjust = 0, lineheight = 1) + tx(0, -28, "Area = reported cases", "#655C55", hjust = 0) +
  coord_equal(xlim = c(0, 1477), ylim = c(-45, 735), expand = FALSE, clip = "off") + labs(title = ttl, subtitle = sbt, caption = cpt) + th
save(f3, "F3")
