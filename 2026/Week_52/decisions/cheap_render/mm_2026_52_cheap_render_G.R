# MM 2026 W52: cheap renders G1-G3 (disposable). Arguments: frozen series CSV, output folder.
library(ggplot2)
a <- commandArgs(trailingOnly = TRUE)
d <- read.csv(if (length(a)) a[1] else here::here("data/2026/measles_us_annual.csv")); out <- if (length(a) > 1) a[2] else "."
now <- d$cases[d$year == 2026]; since <- sum(d$cases[d$year %in% 2000:2025]); pre <- mean(d$cases[d$year %in% 1953:1962])
k <- function(x) formatC(round(x), format = "d", big.mark = ",")
acc <- "#722F37"; mid <- "#7A7068"; pale <- "#C9C4BA"; ink <- "#2C2825"; sec <- "#72685F"; bg <- "#F5F3EE"; ff <- "DM Sans"
ttl <- "Measles came back. How far back?"
sbt <- "So far in 2026, the US has reported more measles cases than in the previous 26 years combined.\nIn an average year before the 1963 vaccine, that was about a week's worth of reported cases."
cpt <- "2026 is provisional, through December 17. Average year = mean of 1953-62; actual weeks varied. Counts are unadjusted for population growth.\nSource: CDC, with major processing by Our World in Data"
th <- theme_void(base_family = ff) + theme(plot.background = element_rect(fill = bg, color = NA),
  plot.title = element_text(size = 28, face = "bold", color = ink, margin = margin(b = 8)),
  plot.subtitle = element_text(size = 14, color = sec, lineheight = 1.25, margin = margin(b = 12)),
  plot.caption = element_text(size = 8.5, color = sec, hjust = 0, lineheight = 1.3, margin = margin(t = 12)), plot.margin = margin(18, 20, 14, 20))
tx <- function(x, y, l, s = 4.6, col = ink, h = 0, f = "plain", v = 0.5) annotate("text", x = x, y = y, label = l, size = s, color = col, hjust = h, vjust = v, fontface = f, family = ff)
bx <- function(x0, x1, y0, y1, fill, ...) annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill, ...)
fin <- function(p, id, top = 10) ggsave(file.path(out, paste0("mm_2026_52_cheap_", id, ".png")), p + scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, top), expand = c(0, 0)) + coord_cartesian(clip = "off") + labs(title = ttl, subtitle = sbt, caption = cpt) + th, width = 10, height = 7.5, dpi = 320, device = ragg::agg_png, bg = bg)

s <- 0.80 / now; f <- now / pre; wk <- (0:51) / 52                 # bars: 2026 = 80% of width; strip: one year = full width
bars <- list(
  bx(0, since * s, 8.1, 9.7, mid), tx(0.012, 8.9, "2000-2025 combined", 5, "white"), tx(since * s + 0.012, 8.9, k(since), 11, mid, f = "bold"),
  bx(0, now * s, 6.1, 7.7, acc), tx(0.012, 6.9, "2026, through December 17", 5, "white", f = "bold"), tx(now * s + 0.012, 6.9, k(now), 11, acc, f = "bold"))
strip <- list(annotate("rect", xmin = wk, xmax = wk + 1 / 52, ymin = 0.9, ymax = 2.5, fill = NA, color = "#A9A097", linewidth = 0.4), bx(0, f, 0.9, 2.5, acc),
  tx(1, 0.35, "52 weeks", 4.6, sec, h = 1), tx(0, 0.35, "2026 would fill about one week", 4.6, acc, f = "bold"))
hd <- paste0("One average year before the vaccine: ", k(pre), " reported cases")
fin(ggplot() + bars + strip + tx(0, 3.15, hd, 5, ink, f = "bold"), "G1")
fun <- data.frame(x = c(0, now * s, f, 0), y = c(6.1, 6.1, 2.5, 2.5))
fin(ggplot() + geom_polygon(data = fun, aes(x, y), fill = acc, alpha = 0.10) + bars + strip + tx(1, 3.15, hd, 5, ink, h = 1, f = "bold"), "G2")
r <- function(v, y, l, col, f = "plain") list(bx(0, v / pre, y, y + 1.4, if (v > 1e5) pale else col), tx(0, y + 1.95, paste0(l, ": ", k(v), ", ", format(round(365 * v / pre, 1)), " days"), 5, col, f = f))
fin(ggplot() + r(since, 7, "2000-2025 combined", mid) + r(now, 4, "2026, through December 17", acc, "bold") + r(pre, 1, "Average year before the vaccine", ink), "G3")
cat("gap px  G1/G2:", round((now - since) * s * 3022), " G3:", round((now - since) / pre * 3022), "  sliver px:", round(f * 3022), "\n")
