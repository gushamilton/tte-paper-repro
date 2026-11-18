# Figure S2: flow of records in the updated search and review of candidate pairs (counts in data/search_flow.csv).
suppressMessages(library(ggplot2))
f <- read.csv("data/search_flow.csv"); f$text <- gsub("\\\\n", "\n", f$text)
arrows <- data.frame(x = c(30, 72, 30, 72, 30, 72, 51, 51, 51, 51), y = c(88, 88, 72, 72, 56, 56, 40, 24, 13, 13),
                     xend = c(30, 72, 30, 72, 44, 58, 51, 51, 32, 70), yend = c(80, 80, 64, 64, 48, 48, 32, 5, 13, 13))
g <- ggplot(f, aes(x, y)) + geom_segment(data = arrows, aes(x = x, y = y, xend = xend, yend = yend), arrow = arrow(length = unit(2, "mm")), colour = "grey30") +
  geom_label(aes(label = text, fill = box %in% c("review", "locked")), size = 2.7, label.padding = unit(3, "mm"), lineheight = 0.95) +
  scale_fill_manual(values = c(`FALSE` = "#eef3f8", `TRUE` = "#fdf0e6"), guide = "none") + coord_cartesian(xlim = c(0, 100), ylim = c(0, 97)) + theme_void()
ggsave("output/figure_S2.png", g, width = 10, height = 11, dpi = 300)
