library(readxl)
library(dplyr)
library(ggplot2)

# ============================================================
# 1. Read data
# ============================================================
file_path <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

df <- read_excel(file_path, sheet = "Fig1a&1b")

# ============================================================
# 2. Count studies by year
# ============================================================
year_count <- df %>%
  filter(!is.na(Year)) %>%
  mutate(Year = as.numeric(as.character(Year))) %>%
  count(Year, name = "n") %>%
  arrange(Year)

# ============================================================
# 3. Vertical layout, but all text remains horizontal
# ============================================================
p <- ggplot(year_count, aes(x = Year, y = n)) +
  geom_line(color = "#084A85", size = 1.1) +
  geom_point(shape = 21, size = 2.2, stroke = 0.8,
             fill = "white", color = "#084A85") +
  # Other years: labels to the right of points
  geom_text(
    data = subset(year_count, Year != 2025),
    aes(label = n, y = n + 1.4),
    size = 8 / ggplot2::.pt,
    color = "#084A85",
    family = "Arial"
  ) +
  
  # 2025: label above the point
  geom_text(
    data = subset(year_count, Year == 2025),
    aes(label = n),
    hjust = 0.5,
    vjust = -1,
    size = 8 / ggplot2::.pt,
    color = "#084A85",
    family = "Arial"
  ) +
  scale_x_reverse(
    breaks = seq(min(year_count$Year), max(year_count$Year), by = 1),
    expand = expansion(add = 0.18)
  ) +
  scale_y_continuous(
    breaks = seq(0, ceiling(max(year_count$n) / 4) * 4, by = 4),
    limits = c(0, ceiling(max(year_count$n) / 4) * 4 + 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(x = "Year", y = "Number of studies") +
  coord_flip() +
  theme_classic(base_family = "Arial", base_size = 11) +
  theme(
    axis.title.x = element_text(size = 11, face = "bold", color = "black",
                                margin = margin(t = 3)),
    axis.title.y = element_text(size = 11, face = "bold", color = "black",
                                margin = margin(r = 3)),
    axis.text.x = element_text(size = 9, angle = 0, hjust = 0.5,
                               color = "black"),
    axis.text.y = element_text(size = 9, angle = 0, hjust = 1,
                               color = "black"),
    axis.line = element_line(color = "black", size = 0.6),
    axis.ticks = element_line(color = "black", size = 0.5),
    axis.ticks.length = grid::unit(1.5, "mm"),
    panel.grid = element_blank(),
    plot.margin = margin(t = 2, r = 3, b = 2, l = 2),
    plot.background = element_rect(fill = NA, color = NA),
    panel.background = element_rect(fill = NA, color = NA)
  )

# ============================================================
# 4. Save figure, 50 mm wide x 95 mm high
# ============================================================
ggsave(
  file.path(output_dir, "Fig1b.png"),
  plot = p,
  width = 50,
  height = 95,
  units = "mm",
  dpi = 600,
  bg = "transparent"
)
ggsave(file.path(output_dir, "Fig1b.pdf"),
       plot = p, width = 50, height = 95, units = "mm", device = cairo_pdf,
       bg = "white")
