library(readxl)
library(dplyr)
library(ggplot2)

# ============================================================
# 1. Read data
# ============================================================

file_path <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
df <- read_excel(file_path, sheet = "Fig2a&2b&3")
output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"

# ============================================================
# 2. Clean and classify data
# ============================================================

data <- df %>%
  transmute(
    Evidence = trimws(as.character(`Evidence Category`)),
    Score = suppressWarnings(as.numeric(as.character(Score)))
  ) %>%
  filter(
    !is.na(Evidence),
    !is.na(Score),
    Score %in% c(-1, 0, 1, 2)
  ) %>%
  mutate(
    Evidence = case_when(
      grepl("Ex-ante|Ex ante", Evidence, ignore.case = TRUE) ~ "Ex-ante",
      grepl("Implemented", Evidence, ignore.case = TRUE) ~ "Implemented",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Evidence))

# Add all evaluations
data_all <- bind_rows(
  data,
  data %>% mutate(Evidence = "All evaluations")
)

# ============================================================
# 3. Calculate counts and percentages
# ============================================================

score_order <- c(1, 2, 0, -1)
groups <- c("Ex-ante", "Implemented", "All evaluations")

plot_data <- expand.grid(
  Evidence = groups,
  Score = score_order,
  stringsAsFactors = FALSE
) %>%
  left_join(
    data_all %>% count(Evidence, Score, name = "n"),
    by = c("Evidence", "Score")
  ) %>%
  mutate(n = ifelse(is.na(n), 0, n)) %>%
  group_by(Evidence) %>%
  mutate(
    total = sum(n),
    pct = ifelse(total > 0, n / total * 100, 0)
  ) %>%
  ungroup() %>%
  mutate(
    score_order = match(Score, score_order),
    y = case_when(
      Evidence == "Ex-ante" ~ 3,
      Evidence == "Implemented" ~ 2,
      Evidence == "All evaluations" ~ 1
    )
  ) %>%
  arrange(Evidence, score_order) %>%
  group_by(Evidence) %>%
  mutate(
    xmax = cumsum(pct),
    xmin = xmax - pct,
    xmid = (xmin + xmax) / 2
  ) %>%
  ungroup()

# ============================================================
# 4. Labels and colours
# ============================================================

fill_colors <- c(
  "1"  = "#83C778",
  "2"  = "#006B43",
  "0"  = "#FFE08A",
  "-1" = "#C9C9C9"
)

fill_labels <- c(
  "Effective\n(with limitations)",
  "Effective\n(no clear limitations)",
  "Inconclusive",
  "Ineffective /\nadverse"
)

n_exante <- sum(data$Evidence == "Ex-ante")
n_implemented <- sum(data$Evidence == "Implemented")
n_all <- nrow(data)

y_labels <- c(
  paste0("All evaluations\n(n = ", n_all, ")"),
  paste0("Implemented\n(n = ", n_implemented, ")"),
  paste0("Ex-ante\n(n = ", n_exante, ")")
)

# ============================================================
# 5. Prepare percentage labels
# ============================================================

label_inside <- plot_data %>%
  filter(pct >= 4)

label_outside <- plot_data %>%
  filter(pct > 0, pct < 4) %>%
  mutate(
    label_y = y - 0.43,
    label_x = xmid
  )

# ============================================================
# 6. Create figure
# ============================================================

p <- ggplot() +
  
  geom_rect(
    data = plot_data,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = y - 0.26,
      ymax = y + 0.26,
      fill = as.character(Score)
    ),
    inherit.aes = FALSE,
    color = "black",
    size = 0.25
  ) +
  
  geom_text(
    data = label_inside,
    aes(
      x = xmid,
      y = y,
      label = sprintf("%.1f%%", pct),
      color = factor(Score == 2)
    ),
    inherit.aes = FALSE,
    size = 8 / ggplot2::.pt,
    fontface = "plain",
    show.legend = FALSE
  ) +
  
  geom_segment(
    data = label_outside,
    aes(
      x = xmid,
      xend = label_x,
      y = y - 0.26,
      yend = label_y + 0.07
    ),
    inherit.aes = FALSE,
    color = "#555555",
    size = 0.3
  ) +
  
  geom_text(
    data = label_outside,
    aes(
      x = label_x,
      y = label_y,
      label = sprintf("%.1f%%", pct)
    ),
    inherit.aes = FALSE,
    color = "black",
    size = 8 / ggplot2::.pt,
    fontface = "plain",
    vjust = 1,
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = c("TRUE" = "white", "FALSE" = "black")
  ) +
  
  scale_fill_manual(
    values = fill_colors,
    breaks = as.character(score_order),
    labels = fill_labels,
    drop = FALSE
  ) +
  
  scale_x_continuous(
    breaks = seq(0, 100, 20),
    limits = c(0, 103),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    breaks = c(1, 2, 3),
    labels = y_labels,
    limits = c(0.5, 3.55),
    expand = c(0, 0)
  ) +
  
  labs(
    x = "Share of evaluations (%)",
    y = NULL,
    fill = NULL
  ) +
  
  theme_classic(base_size = 9) +
  
  theme(
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 6)
    ),
    axis.title.y = element_text(
      size = 11
    ),
    axis.text.x = element_text(
      size = 9,
      color = "black"
    ),
    axis.text.y = element_text(
      size = 9,
      color = "black",
      lineheight = 1.0,
      margin = margin(r = 6)
    ),
    axis.ticks.y = element_blank(),
    axis.line = element_line(
      color = "black",
      size = 0.4
    ),
    axis.ticks.x = element_line(
      color = "black",
      size = 0.35
    ),
    panel.grid = element_blank(),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.box.just = "left",
    legend.text = element_text(
      size = 8,
      lineheight = 0.9
    ),
    legend.key.width = grid::unit(0.6, "cm"),
    legend.key.height = grid::unit(0.35, "cm"),
    legend.spacing.x = grid::unit(0.08, "cm"),
    legend.spacing.y = grid::unit(0.01, "cm"),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
    legend.box.margin = margin(t = 0, r = 0, b = 0, l = -48),
    plot.margin = margin(
      t = 2,
      r = 5,
      b = 2,
      l = 2
    ),
    plot.background = element_rect(
      fill = "white",
      color = NA
    )
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 1,
      byrow = TRUE,
      keywidth = grid::unit(6, "mm"),
      keyheight = grid::unit(3.5, "mm"),
      override.aes = list(
        colour = "black",
        size = 0.35
      )
    )
  )

# ============================================================
# 7. Save figure
# ============================================================

output_plot <- file.path(output_dir, "Fig2a.png")

ggsave(
  filename = output_plot,
  plot = p,
  width = 130,
  height = 60,
  units = "mm",
  dpi = 600,
  bg = "white"
)

# ============================================================
# 8. Export statistical data to Excel
# ============================================================

output_excel <- file.path(output_dir, "Fig2a.xlsx")

export_data <- plot_data %>%
  select(Evidence, Score, n, total, pct) %>%
  arrange(
    factor(Evidence, levels = groups),
    match(Score, score_order)
  )

writexl::write_xlsx(
  export_data,
  path = output_excel
)

cat("Statistical data saved to:", output_excel, "\n")

