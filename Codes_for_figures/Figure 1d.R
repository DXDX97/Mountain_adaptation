library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

# ============================================================
# 1. Paths
# ============================================================

file_path <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
output_dir <-"E:/Mountain_adaptation/Publication/Figure_prepare"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# ============================================================
# 2. Read and prepare data
# ============================================================

df <- read_excel(file_path, sheet = "Fig1d") %>%
  filter(
    !is.na(`Evaluation Method`),
    trimws(`Evaluation Method`) != "Total"
  )

method_order <- c(
  "Model-based",
  "Statistical / econometric",
  "Perception / qualitative",
  "Quasi-experimental",
  "Experimental"
)

plot_data <- df %>%
  select(`Evaluation Method`, `Ex-ante`, Implemented) %>%
  pivot_longer(
    cols = c(`Ex-ante`, Implemented),
    names_to = "Evidence",
    values_to = "Count"
  ) %>%
  mutate(
    Count = as.numeric(Count),
    Method = factor(
      `Evaluation Method`,
      levels = rev(method_order)
    ),
    Evidence = factor(
      Evidence,
      levels = c("Ex-ante", "Implemented")
    )
  )

bubble_data <- plot_data %>%
  filter(!is.na(Count), Count > 0) %>%
  mutate(
    label_col = ifelse(Count >= 15, "white", "black")
  )

# ============================================================
# 3. Bubble matrix
# ============================================================

p <- ggplot(
  plot_data,
  aes(x = Evidence, y = Method)
) +
  
  geom_tile(
    fill = "white",
    color = NA,
    width = 1,
    height = 1
  ) +
  
  # Draw all grid lines once
  geom_vline(
    xintercept = c(0.5, 1.5, 2.5),
    color = "black",
    size = 0.35
  ) +
  
  geom_hline(
    yintercept = seq(0.5, 5.5, by = 1),
    color = "black",
    size = 0.35
  ) +
  
  geom_point(
    data = bubble_data,
    aes(size = Count, fill = Count),
    shape = 21,
    color = "black",
    stroke = 0.35
  ) +
  
  geom_text(
    data = bubble_data,
    aes(label = Count, color = label_col),
    family = "Arial",
    size = 8 / ggplot2::.pt,
    show.legend = FALSE
  ) +
  
  scale_color_identity() +
  
  scale_size_area(
    max_size = 12,
    limits = c(0, max(bubble_data$Count)),
    guide = "none"
  ) +
  
  scale_fill_gradient(
    low = "#DCE8F6",
    high = "#2B69B1",
    limits = c(0, max(bubble_data$Count)),
    guide = "none"
  ) +
  
  scale_x_discrete(
    expand = expansion(add = 0.5)
  ) +
  
  scale_y_discrete(
    labels = c(
      "Experimental",
      "Quasi-exp.",
      "Perception /\nqualitative",
      "Statistical /\neconometric",
      "Model-based"
    ),
    expand = expansion(add = 0.5)
  ) +
  
  labs(
    x = "Evidence category",
    y = "Evaluation method"
  ) +
  
  coord_cartesian(clip = "on") +
  
  theme_minimal(base_family = "Arial") +
  
  theme(
    panel.grid = element_blank(),
    
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      color = "black",
      margin = margin(t = 5)
    ),
    
    axis.title.y = element_text(
      size = 11,
      face = "bold",
      color = "black",
      angle = 90,
      margin = margin(r = 2)
    ),
    
    axis.text.x = element_text(
      size = 9,
      color = "black",
      margin = margin(t = 3)
    ),
    
    axis.text.y = element_text(
      size = 9,
      color = "black",
      lineheight = 0.9,
      margin = margin(r = 1)
    ),
    
    axis.ticks = element_blank(),
    legend.position = "none",
    
    plot.margin = margin(
      t = 1,
      r = 1,
      b = 1,
      l = 0
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    )
  )

# ============================================================
# 4. Save
# ============================================================

ggsave(
  file.path(output_dir, "Fig1d.png"),
  plot = p,
  width = 65,
  height = 95,
  units = "mm",
  dpi = 600,
  bg = "white"
)

ggsave(
  file.path(output_dir, "Fig1d.pdf"),
  plot = p,
  width = 65,
  height = 95,
  units = "mm",
  device = cairo_pdf,
  bg = "white"
)