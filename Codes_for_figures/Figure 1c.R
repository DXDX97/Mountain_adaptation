library(readxl)
library(dplyr)
library(stringr)
library(purrr)
library(tidyr)
library(openxlsx)
library(ggplot2)

# ============================================================
# 1. File paths
# ============================================================

input_file <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"

output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

output_excel <- file.path(output_dir, "Fig1c.xlsx")
output_plot  <- file.path(output_dir, "Fig1c.png")
output_pdf   <- file.path(output_dir, "Fig1c.pdf")

# ============================================================
# 2. Read data
# ============================================================

df <- read_excel(input_file, sheet = "Fig1c")

author_col  <- "Authors"
sector_col  <- "Adaptation Sector"
measure_col <- "Simplified Measures"

required_cols <- c(author_col, sector_col, measure_col)

missing_cols <- setdiff(required_cols, names(df))

if (length(missing_cols) > 0) {
  stop("Missing columns: ", paste(missing_cols, collapse = ", "))
}

# ============================================================
# 3. Functions
# ============================================================

get_author_et_al <- function(author_text) {
  
  if (is.na(author_text) || str_trim(author_text) == "") {
    return(NA_character_)
  }
  
  first_author_block <- str_split(author_text, ";")[[1]][1] %>%
    str_trim()
  
  surname <- str_split(first_author_block, ",")[[1]][1] %>%
    str_trim()
  
  paste0(surname, " et al.")
}

clean_sector_name <- function(x) {
  
  x <- str_trim(x)
  x <- str_to_lower(x)
  
  recode(
    x,
    "agriculture"    = "Agriculture",
    "ecosystem"      = "Ecosystem",
    "forestry"       = "Forestry",
    "health"         = "Health",
    "infrastructure" = "Infrastructure",
    "livelihoods"    = "Livelihoods",
    "tourism"        = "Tourism",
    "water"          = "Water",
    .default = str_to_title(x)
  )
}

split_sectors <- function(sector_text) {
  
  if (is.na(sector_text) || str_trim(sector_text) == "") {
    return(character(0))
  }
  
  parts <- str_split(
    sector_text,
    "\\s*;\\s*|\\s*,\\s*|\\s*/\\s*|\\s+and\\s+"
  )[[1]]
  
  parts <- str_trim(parts)
  parts <- parts[parts != ""]
  
  parts <- clean_sector_name(parts)
  
  unique(parts)
}

# ============================================================
# 4. Prepare intervention data
# ============================================================

df2 <- df %>%
  mutate(
    AuthorEtAl = map_chr(
      .data[[author_col]],
      get_author_et_al
    ),
    
    MeasureLabel = ifelse(
      is.na(.data[[measure_col]]) |
        str_trim(.data[[measure_col]]) == "",
      NA_character_,
      paste0(
        .data[[measure_col]],
        " (",
        AuthorEtAl,
        ")"
      )
    ),
    
    SectorList = map(
      .data[[sector_col]],
      split_sectors
    )
  ) %>%
  filter(!is.na(MeasureLabel))

# ============================================================
# 5. Identify all sectors
# ============================================================

all_sectors <- df2 %>%
  pull(SectorList) %>%
  unlist() %>%
  unique()

all_sectors <- c(
  "Agriculture",
  sort(setdiff(all_sectors, "Agriculture"))
)

# ============================================================
# 6. Generate sector pairs
# ============================================================

pair_rows <- list()

for (i in seq_len(nrow(df2))) {
  
  sectors_i <- df2$SectorList[[i]]
  measure_i <- df2$MeasureLabel[i]
  
  if (length(sectors_i) == 0 || is.na(measure_i)) next
  
  if (length(sectors_i) == 1) {
    
    pair_rows[[length(pair_rows) + 1]] <- data.frame(
      SectorX = sectors_i,
      SectorY = sectors_i,
      Measure = measure_i,
      stringsAsFactors = FALSE
    )
    
  } else {
    
    combs <- t(combn(sectors_i, 2))
    
    tmp1 <- data.frame(
      SectorX = combs[, 1],
      SectorY = combs[, 2],
      Measure = measure_i,
      stringsAsFactors = FALSE
    )
    
    tmp2 <- data.frame(
      SectorX = combs[, 2],
      SectorY = combs[, 1],
      Measure = measure_i,
      stringsAsFactors = FALSE
    )
    
    pair_rows[[length(pair_rows) + 1]] <- bind_rows(
      tmp1,
      tmp2
    )
  }
}

pair_df <- bind_rows(pair_rows)

# ============================================================
# 7. Summarise intervention counts
# ============================================================

cell_text_df <- pair_df %>%
  group_by(SectorX, SectorY) %>%
  summarise(
    Measures = paste(unique(Measure), collapse = "\n"),
    Count = n_distinct(Measure),
    .groups = "drop"
  )

# ============================================================
# 8. Create text matrix
# ============================================================

matrix_text <- matrix(
  "",
  nrow = length(all_sectors),
  ncol = length(all_sectors),
  dimnames = list(all_sectors, all_sectors)
)

for (i in seq_len(nrow(cell_text_df))) {
  
  sx <- cell_text_df$SectorX[i]
  sy <- cell_text_df$SectorY[i]
  
  matrix_text[sx, sy] <- cell_text_df$Measures[i]
}

matrix_df <- as.data.frame(
  matrix_text,
  stringsAsFactors = FALSE
)

matrix_df <- cbind(
  Sector = rownames(matrix_df),
  matrix_df
)

# ============================================================
# 9. Create count matrix
# ============================================================

count_grid_full <- expand.grid(
  SectorX = all_sectors,
  SectorY = all_sectors,
  stringsAsFactors = FALSE
) %>%
  left_join(
    cell_text_df %>%
      select(SectorX, SectorY, Count),
    by = c("SectorX", "SectorY")
  ) %>%
  mutate(
    Count = ifelse(is.na(Count), 0, Count)
  )

count_grid_half <- count_grid_full %>%
  mutate(
    x_id = match(SectorX, all_sectors),
    y_id = match(SectorY, all_sectors),
    
    Pair1 = ifelse(
      x_id >= y_id,
      SectorX,
      SectorY
    ),
    
    Pair2 = ifelse(
      x_id >= y_id,
      SectorY,
      SectorX
    )
  ) %>%
  group_by(Pair1, Pair2) %>%
  summarise(
    Count = max(Count, na.rm = TRUE),
    .groups = "drop"
  )

# ============================================================
# 10. Prepare plotting data
# ============================================================

plot_grid <- expand.grid(
  Pair1 = all_sectors,
  Pair2 = all_sectors,
  stringsAsFactors = FALSE
) %>%
  mutate(
    row_id = match(Pair1, all_sectors),
    col_id = match(Pair2, all_sectors)
  ) %>%
  filter(row_id >= col_id) %>%
  select(Pair1, Pair2)

plot_df <- plot_grid %>%
  left_join(
    count_grid_half,
    by = c("Pair1", "Pair2")
  ) %>%
  mutate(
    Count = ifelse(is.na(Count), 0, Count)
  )

plot_df <- plot_df %>%
  mutate(
    Pair1 = factor(Pair1, levels = all_sectors),
    Pair2 = factor(Pair2, levels = rev(all_sectors))
  )

plot_df2 <- plot_df %>%
  mutate(
    x_num = match(as.character(Pair2), all_sectors),
    y_num = match(as.character(Pair1), all_sectors)
  )

diag_df <- plot_df2 %>%
  filter(
    as.character(Pair1) == as.character(Pair2)
  )

# ============================================================
# 11. Prepare bubbles and label colours
# ============================================================

# Counts >= 15: white labels
# Counts < 15: black labels

bubble_nonzero <- plot_df2 %>%
  filter(Count > 0) %>%
  mutate(
    label_col = ifelse(
      Count >= 15,
      "white",
      "black"
    )
  )

# ============================================================
# 12. Create figure
# ============================================================

p <- ggplot() +
  
  # ----------------------------------------------------------
# White matrix cells with BLACK borders
# ----------------------------------------------------------

geom_tile(
  data = plot_df2,
  aes(
    x = x_num,
    y = y_num
  ),
  fill = "white",
  color = "black",
  size = 0.35,
  width = 1,
  height = 1
) +
  
  # ----------------------------------------------------------
# Diagonal cells with BLACK borders
# ----------------------------------------------------------

geom_tile(
  data = diag_df,
  aes(
    x = x_num,
    y = y_num
  ),
  fill = "grey95",
  color = "black",
  size = 0.35,
  width = 1,
  height = 1
) +
  
  # ----------------------------------------------------------
# Bubbles
# ----------------------------------------------------------

geom_point(
  data = bubble_nonzero,
  aes(
    x = x_num,
    y = y_num,
    size = Count,
    fill = Count
  ),
  shape = 21,
  color = "black",
  stroke = 0.35,
  alpha = 0.9
) +
  
  # ----------------------------------------------------------
# Bubble labels: white for dark blue, black otherwise
# ----------------------------------------------------------

geom_text(
  data = bubble_nonzero,
  aes(
    x = x_num,
    y = y_num,
    label = Count,
    color = label_col
  ),
  family = "Arial",
  size = 8 / ggplot2::.pt,
  fontface = "plain",
  show.legend = FALSE
) +
  
  scale_color_identity() +
  
  # ----------------------------------------------------------
# Manual bubble size legend
# ----------------------------------------------------------

annotate(
  "text",
  x = 4.55,
  y = 1.4,
  label = "Number of interventions",
  family = "Arial",
  fontface = "bold",
  size = 11 / ggplot2::.pt,
  hjust = 0.5,
  color = "black"
) +
  
  annotate(
    "point",
    x = 4.05,
    y = 0.9,
    shape = 21,
    size = 2.8,
    fill = "#DCE8F6",
    color = "black",
    stroke = 0.35
  ) +
  
  annotate(
    "segment",
    x = 4.38,
    xend = 4.96,
    y = 0.9,
    yend = 0.9,
    size = 0.35,
    color = "black",
    arrow = grid::arrow(
      length = grid::unit(1.4, "mm"),
      type = "closed"
    )
  ) +
  
  annotate(
    "point",
    x = 5.50,
    y = 0.9,
    shape = 21,
    size = 10,
    fill = "#2B69B1",
    color = "black",
    stroke = 0.35
  ) +
  
  # ----------------------------------------------------------
# Bubble size
# ----------------------------------------------------------

scale_size_area(
  max_size = 12,
  limits = c(0, 40),
  guide = "none"
) +
  
  # ----------------------------------------------------------
# Blue gradient
# ----------------------------------------------------------

scale_fill_gradient(
  low = "#DCE8F6",
  high = "#2B69B1",
  limits = c(1, max(bubble_nonzero$Count)),
  guide = "none"
) +
  
  # ----------------------------------------------------------
# Axes
# ----------------------------------------------------------

scale_x_continuous(
  breaks = seq_along(all_sectors),
  labels = all_sectors,
  expand = c(0, 0)
) +
  
  scale_y_continuous(
    breaks = seq_along(all_sectors),
    labels = all_sectors,
    expand = c(0, 0)
  ) +
  
  coord_cartesian(clip = "off") +
  
  labs(
    x = "Sector",
    y = "Sector"
  ) +
  
  theme_minimal(base_family = "Arial") +
  
  theme(
    panel.grid = element_blank(),
    
    axis.text.x = element_text(
      family = "Arial",
      angle = 45,
      hjust = 1,
      vjust = 1,
      color = "black",
      size = 9
    ),
    
    axis.text.y = element_text(
      family = "Arial",
      color = "black",
      size = 9
    ),
    
    axis.title.x = element_text(
      family = "Arial",
      size = 11,
      face = "bold",
      color = "black",
      margin = margin(t = 2)
    ),
    
    axis.title.y = element_text(
      family = "Arial",
      size = 11,
      face = "bold",
      color = "black",
      margin = margin(r = 2)
    ),
    
    axis.ticks = element_blank(),
    
    legend.position = "none",
    
    plot.margin = margin(3, 3, 0, 3),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      color = NA
    )
  )

# ============================================================
# 13. Save PNG and PDF
# ============================================================

ggsave(
  filename = output_plot,
  plot = p,
  width = 95,
  height = 95,
  units = "mm",
  dpi = 600,
  bg = "white"
)

ggsave(
  filename = output_pdf,
  plot = p,
  width = 95,
  height = 95,
  units = "mm",
  device = cairo_pdf,
  bg = "white"
)

print(p)

# ============================================================
# 14. Export Excel
# ============================================================

wb <- createWorkbook()

# ------------------------------------------------------------
# Sheet 1: Matrix_Text
# ------------------------------------------------------------

addWorksheet(wb, "Matrix_Text")

writeData(
  wb,
  "Matrix_Text",
  matrix_df
)

text_style <- createStyle(
  wrapText = TRUE,
  valign = "top"
)

addStyle(
  wb,
  "Matrix_Text",
  text_style,
  rows = 2:(nrow(matrix_df) + 1),
  cols = 2:ncol(matrix_df),
  gridExpand = TRUE,
  stack = TRUE
)

setColWidths(
  wb,
  "Matrix_Text",
  cols = 1:ncol(matrix_df),
  widths = 22
)

for (r in 2:(nrow(matrix_df) + 1)) {
  setRowHeights(
    wb,
    "Matrix_Text",
    rows = r,
    heights = 60
  )
}

# ------------------------------------------------------------
# Sheet 2: Bubble_Data
# ------------------------------------------------------------

addWorksheet(wb, "Bubble_Data")

writeData(
  wb,
  "Bubble_Data",
  plot_df %>%
    mutate(
      SectorX = as.character(Pair2),
      SectorY = as.character(Pair1)
    ) %>%
    select(
      SectorX,
      SectorY,
      Count
    )
)

# ------------------------------------------------------------
# Sheet 3: Pair_Details
# ------------------------------------------------------------

addWorksheet(wb, "Pair_Details")

writeData(
  wb,
  "Pair_Details",
  pair_df
)

saveWorkbook(
  wb,
  output_excel,
  overwrite = TRUE
)

# ============================================================
# 15. Completion
# ============================================================

cat("\nGenerated files:\n")
cat(output_excel, "\n")
cat(output_plot, "\n")
cat(output_pdf, "\n")
