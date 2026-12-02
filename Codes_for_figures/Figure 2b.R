library(readxl)
library(ggplot2)
library(openxlsx)

# ============================================================
# 1. File paths
# ============================================================

input_file <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

output_png   <- file.path(output_dir, "Fig2b.png")
output_pdf   <- file.path(output_dir, "Fig2b.pdf")
output_excel <- file.path(output_dir, "Fig2b.xlsx")

# ============================================================
# 2. Read data
# ============================================================

df <- readxl::read_excel(
  input_file,
  sheet = "Fig2a&2b&3"
)

nm <- tolower(gsub("\\s+", " ", trimws(names(df))))

li <- which(nm == "limitation type")
ei <- which(nm == "evidence category")

if (length(li) != 1 || length(ei) != 1) {
  stop(
    "Columns 'Limitation type' and/or ",
    "'Evidence Category' not found uniquely."
  )
}

limitation <- trimws(as.character(df[[li]]))
evidence   <- trimws(as.character(df[[ei]]))

# Standardise evidence categories
evidence[
  !is.na(evidence) &
    grepl("^ex[ -]?ante", evidence, ignore.case = TRUE)
] <- "Ex-ante"

evidence[
  !is.na(evidence) &
    grepl("^implemented", evidence, ignore.case = TRUE)
] <- "Implemented"

print(table(evidence, useNA = "ifany"))

# ============================================================
# 3. Limitation categories
# ============================================================

categories <- c(
  "Trade-offs or mixed outcomes",
  "Model or scenario dependence",
  "Limited causal attribution",
  "Context dependence",
  "Reliance on proxy indicators"
)

unknown <- unique(
  limitation[
    !is.na(limitation) &
      nzchar(limitation) &
      !(limitation %in% c(
        categories,
        "No major identified limitations"
      ))
  ]
)

if (length(unknown) > 0) {
  stop(
    "Unrecognised limitation types: ",
    paste(unknown, collapse = " | ")
  )
}

keep <- !is.na(limitation) &
  limitation %in% categories

if (!any(keep)) {
  stop("No matching limitation records were found.")
}

invalid_evidence <- is.na(evidence[keep]) |
  !(evidence[keep] %in% c("Ex-ante", "Implemented"))

if (any(invalid_evidence)) {
  stop("Unknown Evidence Category among limitation records.")
}

# ============================================================
# 4. Calculate limitation counts
# ============================================================

tab <- as.data.frame(
  table(
    Limitation = factor(
      limitation[keep],
      levels = categories
    ),
    Evidence = factor(
      evidence[keep],
      levels = c("Ex-ante", "Implemented")
    )
  ),
  stringsAsFactors = FALSE
)

names(tab)[3] <- "Count"

tab$Limitation <- as.character(tab$Limitation)
tab$Evidence   <- as.character(tab$Evidence)

totals <- aggregate(
  Count ~ Limitation,
  tab,
  sum
)

totals <- totals[
  order(
    -totals$Count,
    match(totals$Limitation, categories)
  ),
  ,
  drop = FALSE
]

ordered <- totals$Limitation

# Plot positions
tab$ypos <- 6 - match(tab$Limitation, ordered)

tab$ymin <- tab$ypos - 0.26
tab$ymax <- tab$ypos + 0.26

tab$xmin <- 0
tab$xmax <- 0

for (cat_i in ordered) {
  
  a <- which(
    tab$Limitation == cat_i &
      tab$Evidence == "Ex-ante"
  )
  
  b <- which(
    tab$Limitation == cat_i &
      tab$Evidence == "Implemented"
  )
  
  tab$xmin[a] <- 0
  tab$xmax[a] <- tab$Count[a]
  
  tab$xmin[b] <- tab$Count[a]
  tab$xmax[b] <- tab$Count[a] + tab$Count[b]
}

totals$ypos <- 6 - seq_len(nrow(totals))

# ============================================================
# 5. Create diagonal stripes for Ex-ante
# ============================================================

empty_hatches <- function() {
  
  data.frame(
    sx = numeric(0),
    ex = numeric(0),
    sy = numeric(0),
    ey = numeric(0)
  )
}

make_hatches <- function(
  left, right, bottom, top,
  spacing = 0.58,
  slope = 1.6
) {
  
  out <- empty_hatches()
  
  if (!is.finite(left) ||
      !is.finite(right) ||
      right <= left) {
    return(out)
  }
  
  h <- top - bottom
  
  offsets <- seq(
    left - h * slope,
    right,
    by = spacing
  )
  
  for (s in offsets) {
    
    a <- max(left, s)
    b <- min(right, s + h * slope)
    
    if (b <= a) next
    
    out <- rbind(
      out,
      data.frame(
        sx = a,
        ex = b,
        sy = bottom + (a - s) / slope,
        ey = bottom + (b - s) / slope
      )
    )
  }
  
  out
}

hatches <- empty_hatches()

for (i in which(
  tab$Evidence == "Ex-ante" &
  tab$Count > 0
)) {
  
  hatches <- rbind(
    hatches,
    make_hatches(
      tab$xmin[i],
      tab$xmax[i],
      tab$ymin[i],
      tab$ymax[i]
    )
  )
}

# ============================================================
# 6. Manual legend
# ============================================================

max_count <- max(totals$Count)

x_max <- max_count +
  max(3, max_count * 0.18)

legend_y <- 5.90
legend_h <- 0.20

legend_w <- max(
  0.6,
  max_count * 0.055
)

legend_left1 <- max_count * 0.04
legend_left2 <- max_count * 0.52

legend_rect <- data.frame(
  xmin = c(
    legend_left1,
    legend_left2
  ),
  xmax = c(
    legend_left1 + legend_w,
    legend_left2 + legend_w
  ),
  ymin = legend_y - legend_h / 2,
  ymax = legend_y + legend_h / 2
)

legend_hatches <- make_hatches(
  legend_rect$xmin[1],
  legend_rect$xmax[1],
  legend_rect$ymin[1],
  legend_rect$ymax[1],
  spacing = max(0.11, legend_w / 4),
  slope = 1.6
)

hatches <- rbind(
  hatches,
  legend_hatches
)

legend_text <- data.frame(
  xpos = c(
    legend_rect$xmax[1],
    legend_rect$xmax[2]
  ) + max(0.18, max_count * 0.025),
  
  ypos = legend_y,
  
  label = c(
    "Ex-ante",
    "Implemented"
  )
)

# ============================================================
# 7. Labels and colours
# ============================================================

labels <- c(
  "Trade-offs or mixed outcomes" =
    "Trade-offs or mixed outcomes",
  
  "Model or scenario dependence" =
    "Model or scenario dependence",
  
  "Limited causal attribution" =
    "Limited causal attribution",
  
  "Context dependence" =
    "Context dependence",
  
  "Reliance on proxy indicators" =
    "Reliance on proxy indicators"
)

fill_green   <- "#83C778"
stripe_green <- "#346B3C"

border_color <- "black"
border_size  <- 0.25

# ============================================================
# 8. Create plot
# ============================================================

p <- ggplot() +
  
  # ----------------------------------------------------------
# Bar fills (without borders initially)
# ----------------------------------------------------------

geom_rect(
  data = tab,
  aes(
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax
  ),
  inherit.aes = FALSE,
  fill = fill_green,
  colour = NA
) +
  
  # ----------------------------------------------------------
# Manual legend fills
# ----------------------------------------------------------

geom_rect(
  data = legend_rect,
  aes(
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax
  ),
  inherit.aes = FALSE,
  fill = fill_green,
  colour = NA
)

# ------------------------------------------------------------
# Diagonal stripes
# ------------------------------------------------------------

if (nrow(hatches) > 0) {
  
  p <- p +
    
    geom_segment(
      data = hatches,
      aes(
        x = sx,
        xend = ex,
        y = sy,
        yend = ey
      ),
      inherit.aes = FALSE,
      colour = stripe_green,
      size = 0.26
    )
}

# ------------------------------------------------------------
# Black outlines drawn LAST
# ------------------------------------------------------------

p <- p +
  
  geom_rect(
    data = tab[tab$Count > 0, ],
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax
    ),
    inherit.aes = FALSE,
    fill = NA,
    colour = border_color,
    size = border_size
  ) +
  
  geom_rect(
    data = legend_rect,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax
    ),
    inherit.aes = FALSE,
    fill = NA,
    colour = border_color,
    size = border_size
  ) +
  
  # ----------------------------------------------------------
# Count labels at bar ends
# ----------------------------------------------------------

geom_text(
  data = totals,
  aes(
    x = Count + 0.28,
    y = ypos,
    label = Count
  ),
  inherit.aes = FALSE,
  hjust = 0,
  family = "Arial",
  size = 9 / ggplot2::.pt,
  colour = "black"
) +
  
  # ----------------------------------------------------------
# Manual legend text
# ----------------------------------------------------------

geom_text(
  data = legend_text,
  aes(
    x = xpos,
    y = ypos,
    label = label
  ),
  inherit.aes = FALSE,
  hjust = 0,
  family = "Arial",
  size = 9 / ggplot2::.pt,
  colour = "black"
) +
  
  # ----------------------------------------------------------
# Axes
# ----------------------------------------------------------

scale_y_continuous(
  breaks = 5:1,
  labels = unname(labels[ordered]),
  expand = c(0, 0)
) +
  
  scale_x_continuous(
    breaks = pretty(
      c(0, max_count),
      n = 5
    ),
    expand = c(0, 0)
  ) +
  
  coord_cartesian(
    xlim = c(0, x_max),
    ylim = c(0.50, 6.12),
    clip = "off"
  ) +
  
  labs(
    x = "Number of interventions",
    y = NULL
  ) +
  
  theme_classic(
    base_family = "Arial"
  ) +
  
  theme(
    # --------------------------------------------------------
    # Axis titles
    # --------------------------------------------------------
    
    axis.title.x = element_text(
      family = "Arial",
      face = "bold",
      size = 11,
      colour = "black",
      margin = margin(t = 3)
    ),
    
    # --------------------------------------------------------
    # Axis labels
    # --------------------------------------------------------
    
    axis.text.x = element_text(
      family = "Arial",
      size = 9,
      colour = "black"
    ),
    
    axis.text.y = element_text(
      family = "Arial",
      size = 9,
      colour = "black",
      margin = margin(r = 6)
    ),
    
    # --------------------------------------------------------
    # Horizontal axis
    # --------------------------------------------------------
    
    axis.line.x = element_line(
      colour = "black",
      size = 0.35
    ),
    
    axis.ticks.x = element_line(
      colour = "black",
      size = 0.35
    ),
    
    # --------------------------------------------------------
    # Vertical axis - added
    # --------------------------------------------------------
    
    axis.line.y = element_line(
      colour = "black",
      size = 0.35
    ),
    
    axis.ticks.y = element_blank(),
    
    # --------------------------------------------------------
    # Other settings
    # --------------------------------------------------------
    
    panel.grid = element_blank(),
    
    plot.margin = margin(
      t = 1,
      r = 3,
      b = 1,
      l = 8
    ),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = NA
    )
  )

# ============================================================
# 9. Plot preview
# ============================================================

print(p)

# ============================================================
# 10. Export PNG - 130 x 50 mm
# ============================================================

ggsave(
  filename = output_png,
  plot = p,
  width = 130,
  height = 50,
  units = "mm",
  dpi = 600,
  bg = "white"
)

# ============================================================
# 11. Export PDF - 130 x 50 mm
# ============================================================

ggsave(
  filename = output_pdf,
  plot = p,
  width = 130,
  height = 50,
  units = "mm",
  device = cairo_pdf,
  bg = "white"
)

# ============================================================
# 12. Export statistics to Excel
# ============================================================

exante <- tab[
  tab$Evidence == "Ex-ante",
  c("Limitation", "Count")
]

implemented <- tab[
  tab$Evidence == "Implemented",
  c("Limitation", "Count")
]

export_data <- data.frame(
  "Limitation type" = ordered,
  
  "Ex-ante (n)" =
    exante$Count[
      match(ordered, exante$Limitation)
    ],
  
  "Implemented (n)" =
    implemented$Count[
      match(ordered, implemented$Limitation)
    ],
  
  "Total (n)" =
    totals$Count[
      match(ordered, totals$Limitation)
    ],
  
  check.names = FALSE
)

# Add total row
export_data <- rbind(
  export_data,
  
  data.frame(
    "Limitation type" = "Total",
    "Ex-ante (n)" = sum(exante$Count),
    "Implemented (n)" = sum(implemented$Count),
    "Total (n)" = sum(totals$Count),
    check.names = FALSE
  )
)

openxlsx::write.xlsx(
  export_data,
  file = output_excel,
  overwrite = TRUE
)

# ============================================================
# 13. Completion
# ============================================================

cat("\nCounts by group:\n")

print(
  tab[, c("Limitation", "Evidence", "Count")],
  row.names = FALSE
)

cat(
  "\nTotal with limitations:",
  sum(totals$Count),
  "\n"
)

cat("\nGenerated files:\n")
cat(output_png, "\n")
cat(output_pdf, "\n")
cat(output_excel, "\n")

