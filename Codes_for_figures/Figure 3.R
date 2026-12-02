# ==============================================================
# Adaptation effectiveness matrix - compact final version
# ==============================================================

input_file <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"

for (pkg in c("readxl", "ggplot2")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

library(readxl)
library(ggplot2)

if (!file.exists(input_file)) stop("Input file not found: ", input_file)

# ==============================================================
# 1. Read data
# ==============================================================

dat <- as.data.frame(read_excel(input_file, sheet = "Fig2a&2b&3"), check.names = FALSE)

required <- c(
  "Adaptation Sector",
  "Outcome Category",
  "Score",
  "Evidence Category"
)

miss <- setdiff(required, names(dat))
if (length(miss) > 0) {
  stop("Missing columns: ", paste(miss, collapse = ", "))
}

dat$Measure_ID <- sprintf("%02d", seq_len(nrow(dat)))

# For multi-sector records, keep only the first sector
dat$Sector <- trimws(sub(";.*$", "", as.character(dat[["Adaptation Sector"]])))
dat$Outcome <- trimws(as.character(dat[["Outcome Category"]]))
dat$Score_num <- suppressWarnings(as.integer(trimws(as.character(dat[["Score"]]))))

if (anyNA(dat$Sector) || any(dat$Sector == "")) stop("Missing sector values.")
if (anyNA(dat$Outcome) || any(dat$Outcome == "")) stop("Missing outcome values.")
if (anyNA(dat$Score_num) || !all(dat$Score_num %in% c(-1L, 0L, 1L, 2L))) {
  stop("Score must be one of -1, 0, 1, 2.")
}

# Evidence category
ev <- tolower(trimws(as.character(dat[["Evidence Category"]])))
dat$Border_type <- ifelse(
  is.na(ev) | ev == "" | grepl("ex[ -]?ante", ev),
  "Ex-ante",
  "Implemented"
)

other <- !is.na(ev) & ev != "" &
  !grepl("ex[ -]?ante", ev) &
  !grepl("implemented", ev)

if (any(other)) {
  stop("Unexpected Evidence Category values: ",
       paste(unique(ev[other]), collapse = "; "))
}

# ==============================================================
# 2. Orders
# ==============================================================

preferred_sectors <- c(
  "Agriculture", "Ecosystem", "Water",
  "Livelihoods", "Infrastructure", "Tourism"
)

preferred_outcomes <- c(
  "Agricultural productivity",
  "Economic performance",
  "Food security",
  "Water and soil conservation",
  "Ecosystem functioning and biodiversity",
  "Climate and disaster risk reduction",
  "Adaptive capacity and livelihood resilience",
  "Social and institutional outcomes",
  "Thermal comfort and energy efficiency",
  "Tourism and recreation"
)

sectors <- c(
  intersect(preferred_sectors, unique(dat$Sector)),
  setdiff(unique(dat$Sector), preferred_sectors)
)

outcomes <- c(
  intersect(preferred_outcomes, unique(dat$Outcome)),
  setdiff(unique(dat$Outcome), preferred_outcomes)
)

short_labels <- c(
  "Agricultural productivity" = "Agricultural\nproductivity",
  "Economic performance" = "Economic\nperformance",
  "Food security" = "Food\nsecurity",
  "Water and soil conservation" = "Water & soil\nconservation",
  "Ecosystem functioning and biodiversity" = "Ecosystem &\nbiodiversity",
  "Climate and disaster risk reduction" = "Climate & disaster\nrisk reduction",
  "Adaptive capacity and livelihood resilience" = "Adaptive capacity &\nlivelihood resilience",
  "Social and institutional outcomes" = "Social & institutional\noutcomes",
  "Thermal comfort and energy efficiency" = "Thermal comfort &\nenergy efficiency",
  "Tourism and recreation" = "Tourism &\nrecreation"
)

column_labels <- ifelse(
  outcomes %in% names(short_labels),
  unname(short_labels[outcomes]),
  outcomes
)

# Agriculture at top
dat$x <- match(dat$Outcome, outcomes)
dat$y <- length(sectors) - match(dat$Sector, sectors) + 1L

# ==============================================================
# 3. Small square layout
# ==============================================================

key <- paste(dat$Sector, dat$Outcome, sep = " | ")
dat$cell_position <- ave(seq_len(nrow(dat)), key, FUN = function(z) seq_along(z))
dat$cell_n <- ave(rep(1L, nrow(dat)), key, FUN = length)

# ---- Enlarged small squares ----
TILES_PER_ROW <- 5L
TILE_SIZE <- 0.185
STEP_X <- 0.195
STEP_Y <- 0.205
LEFT_OFFSET <- -0.380
TOP_OFFSET <- 0.165

z <- dat$cell_position - 1L
dat$tile_x <- dat$x + LEFT_OFFSET + (z %% TILES_PER_ROW) * STEP_X
dat$tile_y <- dat$y + TOP_OFFSET - (z %/% TILES_PER_ROW) * STEP_Y

dat$xmin <- dat$tile_x - TILE_SIZE / 2
dat$xmax <- dat$tile_x + TILE_SIZE / 2
dat$ymin <- dat$tile_y - TILE_SIZE / 2
dat$ymax <- dat$tile_y + TILE_SIZE / 2

if (any(dat$xmin < dat$x - 0.5 | dat$xmax > dat$x + 0.5 |
        dat$ymin < dat$y - 0.5 | dat$ymax > dat$y + 0.5)) {
  stop("Small squares exceed parent cell. Reduce TILE_SIZE or spacing.")
}

# Background cells
bg <- expand.grid(x = seq_along(outcomes), y = seq_along(sectors))
bg$xmin <- bg$x - 0.5
bg$xmax <- bg$x + 0.5
bg$ymin <- bg$y - 0.5
bg$ymax <- bg$y + 0.5

# Count label per cell
counts <- aggregate(Measure_ID ~ x + y + Sector + Outcome, dat, length)
names(counts)[names(counts) == "Measure_ID"] <- "n"
counts$n_label <- paste0("n=", counts$n)
counts$label_x <- counts$x + 0.445
counts$label_y <- counts$y + 0.425

# ==============================================================
# 4. Score labels and colours
# ==============================================================

score_labels <- c(
  "Ineffective / adverse",
  "Inconclusive",
  "Effective with limitations",
  "Effective without major identified limitations"
)

score_map <- c(
  "-1" = "Ineffective / adverse",
  "0"  = "Inconclusive",
  "1"  = "Effective with limitations",
  "2"  = "Effective without major identified limitations"
)

dat$Score_label <- factor(
  unname(score_map[as.character(dat$Score_num)]),
  levels = score_labels
)

# ---- Match Fig. 2 colours ----
colors <- c(
  "Ineffective / adverse" = "#C9C9C9",
  "Inconclusive" = "#FFE08A",
  "Effective with limitations" = "#83C778",
  "Effective without major identified limitations" = "#006B43"
)

dat$Border_type <- factor(
  dat$Border_type,
  levels = c("Implemented", "Ex-ante")
)
dat$label_col <- ifelse(
  dat$Score_num %in% c(1, 2),
  "white",
  "black"
)
# ==============================================================
# 5. Plot
# ==============================================================

p <- ggplot() +
  # big cells
  geom_rect(
    data = bg,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = "white",
    colour = "#000000",
    size = 0.3
  ) +
  
  # small filled squares
  geom_rect(
    data = dat,
    aes(
      xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
      fill = Score_label, linetype = Border_type
    ),
    colour = ifelse(
      dat$Border_type == "Implemented",
      "#795548",
      "#4B5258"
    ),
    size = ifelse(
      dat$Border_type == "Implemented",
      0.55,
      0.46
    )
    ) +
  
  # measure ID inside each small square
  geom_text(
    data = dat,
    aes(
      x = tile_x,
      y = tile_y,
      label = Measure_ID,
      colour = label_col
    ),
    family = "Arial",
    size = 8 / ggplot2::.pt,
    fontface = "plain",
    show.legend = FALSE
  ) +
  scale_colour_identity() +
  
  # n labels
  geom_text(
    data = counts,
    aes(x = label_x, y = label_y, label = n_label),
    hjust = 1,
    vjust = 1,
    family = "Arial",
    size = 8 / ggplot2::.pt,
    colour = "#4D5962",
    fontface = "bold"
  ) +
  
  scale_fill_manual(
    values = colors,
    limits = score_labels,
    name = "Effectiveness classification",
    drop = FALSE
  ) +
  
  scale_linetype_manual(
    values = c(
      "Implemented" = "solid",
      "Ex-ante" = "22"
    ),
    name = "Evidence category",
    drop = FALSE
  ) +
  
  scale_x_continuous(
    breaks = seq_along(outcomes)- 0.5,
    labels = column_labels,
    position = "top",
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    breaks = seq_along(sectors),
    labels = rev(sectors),
    expand = c(0, 0)
  ) +
  
  coord_cartesian(
    xlim = c(0.5, length(outcomes) + 0.5),
    ylim = c(0.5, length(sectors) + 0.5),
    expand = FALSE,
    clip = "off"
  ) +
  
  guides(
    fill = guide_legend(
      order = 1,
      nrow = 1,
      byrow = TRUE,
      keywidth = grid::unit(0.32, "cm"),
      keyheight = grid::unit(0.28, "cm"),
      override.aes = list(linetype = "blank", colour = NA)
    ),
    linetype = guide_legend(
      order = 2,
      nrow = 1,
      byrow = TRUE,
      override.aes = list(
        fill = "white",
        colour = "#4B5258",
        size = 0.8
      )
    )
  ) +
  
  labs(
    x = "Outcome category",
    y = "Implementation sector",
    title = NULL,
    subtitle = NULL,
    caption = NULL
  ) +
  
  theme_minimal(base_family = "Arial") +
  theme(
    panel.grid = element_blank(),
    
    # axis titles
    axis.title.x.top = element_text(
      family = "Arial",
      size = 11,
      face = "bold",
      colour = "black",
      margin = margin(b = 2)
    ),
    axis.title.y = element_text(
      family = "Arial",
      size = 11,
      face = "bold",
      colour = "black",
      margin = margin(r = 4)
    ),
    
    # axis text
    axis.text.x = element_text(
      family = "Arial",
      size = 9,
      face = "plain",
      colour = "black",
      lineheight = 0.92,
      margin = margin(b = 4),
      angle = 30,
      hjust = 0,
      vjust = 0.5
    ),
    axis.text.y = element_text(
      family = "Arial",
      size = 9,
      face = "plain",
      colour = "black",
      margin = margin(r = 5)
    ),
    
    axis.ticks = element_blank(),
    
    legend.position = "none",
    legend.box = "vertical",
    legend.box.just = "left",
    legend.justification = "left",
    legend.title = element_text(
      family = "Arial",
      size = 10,
      face = "bold"
    ),
    legend.text = element_text(
      family = "Arial",
      size = 9
    ),
    legend.key.height = grid::unit(0.28, "cm"),
    legend.key.width  = grid::unit(0.32, "cm"),
    legend.spacing.x = grid::unit(0.08, "cm"),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
    legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0),
    legend.spacing.y = grid::unit(0.05, "cm"),
    
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    plot.caption = element_blank(),
    
    # ---- tighter outer margins ----
    plot.margin = margin(t = 2, r = 2, b = 2, l = 0),
    
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA)
  )

# ==============================================================
# 6. Precise page-left legend + study numbering note
# ==============================================================
# Draw the existing matrix in the upper 116 mm of a 210 x 130 mm page.
# The two manually drawn legend lines begin at x = 1 mm on the PAGE,
# independent of the matrix panel and ggplot's legend layout.

PAGE_W <- 210
PAGE_H <- 130
LEGEND_H <- 14

# Get text width in millimetres on the active graphics device.
text_width_mm <- function(label, fontsize = 9, fontface = "plain") {
  tg <- grid::textGrob(label, gp = grid::gpar(
    fontfamily = "Arial", fontsize = fontsize, fontface = fontface
  ))
  grid::convertWidth(grid::grobWidth(tg), "mm", valueOnly = TRUE)
}

draw_text_at <- function(label, x_mm, y_mm, fontsize, fontface = "plain") {
  grid::grid.text(
    label, x = grid::unit(x_mm, "mm"), y = grid::unit(y_mm, "mm"),
    just = c("left", "centre"),
    gp = grid::gpar(fontfamily = "Arial", fontsize = fontsize,
                    fontface = fontface, col = "black")
  )
  invisible(x_mm + text_width_mm(label, fontsize, fontface))
}

draw_page_left_legend <- function() {
  # First line: effectiveness classifications. All original wording retained.
  item_names <- score_labels
  item_fills <- unname(colors[score_labels])
  first_title <- "Effectiveness classification"
  x0 <- 1
  key_w <- 2.7
  gap_after_title <- 1.6
  gap_after_key <- 1.25
  gap_between_items <- 1.45

  # Automatically select a font size that FITS within the 210 mm page.
  # This avoids truncating the longest classification label.
  item_size <- 9
  title_size <- 9.2
  required_width <- function(item_size, title_size) {
    text_width_mm(first_title, title_size, "bold") + gap_after_title +
      length(item_names) * (key_w + gap_after_key) +
      sum(vapply(item_names, text_width_mm, numeric(1), fontsize = item_size)) +
      (length(item_names) - 1) * gap_between_items
  }
  while (required_width(item_size, title_size) > PAGE_W - x0 - 1 &&
         item_size > 6.6) {
    item_size <- item_size - 0.2
    title_size <- title_size - 0.12
  }

  y1 <- 10.0
  x <- draw_text_at(first_title, x0, y1, title_size, "bold") + gap_after_title
  for (i in seq_along(item_names)) {
    grid::grid.rect(
      x = grid::unit(x + key_w / 2, "mm"),
      y = grid::unit(y1, "mm"),
      width = grid::unit(key_w, "mm"),
      height = grid::unit(2.65, "mm"),
      gp = grid::gpar(fill = item_fills[i], col = NA)
    )
    x <- x + key_w + gap_after_key
    x <- draw_text_at(item_names[i], x, y1, item_size)
    if (i < length(item_names)) x <- x + gap_between_items
  }

  # Second line: evidence category + reference-number explanation.
  y2 <- 4.8
  second_title <- "Evidence category"
  second_size <- 9
  x <- draw_text_at(second_title, x0, y2, 9.2, "bold") + 1.6

  for (type in c("Implemented", "Ex-ante")) {
    grid::grid.rect(
      x = grid::unit(x + key_w / 2, "mm"),
      y = grid::unit(y2, "mm"),
      width = grid::unit(key_w, "mm"),
      height = grid::unit(2.65, "mm"),
      gp = grid::gpar(
        fill = "white",
        col = if (type == "Implemented") "#795548" else "#4B5258",
        lwd = if (type == "Implemented") 1.3 else 0.9,
        lty = if (type == "Implemented") "solid" else "22"
      )
    )
    x <- x + key_w + gap_after_key
    x <- draw_text_at(type, x, y2, second_size) + 2.2
  }

  # Note: IDs correspond to 01-84 numbered records in this dataset.
  note <- "Numbers in squares indicate reference IDs."
  note_size <- 8.4
  while (x + text_width_mm(note, note_size) > PAGE_W - 1 && note_size > 6.6) {
    note_size <- note_size - 0.2
  }
  draw_text_at(note, x, y2, note_size)
}

render_page <- function() {
  grid::grid.newpage()
  # Main plot remains identical; only the native legend is suppressed.
  grid::pushViewport(grid::viewport(
    x = grid::unit(0, "mm"), y = grid::unit(LEGEND_H, "mm"),
    width = grid::unit(PAGE_W, "mm"),
    height = grid::unit(PAGE_H - LEGEND_H, "mm"),
    just = c("left", "bottom")
  ))
  print(p, newpage = FALSE)
  grid::popViewport()
  draw_page_left_legend()
}

pdf_file <- file.path(output_dir, "Fig3.pdf")
png_file <- file.path(output_dir, "Fig3.png")

grDevices::cairo_pdf(pdf_file, width = PAGE_W / 25.4,
                     height = PAGE_H / 25.4, family = "Arial", bg = "white")
render_page()
grDevices::dev.off()

grDevices::png(png_file, width = PAGE_W, height = PAGE_H, units = "mm",
                res = 600, bg = "white", type = "cairo")
render_page()
grDevices::dev.off()

print(p)  # RStudio preview: matrix without the separately drawn page legend
cat("Saved:\n", pdf_file, "\n", png_file, "\n")


# ============================================================
# 7. Export outcome category statistics to Excel
# ============================================================

library(dplyr)
library(tidyr)
library(openxlsx)

# Score 1 or 2 = positive outcome
# Each row represents one intervention assessment

outcome_stats <- dat %>%
  mutate(
    Positive = Score_num %in% c(1, 2),
    Evidence = as.character(Border_type)
  ) %>%
  group_by(Outcome, Evidence) %>%
  summarise(
    n = n(),
    positive_n = sum(Positive),
    positive_pct = 100 * positive_n / n,
    .groups = "drop"
  ) %>%
  complete(
    Outcome = outcomes,
    Evidence = c("Ex-ante", "Implemented"),
    fill = list(n = 0, positive_n = 0)
  ) %>%
  mutate(
    positive_label = ifelse(
      n > 0,
      sprintf("%d, %.1f%%", positive_n, positive_pct),
      "0, NA"
    )
  ) %>%
  select(Outcome, Evidence, n, positive_label) %>%
  pivot_wider(
    names_from = Evidence,
    values_from = c(n, positive_label),
    names_glue = "{Evidence}_{.value}"
  ) %>%
  transmute(
    `Adaptation outcome category` = Outcome,
    `Ex-ante (n)` = `Ex-ante_n`,
    `Ex-ante positive (n, %)` = `Ex-ante_positive_label`,
    `Implemented (n)` = Implemented_n,
    `Implemented positive (n, %)` = Implemented_positive_label
  )

# Export
output_excel <- file.path(output_dir, "Fig3.xlsx")

openxlsx::write.xlsx(
  outcome_stats,
  file = output_excel,
  overwrite = TRUE
)

print(outcome_stats)
cat("Saved:", output_excel, "\n")
