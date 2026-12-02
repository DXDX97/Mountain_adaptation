library(grid)

# ============================================================
# Figure 2c: Examples of effective interventions with limitations
# Automatically wrapped text; 80 x 110 mm
# ============================================================

output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
output_png <- file.path(output_dir, "Fig2c.png")
output_pdf <- file.path(output_dir, "Fig2c.pdf")

PAGE_W <- 80
PAGE_H <- 110
MARGIN <- 0.6
TABLE_X <- MARGIN
TABLE_Y <- MARGIN
TABLE_W <- PAGE_W - 2 * MARGIN
TABLE_H <- PAGE_H - 2 * MARGIN
HEADER_H <- 10
ROW_H <- (TABLE_H - HEADER_H) / 5
COL1_W <- 27
COL2_W <- TABLE_W - COL1_W
PAD_X <- 1.4

HEADER_FILL <- "#F0F0F0"
BODY_FILL <- "#FFFFFF"
BORDER_COL <- "#000000"
TEXT_COL <- "#111111"
BORDER_LWD <- 0.3

HEADER_SIZE <- 9
INTERVENTION_SIZE <- 9
LIMITATION_SIZE <- 9
DETAIL_SIZE <- 9
LINE_HEIGHT <- 1.08

interventions <- c(
  "Afforestation",
  "Water management plans",
  "Farm-based practices",
  "Transplanting",
  "Livestock diversification"
)

limitation_types <- c(
  "Trade-offs or mixed outcomes:",
  "Model or scenario dependence:",
  "Limited causal attribution:",
  "Context dependence:",
  "Reliance on proxy indicators:"
)

examples <- c(
  "Reduced runoff and sediment, but soil-water content did not improve.",
  "Projected benefits declined to 1% under a long-term pessimistic scenario.",
  "Vegetable quantity and quality improved, but causality was not established.",
  "Transplant survival was 74.1% with herbivore exclusion, versus 8.9% without.",
  "More livestock suggested potential benefits, but herd size was an indirect measure."
)

# Measure width on the active device and wrap using actual Arial metrics.
wrap_to_mm <- function(text, max_mm, size = 9, face = "plain") {
  words <- strsplit(trimws(text), "[[:space:]]+")[[1]]
  if (!length(words)) return("")
  measure_mm <- function(s) {
    g <- textGrob(s, gp = gpar(fontfamily = "Arial",
                               fontsize = size, fontface = face))
    convertWidth(grobWidth(g), "mm", valueOnly = TRUE)
  }
  lines <- character()
  current <- ""
  for (word in words) {
    candidate <- if (nzchar(current)) paste(current, word) else word
    if (nzchar(current) && measure_mm(candidate) > max_mm) {
      lines <- c(lines, current)
      current <- word
    } else {
      current <- candidate
    }
  }
  paste(c(lines, current), collapse = "\n")
}

line_count <- function(x) length(strsplit(x, "\n", fixed = TRUE)[[1]])

# Draw text centred vertically in each cell; prefix is in bold.
draw_row_text <- function(name, limitation, example, row_center) {
  left_max <- COL1_W - 2 * PAD_X
  right_max <- COL2_W - 2 * PAD_X

  left_wrapped <- wrap_to_mm(name, left_max, INTERVENTION_SIZE, "bold")
  type_wrapped <- wrap_to_mm(limitation, right_max, LIMITATION_SIZE, "bold")
  example_wrapped <- wrap_to_mm(example, right_max, DETAIL_SIZE, "plain")

  # Use 1.15x font size as the effective line spacing in mm.
  # 1 point = 25.4/72 mm.
  line_mm <- DETAIL_SIZE * 25.4 / 72 * LINE_HEIGHT
  n_total <- line_count(type_wrapped) + line_count(example_wrapped)
  text_h <- n_total * line_mm
  if (text_h > ROW_H - 2) {
    warning("Text may be too tall for this cell: ", name)
  }

  grid.text(
    left_wrapped,
    x = unit(TABLE_X + PAD_X, "mm"),
    y = unit(row_center, "mm"),
    just = c("left", "centre"),
    gp = gpar(fontfamily = "Arial", fontsize = INTERVENTION_SIZE,
              fontface = "bold", lineheight = LINE_HEIGHT, col = TEXT_COL)
  )

  top_y <- row_center + text_h / 2
  grid.text(
    type_wrapped,
    x = unit(TABLE_X + COL1_W + PAD_X, "mm"),
    y = unit(top_y, "mm"),
    just = c("left", "top"),
    gp = gpar(fontfamily = "Arial", fontsize = LIMITATION_SIZE,
              fontface = "bold", lineheight = LINE_HEIGHT, col = TEXT_COL)
  )
  grid.text(
    example_wrapped,
    x = unit(TABLE_X + COL1_W + PAD_X, "mm"),
    y = unit(top_y - line_count(type_wrapped) * line_mm, "mm"),
    just = c("left", "top"),
    gp = gpar(fontfamily = "Arial", fontsize = DETAIL_SIZE,
              fontface = "plain", lineheight = LINE_HEIGHT, col = TEXT_COL)
  )
}

draw_line <- function(x0, y0, x1, y1) {
  grid.lines(
    x = unit(c(x0, x1), "mm"), y = unit(c(y0, y1), "mm"),
    gp = gpar(col = BORDER_COL, lwd = BORDER_LWD, lineend = "butt")
  )
}

render_table <- function() {
  grid.newpage()
  grid.rect(gp = gpar(fill = "white", col = NA))

  top <- TABLE_Y + TABLE_H
  bottom <- TABLE_Y
  header_bottom <- top - HEADER_H

  grid.rect(
    x = unit(TABLE_X, "mm"), y = unit(header_bottom, "mm"),
    width = unit(TABLE_W, "mm"), height = unit(HEADER_H, "mm"),
    just = c("left", "bottom"),
    gp = gpar(fill = HEADER_FILL, col = NA)
  )

  grid.text("Intervention",
    x = unit(TABLE_X + PAD_X, "mm"),
    y = unit(header_bottom + HEADER_H / 2, "mm"),
    just = c("left", "centre"),
    gp = gpar(fontfamily = "Arial", fontsize = HEADER_SIZE,
              fontface = "bold", col = TEXT_COL)
  )

  grid.text("Effectiveness and\nlimitations",
    x = unit(TABLE_X + COL1_W + PAD_X, "mm"),
    y = unit(header_bottom + HEADER_H / 2, "mm"),
    just = c("left", "centre"),
    gp = gpar(fontfamily = "Arial", fontsize = HEADER_SIZE,
              fontface = "bold", lineheight = LINE_HEIGHT, col = TEXT_COL)
  )

  for (i in seq_along(interventions)) {
    row_top <- header_bottom - (i - 1) * ROW_H
    row_bottom <- row_top - ROW_H
    draw_row_text(interventions[i], limitation_types[i], examples[i],
                  (row_top + row_bottom) / 2)
  }

  # Lines drawn once, so every border has the same weight.
  draw_line(TABLE_X, bottom, TABLE_X, top)
  draw_line(TABLE_X + COL1_W, bottom, TABLE_X + COL1_W, top)
  draw_line(TABLE_X + TABLE_W, bottom, TABLE_X + TABLE_W, top)
  draw_line(TABLE_X, top, TABLE_X + TABLE_W, top)
  draw_line(TABLE_X, header_bottom, TABLE_X + TABLE_W, header_bottom)
  for (i in seq_len(5)) {
    y <- header_bottom - i * ROW_H
    draw_line(TABLE_X, y, TABLE_X + TABLE_W, y)
  }
}

png(output_png, width = PAGE_W, height = PAGE_H, units = "mm",
    res = 600, bg = "white", type = "cairo")
render_table()
dev.off()

cairo_pdf(output_pdf, width = PAGE_W / 25.4, height = PAGE_H / 25.4,
          family = "Arial", bg = "white")
render_table()
dev.off()

cat("Saved:\n", output_png, "\n", output_pdf, "\n")
