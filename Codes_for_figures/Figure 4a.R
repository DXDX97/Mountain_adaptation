# ============================================================================
# Bidirectional correspondence between local outcome and GGA indicators
# Exact output size: 100 x 120 mm.
# Arial; title 11 pt; bar labels 8 pt; all other text 9 pt.
# Source: GGA_bidirectional_R_input.xlsx / Plot_data
# Domain bars: LENGTH = ACTUAL COUNTS (separate fixed scale for GGA and Local).
# Total bars: 100%-width bars with PERCENT LABELS.
# GGA grows LEFT -> RIGHT; Local grows RIGHT -> LEFT.
# Compatible with older R: uses readxl and base grid only (no ggplot2).
#
# Layout expanded vertically with thicker bars and wider row spacing.
# ============================================================================

# 1) File path ---------------------------------------------------------------
input_file <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
output_dir <- "E:/Mountain_adaptation/Publication/Figure_prepare"
if (!requireNamespace("readxl", quietly = TRUE)) {
  install.packages("readxl", repos = "https://cloud.r-project.org")
}
library(grid)
if (!file.exists(input_file)) stop("Excel file not found: ", input_file)

d <- as.data.frame(readxl::read_excel(input_file, sheet = "Fig4a"),
                   check.names = FALSE)
needed <- c("GGA_domain", "GGA_total", "GGA_supported", "GGA_not_supported",
            "Local_matched_records", "Local_unmatched_records", "Local_total_records")
if (!all(needed %in% names(d))) stop("Missing columns: ",
                                    paste(setdiff(needed, names(d)), collapse = ", "))
for (nm in needed[-1]) d[[nm]] <- as.numeric(d[[nm]])
if (anyNA(d[needed[-1]])) stop("Missing or non-numeric counts in Plot_data.")
if (any(d$GGA_supported + d$GGA_not_supported != d$GGA_total) ||
    any(d$Local_matched_records + d$Local_unmatched_records != d$Local_total_records)) {
  stop("Matched and unmatched counts do not add up to totals.")
}
idx_total <- which(tolower(trimws(d$GGA_domain)) == "total")
if (length(idx_total) != 1) stop("Plot_data must include exactly one Total row.")
total <- d[idx_total, , drop = FALSE]
rows <- d[-idx_total, , drop = FALSE]
for (nm in needed[-1]) {
  if (sum(rows[[nm]]) != total[[nm]][1]) stop("Incorrect Total: ", nm)
}
if (nrow(rows) != 7) stop("This 100x120 mm layout is designed for seven domains.")

# 2) Appearance --------------------------------------------------------------
W <- 100; H <- 120       # millimetres
FONT <- "Arial"
TITLE_PT <- 11
TEXT_PT <- 9
BAR_LABEL_PT <- 8
BLUE_DARK <- "#075080"
BLUE_LIGHT <- "#B9D4EB"
GREEN_DARK <- "#4D9128"
GREEN_LIGHT <- "#CFE5B0"
INK <- "#202020"
GRID <- "#C7CDD0"

# Every x/y and every rectangle dimension below is in millimetres.
# GGA bars: x=37..63 (fixed LEFT edge).
# Local bars: x=64.5..90.5 (fixed RIGHT edge).
X_LABEL <- 1.5
X_GGA_COUNT <- 34.3
GGA_LEFT <- 37.0
GGA_RIGHT <- 63.0
LOCAL_LEFT <- 64.5
LOCAL_RIGHT <- 90.5
X_LOCAL_COUNT <- 97.0
GGA_WIDTH <- GGA_RIGHT - GGA_LEFT
LOCAL_WIDTH <- LOCAL_RIGHT - LOCAL_LEFT
GGA_MAX <- max(rows$GGA_total)
LOCAL_MAX <- max(rows$Local_total_records)
BAR_H <- 3.3

# Expanded vertical spacing for the 120-mm canvas.
ROW_Y <- c(78.0, 69.4, 60.8, 52.2, 43.6, 35.0, 26.4)
TOTAL_Y <- 10.5

pretty_domain <- function(x) {
  x <- sub("^9[a-z]\\s+", "", trimws(x))
  x <- gsub("Food & Agriculture", "Food and agriculture", x, fixed = TRUE)
  x <- gsub("Infrastructure & Settlements", "Infrastructure and\nsettlements", x, fixed = TRUE)
  x <- gsub("Poverty & Livelihoods", "Poverty and\nlivelihoods", x, fixed = TRUE)
  x <- gsub("Cultural Heritage", "Cultural heritage", x, fixed = TRUE)
  x
}

# Helpers for absolute physical positioning.
mm <- function(v) unit(v, "mm")
txt <- function(label, x, y, hjust = 0, size = TEXT_PT, col = INK,
                fontface = "plain", lineheight = 0.92) {
  grid.text(label, x = mm(x), y = mm(y), default.units = "mm",
            just = c(hjust, 0.5), gp = gpar(fontfamily = FONT,
            fontsize = size, col = col, fontface = fontface,
            lineheight = lineheight))
}
box <- function(xmin, xmax, y, height, fill,
                border = "black", lwd = 0.45) {
  if (xmax <= xmin) return(invisible(NULL))
  grid.rect(
    x = mm((xmin + xmax)/2),
    y = mm(y),
    width = mm(xmax - xmin),
    height = mm(height),
    gp = gpar(
      fill = fill,
      col = border,
      lwd = lwd
    )
  )
}

# Bar labels stay centred INSIDE their relevant segments (8 pt Arial).
seg_label <- function(n, xmin, xmax, y, col = INK, percent = FALSE) {
  if (n <= 0 || xmax <= xmin) return(invisible(NULL))
  lab <- if (percent) sprintf("%.1f%%", n) else as.character(n)
  txt(lab, (xmin + xmax) / 2, y, hjust = 0.5,
      size = BAR_LABEL_PT, col = col)
}

# Domain bars: left-to-right (GGA) and right-to-left (Local).
plot_domain <- function(i) {
  r <- rows[i, , drop = FALSE]
  y <- ROW_Y[i]
  yg <- y + 1.6
  yl <- y - 1.6
  txt(pretty_domain(as.character(r$GGA_domain)), X_LABEL, y, lineheight = 0.88)

  # GGA: dark supported on the LEFT, light unsupported to its RIGHT.
  gtotal <- r$GGA_total
  g1 <- GGA_WIDTH * r$GGA_supported / GGA_MAX
  g2 <- GGA_WIDTH * r$GGA_not_supported / GGA_MAX
  gx <- GGA_LEFT
  box(gx, gx+g1, yg, BAR_H, BLUE_DARK)
  box(gx+g1, gx+g1+g2, yg, BAR_H, BLUE_LIGHT)
  seg_label(r$GGA_supported, gx, gx+g1, yg, "white")
  seg_label(r$GGA_not_supported, gx+g1, gx+g1+g2, yg, INK)
  txt(as.character(gtotal), X_GGA_COUNT, yg, hjust=1, col=BLUE_DARK)

  # Local: dark matched starts at RIGHT; light unmatched extends LEFT.
  ltotal <- r$Local_total_records
  l1 <- LOCAL_WIDTH * r$Local_matched_records / LOCAL_MAX
  l2 <- LOCAL_WIDTH * r$Local_unmatched_records / LOCAL_MAX
  lx <- LOCAL_RIGHT
  box(lx-l1, lx, yl, BAR_H, GREEN_DARK)
  box(lx-l1-l2, lx-l1, yl, BAR_H, GREEN_LIGHT)
  seg_label(r$Local_matched_records, lx-l1, lx, yl, "white")
  seg_label(r$Local_unmatched_records, lx-l1-l2, lx-l1, yl, INK)
  txt(as.character(ltotal), X_LOCAL_COUNT, yl, hjust=1, col=GREEN_DARK)
}

# Total row: 100% stacked bars with matching percentages printed inside.
plot_total <- function() {
  txt("Total", X_LABEL, TOTAL_Y, fontface="bold")
  yg <- TOTAL_Y+1.6; yl <- TOTAL_Y-1.6
  a <- total$GGA_supported/total$GGA_total
  b <- total$Local_matched_records/total$Local_total_records
  mid_g <- GGA_LEFT+GGA_WIDTH*a
  box(GGA_LEFT, mid_g, yg, BAR_H, BLUE_DARK)
  box(mid_g, GGA_RIGHT, yg, BAR_H, BLUE_LIGHT)
  seg_label(100*a, GGA_LEFT, mid_g, yg, "white", percent=TRUE)
  seg_label(100*(1-a), mid_g, GGA_RIGHT, yg, INK, percent=TRUE)
  mid_l <- LOCAL_RIGHT-LOCAL_WIDTH*b
  box(mid_l, LOCAL_RIGHT, yl, BAR_H, GREEN_DARK)
  box(LOCAL_LEFT, mid_l, yl, BAR_H, GREEN_LIGHT)
  seg_label(100*b, mid_l, LOCAL_RIGHT, yl, "white", percent=TRUE)
  seg_label(100*(1-b), LOCAL_LEFT, mid_l, yl, INK, percent=TRUE)
  txt(as.character(total$GGA_total), X_GGA_COUNT, yg, hjust=1, col=BLUE_DARK)
  txt(as.character(total$Local_total_records), X_LOCAL_COUNT, yl, hjust=1, col=GREEN_DARK)
}

# 3) Draw entire figure -------------------------------------------------------
draw_figure <- function() {
  grid.newpage()
  pushViewport(viewport(width=mm(W), height=mm(H), just=c("left", "bottom"),
                        x=unit(0,"npc"), y=unit(0,"npc")))

  # Title: 11 pt Arial.
  txt("Bidirectional correspondence between", 6.5, 115.7,
      size=TITLE_PT, fontface="bold")
  txt("local outcome indicators and GGA indicators", 6.5, 111.3,
      size=TITLE_PT, fontface="bold")

  # Legend: four lines, 9 pt Arial, aligned to the page left.
  legend_lines <- list(
    list(y=104.8, colour=BLUE_DARK,
         label="GGA indicators with supporting local evidence"),
    list(y=100.9, colour=BLUE_LIGHT,
         label="GGA indicators without corresponding local evidence"),
    list(y=97.0, colour=GREEN_DARK,
         label="Local indicators matched to at least one GGA indicator"),
    list(y=93.1, colour=GREEN_LIGHT,
         label="Local indicators not matched to any GGA indicator")
  )
  for (e in legend_lines) {
    box(1.5, 4.7, e$y, 1.7, e$colour)
    txt(e$label, 6.5, e$y)
  }

  txt("GGA indicators", X_GGA_COUNT, 84.8, hjust=1, col=BLUE_DARK)
  txt("Local records", X_LOCAL_COUNT, 84.8, hjust=1, col=GREEN_DARK)

  for (i in seq_len(nrow(rows))) plot_domain(i)

  grid.lines(x=mm(c(1.5, 98.5)), y=mm(c(17.4, 17.4)),
             gp=gpar(col=GRID, lwd=0.65))
  plot_total()
  # Keep note at the 5-mm baseline.
  txt("Domain bars: counts; Total bars: percentages.", 1.5, 5.0)
  popViewport()
}

# 4) Export ------------------------------------------------------------------
pdf_file <- file.path(output_dir, "Fig4a.pdf")
png_file <- file.path(output_dir, "Fig4a.png")

if (capabilities("cairo")) {
  grDevices::cairo_pdf(pdf_file, width=W/25.4, height=H/25.4,
                       family=FONT, bg="white")
} else {
  grDevices::pdf(pdf_file, width=W/25.4, height=H/25.4,
                 family="Helvetica", bg="white", useDingbats=FALSE)
}
draw_figure()
grDevices::dev.off()

if (capabilities("cairo")) {
  grDevices::png(png_file, width=W, height=H, units="mm", res=600,
                 type="cairo", bg="white")
} else {
  grDevices::png(png_file, width=W, height=H, units="mm", res=600,
                 bg="white")
}
draw_figure()
grDevices::dev.off()

# Display in RStudio as well.
draw_figure()
cat("Saved:\n", pdf_file, "\n", png_file, "\n")
