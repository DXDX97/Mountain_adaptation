library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(grid)

input_file <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
sheet_name <- "Fig4b"
output_png <- "E:/Mountain_adaptation/Publication/Figure_prepare/Fig4b.png"
output_pdf <- "E:/Mountain_adaptation/Publication/Figure_prepare/Fig4b.pdf"
include_other <- TRUE
font_family <- "Arial"

# Keep stacking order independent from legend order.
stack_order <- c("2", "1", "0", "-1", "Mixed evidence")
legend_order <- c("2", "0", "1", "-1", "Mixed evidence")
score_colors <- c(
  "2" = "#006B45", "1" = "#83C77C", "0" = "#FFE08A",
  "-1" = "#BDBDBD", "Mixed evidence" = "#A99BCB"
)
legend_labels <- c(
  "2" = "Effective without major limitations",
  "0" = "Inconclusive",
  "1" = "Effective with limitations",
  "-1" = "Ineffective / adverse",
  "Mixed evidence" = "Mixed evidence"
)

# -------- Read and validate --------
raw <- read_excel(input_file, sheet = sheet_name) %>% select(1:7)
names(raw) <- c("Item", "-1", "0", "1", "2", "Mixed evidence", "Total")
raw <- raw %>% mutate(Item = trimws(as.character(Item))) %>%
  filter(!is.na(Item), Item != "")
score_cols <- c("-1", "0", "1", "2", "Mixed evidence")
for (nm in c(score_cols, "Total")) {
  raw[[nm]] <- suppressWarnings(as.numeric(raw[[nm]]))
}
raw$is_domain <- apply(is.na(raw[, score_cols, drop=FALSE]), 1, all)
raw$Domain <- ifelse(raw$is_domain, raw$Item, NA_character_)
raw$Domain <- tidyr::fill(raw, Domain, .direction = "down")$Domain
if (any(is.na(raw$Domain))) stop("A heading row is required before the indicators.")

items <- raw %>% filter(!is_domain) %>%
  mutate(across(all_of(score_cols), ~tidyr::replace_na(.x, 0)))
items$computed_total <- rowSums(items[, score_cols, drop=FALSE])
items$Total <- ifelse(is.na(items$Total), items$computed_total, items$Total)
if (any(abs(items$Total - items$computed_total) > 1e-8)) {
  stop("At least one Total does not equal the sum of the five score counts.")
}
if (!include_other) items <- items %>% filter(tolower(Item) != "other")

# -------- Construct vertical spacing explicitly --------
draw_rows <- raw %>%
  filter(is_domain | include_other | tolower(Item) != "other")
# More space between topics and comfortable spacing between bars.
steps <- ifelse(draw_rows$is_domain, 2.20, 1.32)
# Reserve vertical space for labels that take two lines.
# A row's step is the distance from the row above it.
wrap_idx <- which(grepl("climate risk management", draw_rows$Item, ignore.case=TRUE))
for (i in wrap_idx) {
  steps[i] <- max(steps[i], 2.35)
  if (i < length(steps)) steps[i+1] <- max(steps[i+1], 2.35)
}
positions <- cumsum(steps)
draw_rows$y <- max(positions) - positions + 1

items <- items %>% left_join(
  draw_rows %>% filter(!is_domain) %>% select(Domain, Item, y),
  by = c("Domain", "Item")
)
headings <- draw_rows %>% filter(is_domain)

# Display-only labels: original Excel values remain unchanged.
items$display_label <- sub("^([a-z])\\)", "(\\1)", items$Item)
last_row <- grepl("climate risk management", items$display_label, ignore.case=TRUE)
items$display_label[last_row] <- "(c) Social protection\nwith climate risk management"
# Wrap the longer labels rather than allow them to fall outside the 105-mm page.
knowledge_row <- grepl("Knowledge and R&D support", items$display_label, fixed=TRUE)
items$display_label[knowledge_row] <- "(b) Knowledge & R&D support"
headings$display_label <- headings$Item
# Infrastructure remains on one line (no newline).
headings$display_label <- sub("(?i)^Infrastructure and settlements$",
                              "Infrastructure & settlements",
                              headings$display_label, perl=TRUE)

# -------- Calculate stacked rectangles (independent of legend order) --------
segments <- items %>% select(Domain, Item, y, all_of(score_cols)) %>%
  pivot_longer(cols = all_of(score_cols), names_to="score", values_to="n") %>%
  mutate(score = factor(score, levels=stack_order)) %>%
  arrange(desc(y), score) %>%
  group_by(Domain, Item, y) %>%
  mutate(xmax=cumsum(n), xmin=xmax-n, xmid=(xmin+xmax)/2) %>%
  ungroup() %>% filter(n > 0) %>%
  mutate(segment_color=unname(score_colors[as.character(score)]),
         number_color=ifelse(as.character(score) %in% c("1", "2"), "white", "black"))

# -------- Main plot (legend drawn separately, at fixed mm positions) --------
max_total <- max(items$Total, 1)
max_x <- ceiling((max_total + 2.2) / 5) * 5
pt_to_gg <- function(pt) pt / ggplot2::.pt

p <- ggplot() +
  geom_rect(data=segments,
    aes(xmin=xmin, xmax=xmax, ymin=y-0.34, ymax=y+0.34, fill=segment_color),
    color="black", size=0.22) +
  scale_fill_identity() +
  geom_text(data=segments,
    aes(x=xmid, y=y, label=n, color=number_color),
    size=pt_to_gg(8), family=font_family, fontface="plain",
    show.legend=FALSE) +
  scale_color_identity() +
  geom_text(data=items,
    aes(x=-0.35, y=y, label=display_label),
    hjust=1, lineheight=0.94, size=pt_to_gg(9), family=font_family) +
  geom_text(data=headings,
    aes(x=-0.35, y=y, label=display_label),
    hjust=1, size=pt_to_gg(8.5), fontface="bold",
    family=font_family, color="#125776") +
  geom_text(data=items %>% filter(Total > 0),
    aes(x=Total+0.42, y=y, label=Total),
    hjust=0, size=pt_to_gg(8.5), fontface="bold", family=font_family) +
  geom_segment(x=0, xend=0,
    y=min(draw_rows$y)-0.50, yend=max(draw_rows$y)+0.48,
    size=0.32, color="black") +
  scale_x_continuous(breaks=seq(0, max_x, by=5),
                     expand=expansion(mult=0, add=0)) +
  scale_y_continuous(breaks=NULL, expand=expansion(mult=0)) +
  coord_cartesian(xlim=c(0,max_x),
                  ylim=c(min(draw_rows$y)-0.55,max(draw_rows$y)+0.55),
                  clip="off") +
  labs(x="Outcome indicators (n=150)", y=NULL) +
  theme_classic(base_family=font_family, base_size=9) +
  theme(
    axis.title.x=element_text(size=11, margin=margin(t=3), color="black"),
    axis.text.x=element_text(size=9, color="black"),
    axis.ticks.x=element_line(color="black", size=0.28),
    axis.line.x=element_line(color="black", size=0.28),
    axis.line.y=element_line(color="black", size=0.28),
    axis.text.y=element_blank(), axis.ticks.y=element_blank(),
    panel.grid=element_blank(),
    legend.position="none",
    # Sufficient space for the labels, without huge wasted right margin.
    plot.margin=margin(t=1, r=3, b=1, l=44, unit="mm")
  )

# -------- Draw a stable two-column legend ABOVE the plot --------
# Unlike a ggplot theme legend, this cannot expand the plot margins,
# stretch legend keys or clip the second column.
draw_legend_item <- function(x_mm, y_from_top_mm, code) {
  yy <- 120 - y_from_top_mm
  grid::grid.rect(
    x=unit(x_mm+2, "mm"), y=unit(yy, "mm"),
    width=unit(4.0,"mm"), height=unit(3.0,"mm"),
    gp=gpar(fill=unname(score_colors[code]), col="black", lwd=0.35)
  )
  grid::grid.text(
    label=unname(legend_labels[code]),
    x=unit(x_mm+5.1,"mm"), y=unit(yy,"mm"), just="left",
    gp=gpar(fontfamily=font_family, fontsize=9, col="black")
  )
}

draw_figure <- function() {
  grid::grid.newpage()
  grid::grid.rect(gp=gpar(col=NA, fill="white"))
  # Two columns: (dark green, yellow), (light green, grey), (purple, blank).
  draw_legend_item(3, 5.3, "2")
  draw_legend_item(66, 5.3, "0")
  draw_legend_item(3, 9.0, "1")
  draw_legend_item(66, 9.0, "-1")
  draw_legend_item(3, 12.7, "Mixed evidence")
  # Main plot occupies 106 mm, leaving a compact 14-mm band for the legend.
  print(p, newpage=FALSE,
        vp=grid::viewport(x=unit(0,"mm"), y=unit(0,"mm"),
                          width=unit(105,"mm"), height=unit(106,"mm"),
                          just=c("left","bottom")))
}

# -------- Export --------
dir.create(dirname(output_png), recursive=TRUE, showWarnings=FALSE)
dir.create(dirname(output_pdf), recursive=TRUE, showWarnings=FALSE)

gg_width_in <- 105/25.4
gg_height_in <- 120/25.4
png(output_png, width=105, height=120, units="mm", res=600,
    type="cairo", bg="white")
draw_figure()
dev.off()

cairo_pdf(output_pdf, width=gg_width_in, height=gg_height_in, bg="white")
draw_figure()
dev.off()

cat("Saved PNG: ", output_png, "\nSaved PDF: ", output_pdf, "\n", sep="")
cat("Outcome indicator counts (all included rows): ", sum(items$Total), "\n", sep="")
cat("Number of GGA subindicator rows: ", nrow(items), "\n", sep="")
print(colSums(items[,score_cols,drop=FALSE]))
