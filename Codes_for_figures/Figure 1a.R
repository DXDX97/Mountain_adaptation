# 0. Libraries ---------------------------------------------------
required <- c("sf", "ggplot2", "readxl", "rnaturalearth")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install these packages first: ", paste(missing, collapse = ", "))
}
library(sf)
library(ggplot2)

# 1. Fixed paths -------------------------------------------------
excel_path <- "E:/Mountain_adaptation/Publication/Figure_data.xlsx"
shp_path   <- "F:/GMBA_Inventory_v2.0_standard/GMBA_Inventory_v2.0_standard.shp"
out_dir    <- "E:/Mountain_adaptation/Publication/Figure_prepare"
stopifnot(file.exists(excel_path), file.exists(shp_path))
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
png_path <- file.path(out_dir, "Fig1a.png")
pdf_path <- file.path(out_dir, "Fig1a.pdf")
audit_path <- file.path(out_dir, "Fig1a.csv")


# 2. Read Country_Region and Mountain from sheet Fig1a --------
stopifnot("Fig1a&1b" %in% readxl::excel_sheets(excel_path))

dat <- readxl::read_excel(
  excel_path,
  sheet = "Fig1a&1b",
  col_names = TRUE
)

# Check required columns
required_cols <- c("Country_Region", "Mountain")
missing_cols <- setdiff(required_cols, names(dat))

if (length(missing_cols) > 0) {
  stop("Missing columns: ", paste(missing_cols, collapse = ", "))
}

# Read columns by name
records <- data.frame(
  Country = trimws(as.character(dat[["Country_Region"]])),
  Mountain = trimws(as.character(dat[["Mountain"]])),
  stringsAsFactors = FALSE
)

# South Korea has Mountain = NA in the original Mountain sheet, but the
# source study location is Umyeonsan Mountain, Seoul. Restore this ONE row
# solely for the evidence-location map. 
kor_row <- !is.na(records$Country) &
  tolower(records$Country) %in% c("south korea", "republic of korea") &
  (is.na(records$Mountain) | tolower(records$Mountain) %in% c("na", "n/a", ""))
if (sum(kor_row) > 1L) {
  stop("More than one South Korea row has a missing mountain; review data before assigning Umyeonsan.")
}
if (any(kor_row)) {
  records$Mountain[kor_row] <- "Umyeonsan Mountain"
  cat("Restored South Korea study as Umyeonsan Mountain (map only).\n")
}
bad <- is.na(records$Mountain) | !nzchar(records$Mountain) |
  tolower(records$Mountain) %in% c("na", "n/a", "no", "unclear", "not reported")
valid <- records[!bad, , drop = FALSE]
counts <- aggregate(rep(1L, nrow(valid)), list(Mountain = valid$Mountain), sum)
names(counts)[2] <- "Count"
counts <- counts[order(-counts$Count, counts$Mountain), , drop = FALSE]
cat("\n=== INPUT (Mountain sheet, A = country, B = mountain) ===\n")
cat("Total records:", nrow(records), "\n")
cat("Records with valid mountain:", nrow(valid), "\n")
cat("Unique mountain names:", nrow(counts), "\n")
if (!nrow(counts)) stop("No valid mountain names in column B.")

# 3. Geometries --------------------------------------------------
gmba <- sf::st_read(shp_path, quiet = TRUE)
if (!"MapName" %in% names(gmba)) stop("GMBA shapefile lacks MapName")
if (is.na(sf::st_crs(gmba))) stop("GMBA has no CRS")
gmba$MapName <- trimws(as.character(gmba$MapName))
gmba <- sf::st_transform(gmba, 4326)
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
world <- sf::st_transform(world, 4326)
if (!"admin" %in% names(world)) stop("Natural Earth country field 'admin' not found")

# Equal-area coordinates for spatial intersection / representative points.
# Only matched GMBA records are projected, to reduce memory use.
matched_names <- counts$Mountain[counts$Mountain %in% gmba$MapName]
missing_names <- counts[!(counts$Mountain %in% gmba$MapName), , drop = FALSE]
if (nrow(missing_names)) {
  cat("\nNo exact GMBA MapName (not plotted):\n")
  print(missing_names, row.names = FALSE)
}
if (!length(matched_names)) stop("No mountain names match GMBA MapName")
gmba_selected <- gmba[!is.na(gmba$MapName) & gmba$MapName %in% matched_names, , drop = FALSE]
gmba_proj <- sf::st_transform(gmba_selected, 6933)
world_proj <- sf::st_transform(world, 6933)

# 4. Resolve country references ---------------------------------
# Individual entries may have multiple countries (separated by ';').
# Broad regions like 'Sub-Saharan Africa' cannot locate a marker.
# This mapping is conservative: only explicit country references.
country_alias <- function(country, mountain_name) {
  country <- trimws(country)
  if (!nzchar(country) || tolower(country) %in% c("na", "n/a", "unclear", "not reported")) return(NA_character_)
  if (country %in% c("Sub-Saharan Africa", "Africa", "Europe", "Asia", "South Asia", "Global")) return(NA_character_)
  if (country %in% c("USA", "US", "United States")) return("United States of America")
  if (country %in% c("UK", "United Kingdom")) return("United Kingdom")
  if (country %in% c("South Korea", "Republic of Korea")) return("South Korea")
  # 'Taiwan' is recorded as 'China' in the source Excel.  For location
  # matching only, use the geographically distinct Taiwan land polygon.
  if (country == "China" && mountain_name == "Taiwan") return("Taiwan")
  country
}

# Use all entries per mountain to identify the most strongly represented
# country. Multiple-country records contribute to each listed country.
# A country is accepted ONLY if the corresponding GMBA mountain feature
# intersects that country's land boundary. No global-largest fallback.
make_point <- function(mountain_name) {
  rows <- valid[valid$Mountain == mountain_name, , drop = FALSE]
  raw_countries <- unlist(strsplit(rows$Country[!is.na(rows$Country)], ";", fixed = TRUE))
  raw_countries <- trimws(raw_countries)
  normalized <- vapply(raw_countries, country_alias, character(1), mountain_name = mountain_name)
  normalized <- normalized[!is.na(normalized) & nzchar(normalized)]
  if (!length(normalized)) return(list(ok = FALSE, reason = "No specific country in column A", country = NA_character_))
  freq <- sort(table(normalized), decreasing = TRUE)
  countries <- names(freq)
  geo <- gmba_proj[gmba_proj$MapName == mountain_name, , drop = FALSE]
  best <- NULL
  best_score <- -Inf
  any_country_found <- FALSE
  for (cn in countries) {
    country_ix <- which(tolower(trimws(as.character(world_proj$admin))) == tolower(cn))
    # Alternative Natural Earth fields for name differences.
    if (!length(country_ix) && "name_long" %in% names(world_proj)) {
      country_ix <- which(tolower(trimws(as.character(world_proj$name_long))) == tolower(cn))
    }
    if (!length(country_ix)) next
    any_country_found <- TRUE
    ctry <- world_proj[country_ix, , drop = FALSE]
    for (j in seq_len(nrow(geo))) {
      g <- sf::st_geometry(geo[j, ])
      # Safely intersect the country and this GMBA mountain feature.
      clipped <- tryCatch({
        sf::st_intersection(sf::st_make_valid(g), sf::st_make_valid(sf::st_geometry(ctry)))
      }, error = function(e) NULL)
      if (is.null(clipped) || !length(clipped)) next
      # Use only polygonal intersections: ignore incidental border touches.
      clipped <- tryCatch(sf::st_collection_extract(clipped, "POLYGON", warn = FALSE),
                          error = function(e) clipped)
      if (!length(clipped) || all(sf::st_is_empty(clipped))) next
      areas <- suppressWarnings(as.numeric(sf::st_area(clipped)))
      if (!length(areas) || all(is.na(areas)) || max(areas, na.rm = TRUE) <= 0) next
      k <- which.max(areas)
      # Highest study count in country first, then largest overlap area.
      score <- as.numeric(freq[cn]) * 1e15 + areas[k]
      if (score > best_score) {
        rep_pt <- suppressWarnings(sf::st_point_on_surface(clipped[k]))
        best <- list(point = rep_pt, country = cn, area = areas[k])
        best_score <- score
      }
    }
  }
  if (is.null(best)) {
    reason <- if (any_country_found) "GMBA mountain has no polygon overlap with reported countries" else "Country name not resolved in Natural Earth"
    return(list(ok = FALSE, reason = reason, country = paste(countries, collapse = "; ")))
  }
  list(ok = TRUE, reason = "Matched mountain AND reported country", country = best$country, point = best$point)
}

# 4b. One evidence-based Australia exception ------------------------
# French et al. (2024), DOI: 10.3389/fcosc.2024.1491062, Section 2.1:
# five field sites within 2 km of Lake Mackenzie, Tasmanian Central Plateau.
# "Central Plateau" in GMBA refers to polygons outside Australia.
# Use a point ON a nearby GMBA mountain polygon within the study vicinity,
# rather than the reference point in Lake Mackenzie itself.
# Source name and study count remain unchanged.
place_tasmania <- function() {
  lake_ll <- sf::st_sfc(sf::st_point(c(146.387, -41.677)), crs = 4326)
  lake_utm <- sf::st_transform(lake_ll, 32755)
  # Both candidate polygons were independently found about 529 m from the lake.
  # Prefer Central Highlands, then Great Western Tiers.
  for (candidate in c("Central Highlands", "Great Western Tiers")) {
    sel <- !is.na(gmba$MapName) & gmba$MapName == candidate
    if (!any(sel)) next
    x <- sf::st_transform(gmba[sel, , drop = FALSE], 32755)
    # Avoid spherical geometry errors and confine point to the reported
    # study vicinity. Buffer is in metres in UTM zone 55S.
    nearby <- sf::st_is_within_distance(x, lake_utm, dist = 2000)
    x <- x[lengths(nearby) > 0, , drop = FALSE]
    if (!nrow(x)) next
    circle <- sf::st_buffer(lake_utm, 2000)
    for (j in seq_len(nrow(x))) {
      clip <- tryCatch(
        suppressWarnings(sf::st_intersection(
          sf::st_make_valid(sf::st_geometry(x[j, ])), circle)),
        error = function(e) NULL)
      if (is.null(clip) || !length(clip) || all(sf::st_is_empty(clip))) next
      # Intersections with positive area only, not a touching boundary.
      a <- suppressWarnings(as.numeric(sf::st_area(clip)))
      if (!length(a) || all(is.na(a)) || max(a, na.rm = TRUE) <= 0) next
      pt <- suppressWarnings(sf::st_point_on_surface(clip[which.max(a)]))
      return(list(
        ok = TRUE, country = "Australia",
        reason = paste0("Manual study-site placement: ", candidate,
                        " polygon within 2 km of Lake Mackenzie (French et al. 2024)"),
        point = sf::st_transform(pt, 6933)))
    }
  }
  list(ok = FALSE, country = "Australia",
       reason = "No usable GMBA polygon within 2 km of Lake Mackenzie")
}

# 4c. One South Korea field-site exception -------------------------
# Umyeonsan Mountain (Seoul) is not contained in the GMBA Standard
# polygon in the user's proximity check; do NOT relabel as Taebaek.
# Place the study at the reported mountain's approximate location.
# This is an approximate representative coordinate, not a measured plot.
place_umyeonsan <- function() {
  pt_ll <- sf::st_sfc(sf::st_point(c(127.0091, 37.4705)), crs = 4326)
  list(ok = TRUE, country = "South Korea",
       reason = "Study-site approximate coordinate: Umyeonsan Mountain, Seoul; not GMBA-matched",
       point = sf::st_transform(pt_ll, 6933))
}

# 4d. Greater Khingan (Da Hinggan Ling) representative location -------
# Source study is in GREATER Khingan, whereas the automatic centroid for
# GMBA "Khingan Mountains" was 128.969 E, 46.911 N (near Lesser Khingan).
# Use an approximate location in Greater Khingan instead. This coordinate
# is an indicative regional marker, NOT an individual study-site coordinate.
# Keep the original mountain name and study count unchanged.
place_greater_khingan <- function() {
  pt_ll <- sf::st_sfc(sf::st_point(c(124.5, 51.5)), crs = 4326)
  list(ok = TRUE, country = "China",
       reason = "Manual regional representative point: Greater Khingan Mountains (124.5 E, 51.5 N); not an exact study site",
       point = sf::st_transform(pt_ll, 6933))
}

# 5. Place bubbles and generate placement audit -----------------
placed <- list()
audit <- data.frame(Mountain = character(), Count = integer(),
                    Reported_countries = character(), Chosen_country = character(),
                    Status = character(), stringsAsFactors = FALSE)
for (i in seq_len(nrow(counts))) {
  nm <- counts$Mountain[i]
  ct <- counts$Count[i]
  reported <- paste(unique(valid$Country[valid$Mountain == nm]), collapse = "; ")
  if (!(nm %in% matched_names)) {
    info <- list(ok = FALSE, country = NA_character_, reason = "No exact GMBA MapName")
  } else {
    info <- make_point(nm)
  }
  # Australia special positioning: use a nearby GMBA mountain polygon.
  if (nm == "Central Plateau" && any(grepl("Australia", valid$Country[valid$Mountain == nm], fixed = TRUE))) {
    info <- place_tasmania()
  }
  # Korea special positioning: retain the Umyeonsan study at its own
  # approximate Seoul location, even when no GMBA polygon covers it.
  if (nm == "Umyeonsan Mountain" && any(tolower(valid$Country[valid$Mountain == nm]) %in% c("south korea", "republic of korea"))) {
    info <- place_umyeonsan()
  }
  # China: locate Greater Khingan study in Greater (not Lesser) Khingan.
  # Applies to plotting only; no change to the original workbook.
  if (nm == "Khingan Mountains" &&
      any(tolower(trimws(valid$Country[valid$Mountain == nm])) == "china", na.rm = TRUE)) {
    info <- place_greater_khingan()
  }
  audit <- rbind(audit, data.frame(Mountain = nm, Count = ct,
    Reported_countries = reported, Chosen_country = info$country,
    Status = info$reason, stringsAsFactors = FALSE))
  if (isTRUE(info$ok)) {
    pt_ll <- sf::st_transform(sf::st_sfc(info$point[[1]], crs = 6933), 4326)
    placed[[length(placed) + 1L]] <- sf::st_sf(
      MapName = nm, Count = ct, Chosen_country = info$country,
      geometry = pt_ll)
  }
}
utils::write.csv(audit, audit_path, row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== COUNTRY-CONSTRAINED LOCATION CHECK ===\n")
print(audit[, c("Mountain", "Count", "Chosen_country", "Status")], row.names = FALSE)
cat("Placed mountain names:", length(placed), "/", nrow(counts), "\n")
cat("Placed research entries:", sum(audit$Count[grepl("^Matched mountain AND reported country|^Manual study-site placement:|^Study-site approximate coordinate:|^Manual regional representative point:", audit$Status)]), "/", sum(counts$Count), "\n")
if (!length(placed)) stop("No country-constrained bubble locations found. Map not produced.")
points <- do.call(rbind, placed)
# Verify that the Greater Khingan adjustment is reflected in map points.
khingan_ix <- which(points$MapName == "Khingan Mountains")
if (length(khingan_ix) != 1L) {
  stop("Expected exactly one Khingan Mountains bubble; found: ", length(khingan_ix))
}
if (length(khingan_ix) == 1L) {
  khingan_xy <- sf::st_coordinates(sf::st_transform(points[khingan_ix, ], 4326))
  cat("Greater Khingan map point (lon, lat): ",
      paste(round(khingan_xy[1, 1:2], 3), collapse = ", "), "\n", sep = "")
  if (abs(khingan_xy[1, 1] - 124.5) > 0.01 ||
      abs(khingan_xy[1, 2] - 51.5) > 0.01) {
    stop("Greater Khingan point does not match requested manual location")
  }
}
points$Bubble_group <- factor(ifelse(points$Count == 1, "1",
                              ifelse(points$Count <= 3, "2-3",
                              ifelse(points$Count <= 6, "4-6", "7+"))),
                              levels = c("1", "2-3", "4-6", "7+"))
points <- points[order(points$Count), , drop = FALSE]

# Explicit check: the Korean study must appear as a point in Seoul.
korea_ix <- which(points$MapName == "Umyeonsan Mountain")
if (length(korea_ix) != 1L) {
  stop("Expected exactly one Umyeonsan Mountain bubble, found: ", length(korea_ix),
       ". Inspect the Mountain sheet and placement audit.")
}
korea_coords <- sf::st_coordinates(sf::st_transform(points[korea_ix, ], 4326))
cat("\nKorean bubble coordinates (lon, lat): ",
    paste(round(korea_coords[1, 1:2], 4), collapse = ", "), "\n", sep = "")
if (abs(korea_coords[1, 1] - 127.0091) > 0.01 ||
    abs(korea_coords[1, 2] - 37.4705) > 0.01) {
  stop("Korean bubble not at Umyeonsan; inspect projection and CRS.")
}
# Draw Korea last so it is not obscured by nearby bubbles.
points_other <- points[-korea_ix, , drop = FALSE]
points_korea <- points[korea_ix, , drop = FALSE]

# 6. Map only ----------------------------------------------------
# Original geographic map (longitude/latitude; no Robinson projection).
p <- ggplot() +
  geom_sf(data = world, fill = "#DFE3E5", color = "#F8F9F9", size = 0.12) +
  geom_sf(data = gmba, aes(fill = "GMBA mountain regions"), color = NA, size = 0) +
  geom_sf(data = points_other, aes(size = Bubble_group), shape = 21,
          fill = "#07548F", color = "white", stroke = 0.5) +
  geom_sf(data = points_korea, aes(size = Bubble_group), shape = 21,
          fill = "#07548F", color = "white", stroke = 0.8) +
  scale_fill_manual(name = NULL, values = c("GMBA mountain regions" = "#9EC9AD")) +
  scale_size_manual(name = "Number of studies",
    values = c("1" = 1.9, "2-3" = 3.0, "4-6" = 4.2, "7+" = 5.5),
    breaks = c("1", "2-3", "4-6", "7+"), drop = FALSE) +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 85),
           expand = FALSE, datum = NA) +
  guides(size = guide_legend(order = 1,
                            override.aes = list(fill = "#07548F", color = "white")),
         fill = guide_legend(order = 2)) +
  theme_void(base_size = 11) +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA),
        legend.position = c(0.01, 0.06),
        legend.justification = c(0, 0),
        legend.background = element_rect(fill = scales::alpha("white", 0.88), color = NA),
        legend.title = element_text(size = 11, face = "bold"),
        legend.text = element_text(size = 11),
        plot.margin = margin(0, 0, 0, 0))

ggsave(filename = png_path, plot = p,
       width = 210, height = 85, units = "mm", dpi = 350, bg = "white")
#ggsave(filename = pdf_path, plot = p,
#       width = 210, height = 85, units = "mm", bg = "white")
