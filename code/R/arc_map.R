# arc_map.R - clean, small, paper-ready Indonesia choropleths.
#
# The problem this solves: geom_sf() on full-resolution province/district geometry writes every
# polygon vertex into the SVG, so a single map balloons to 100s of MB to >1 GB and cannot be embedded
# in a docx. MKJP already solved display maps by shipping PRE-SIMPLIFIED, quantized TopoJSON
# (all provinces 65 KB, all 514 districts 308 KB). This helper reuses those exact boundaries, so the
# same choropleth renders at ~150-350 KB as an embeddable VECTOR svg (or a crisp 300-dpi PNG).
#
# Usage:
#   source("<ARC paper tools>/arc_map.R")
#   arc_map(df, region = "prov_name", value = "stunting", level = "province",
#           out = "figures/F2_stunting_map", title = "Stunting prevalence, 2023",
#           legend = "%", palette = "burden")           # -> figures/F2_stunting_map.svg + .png
#   # facet small-multiples by year:
#   arc_map(df_long, region="prov", value="prev", level="province", facet="year", out="figures/F_trend_map")
#
# Boundaries live in $ARC_GEO_DIR (default <ARC paper tools>/geo): id_kab.topo.json (source of
# both district and, dissolved, province). Province polygons are dissolved from districts (so they
# carry real names, no separate crosswalk needed). Join is by normalized NAME (province or district)
# or by BPS `code` (district). Unmatched regions are reported, not silently dropped.

suppressMessages({library(sf); library(ggplot2); library(dplyr); library(rmapshaper)})
sf::sf_use_s2(FALSE)

ARC_GEO_DIR <- Sys.getenv("ARC_GEO_DIR", "data/geo")

# --- name normalization (join key) -----------------------------------------------------------------
.arc_prov_alias <- c(
  "DI YOGYAKARTA"="DAERAH ISTIMEWA YOGYAKARTA", "YOGYAKARTA"="DAERAH ISTIMEWA YOGYAKARTA",
  "DIY"="DAERAH ISTIMEWA YOGYAKARTA", "D.I. YOGYAKARTA"="DAERAH ISTIMEWA YOGYAKARTA",
  "JAKARTA"="DKI JAKARTA", "DKI"="DKI JAKARTA", "DAERAH KHUSUS IBUKOTA JAKARTA"="DKI JAKARTA",
  "BANGKA BELITUNG"="KEP. BANGKA BELITUNG", "KEPULAUAN BANGKA BELITUNG"="KEP. BANGKA BELITUNG",
  "KEP BANGKA BELITUNG"="KEP. BANGKA BELITUNG",
  "KEP. RIAU"="KEPULAUAN RIAU", "KEP RIAU"="KEPULAUAN RIAU", "KEPRI"="KEPULAUAN RIAU",
  "NTT"="NUSA TENGGARA TIMUR", "NTB"="NUSA TENGGARA BARAT",
  "IRIAN JAYA BARAT"="PAPUA BARAT")

.arc_norm <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- gsub("[.,]", "", x); x <- gsub("\\s+", " ", x)
  x <- gsub("^(KABUPATEN|KAB|KOTA ADMINISTRASI|KOTA ADM|KOTA) ", "", x)  # district prefixes
  a <- gsub("[.]", "", toupper(names(.arc_prov_alias)))
  m <- match(x, a); x[!is.na(m)] <- gsub("[.]","",toupper(unname(.arc_prov_alias)))[m[!is.na(m)]]
  x
}

# --- boundaries ------------------------------------------------------------------------------------
# collapse_papua=TRUE folds the 4 post-2022 Papua provinces back into PAPUA/PAPUA BARAT for pre-2022
# survey data that predates the split (avoids spurious NA provinces on the map).
arc_geo <- function(level = c("province", "district"), collapse_papua = FALSE) {
  level <- match.arg(level)
  kab <- st_read(file.path(ARC_GEO_DIR, "id_kab.topo.json"), quiet = TRUE) |> st_make_valid()
  kab$prov <- as.character(kab$prov)
  if (collapse_papua) {
    kab$prov[kab$prov %in% c("PAPUA TENGAH","PAPUA PEGUNUNGAN","PAPUA SELATAN")] <- "PAPUA"
    kab$prov[kab$prov == "PAPUA BARAT DAYA"] <- "PAPUA BARAT"
  }
  if (level == "district") { kab$.k <- .arc_norm(kab$name); return(kab) }
  g <- ms_dissolve(kab, field = "prov"); g$.k <- .arc_norm(g$prov); g
}

# --- ARC map theme + fills -------------------------------------------------------------------------
theme_arc_map <- function(base = 11) {
  theme_void(base_size = base) +
    theme(plot.title = element_text(face = "bold", size = base + 2, hjust = 0),
          plot.subtitle = element_text(size = base, colour = "grey35", hjust = 0),
          legend.position = "right", legend.key.height = unit(1.1, "lines"),
          legend.title = element_text(face = "bold", size = base - 1),
          strip.text = element_text(face = "bold", size = base),
          plot.margin = margin(6, 6, 6, 6))
}
.arc_fill <- function(palette) {
  switch(palette,
    burden = scale_fill_gradient(low = "#FFF3E0", high = "#7F1D1D", na.value = "grey92"),   # low->deep red
    good   = scale_fill_gradient(low = "#E6F0EF", high = "#0F766E", na.value = "grey92"),   # low->teal
    navy   = scale_fill_gradient(low = "#EAF0F6", high = "#1F3A5F", na.value = "grey92"),
    viridis= scale_fill_viridis_c(option = "G", direction = -1, na.value = "grey92"),        # mako
    scale_fill_gradient(low = "#FFF3E0", high = "#7F1D1D", na.value = "grey92"))
}

# --- the helper ------------------------------------------------------------------------------------
# data: a data.frame with a region column + a numeric value column (+ optional facet column).
# region: column in `data` holding province or district name (or BPS district code if by_code=TRUE).
# out: path stem; writes out.svg (vector, small) + out.png (300 dpi). Returns the paths + unmatched.
# Multi-map layouts (facet, or composing several indicators) STACK VERTICALLY as rows (ncol=1) by
# default: Indonesia's map is very wide (east-west), so a 2-column grid squashes each panel. One map
# per row keeps every panel full-width and legible. Override with ncol= only if you have a strong reason.
arc_map <- function(data, region, value, level = c("province","district"), out = NULL,
                    title = NULL, subtitle = NULL, legend = value, palette = "burden",
                    facet = NULL, ncol = 1, by_code = FALSE, collapse_papua = FALSE,
                    width = 8.2, height = NULL, dpi = 300, border = NULL, row_height = 2.7,
                    write = TRUE) {
  level <- match.arg(level)
  geo <- arc_geo(level, collapse_papua = collapse_papua)
  data <- as.data.frame(data)
  if (by_code && level == "district") { geo$.k <- as.character(geo$code); data$.k <- as.character(data[[region]]) }
  else data$.k <- .arc_norm(data[[region]])
  keep <- c(".k", value, facet)
  m <- dplyr::left_join(geo, data[, keep, drop = FALSE], by = ".k")
  unmatched <- setdiff(unique(data$.k), geo$.k)
  if (length(unmatched)) message("arc_map: ", length(unmatched), " region(s) in data not matched to the map: ",
                                 paste(head(unmatched, 12), collapse = "; "))
  lw <- if (is.null(border)) (if (level == "province") 0.12 else 0.04) else border
  p <- ggplot(m) +
    geom_sf(aes(fill = .data[[value]]), colour = "white", linewidth = lw) +
    .arc_fill(palette) + theme_arc_map() +
    labs(title = title, subtitle = subtitle, fill = legend)
  nrow_panels <- 1L
  if (!is.null(facet)) {
    nlev <- length(unique(m[[facet]][!is.na(m[[facet]])]))
    nrow_panels <- ceiling(nlev / ncol)
    p <- p + facet_wrap(vars(.data[[facet]]), ncol = ncol)   # ncol=1 -> stacked rows (Indonesia is wide)
  }
  if (is.null(height)) height <- if (nrow_panels > 1) row_height * nrow_panels else 4.6
  # write=FALSE (or no out=): skip disk, just return the ggplot for inline knitr rendering (report chunks).
  if (!write || is.null(out)) return(invisible(list(svg = NA, png = NA, plot = p, unmatched = unmatched,
                                                     rows = nrow_panels, svg_kb = NA, png_kb = NA)))
  svg <- paste0(out, ".svg"); png <- paste0(out, ".png")
  ragg::agg_png(png, width = width, height = height, units = "in", res = dpi); print(p); invisible(dev.off())
  svglite::svglite(svg, width = width, height = height); print(p); invisible(dev.off())
  message(sprintf("arc_map wrote %s (%.0f KB svg / %.0f KB png, %d rows)", out, file.size(svg)/1024, file.size(png)/1024, nrow_panels))
  invisible(list(svg = svg, png = png, plot = p, unmatched = unmatched, rows = nrow_panels,
                 svg_kb = file.size(svg)/1024, png_kb = file.size(png)/1024))
}

# demo/self-check: source then run  arc_map_demo()
arc_map_demo <- function() {
  g <- arc_geo("province"); d <- data.frame(prov = g$prov, v = runif(nrow(g), 10, 45))
  r <- arc_map(d, "prov", "v", "province", out = tempfile(), title = "arc_map self-check", legend = "%")
  stopifnot(length(r$unmatched) == 0, r$svg_kb < 2000); cat("arc_map OK:", round(r$svg_kb), "KB svg\n"); invisible(TRUE)
}
