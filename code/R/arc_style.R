## ARC report style for R Markdown: chart theme, table style, figure size, palette.
## Copy this file into analysis/R/ and source it in the report's setup chunk:
##   source("R/arc_style.R")
## It changes how figures and tables look, never what they show.

# ---- Palette (flagship look) ----------------------------------------------------------------
# theme / theme_dk / tint follow the centre (same mapping as the decks and arc_report.css):
#   navy HSS NCD CRS, maroon HFN MNC, teal INF GSC, ochre AGE MNT.
ARC_THEMES <- list(
  navy   = c(theme = "#1E3A5F", theme_dk = "#12263F", tint = "#7FA8C9"),
  maroon = c(theme = "#6E1A34", theme_dk = "#3A0C1C", tint = "#C4899C"),
  teal   = c(theme = "#1F5E6B", theme_dk = "#0C3038", tint = "#7FB6BF"),
  ochre  = c(theme = "#8F6418", theme_dk = "#4E360C", tint = "#D9B26A")
)
ARC_CENTRE_THEME <- c(HSS = "navy", NCD = "navy", CRS = "navy", HFN = "maroon", MNC = "maroon",
                      INF = "teal", GSC = "teal", AGE = "ochre", MNT = "ochre")
arc_theme_for <- function(code) ARC_THEMES[[ARC_CENTRE_THEME[[substr(toupper(code), 1, 3)]] %||% "navy"]]
`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

ARC_INK <- "#1D2B36"   # text
ARC_MUTED <- "#6b7280" # notes, sources
ARC_GOLD <- "#C9A04F"  # second accent
ARC_RUST <- "#c06a3d"  # contrast series
ARC_DEEP <- "#8f3b17"  # worst end of a ramp
# Ramp from worse to better, and a one-way ramp for shares where more is worse.
ARC_RAMP <- c("#8f3b17", "#c06a3d", "#e2b394", "#eceff1", "#a9c3dc", "#5f8fbf", "#1E3A5F")
ARC_HEAT <- c("#eef3f8", "#d2e0ee", "#a9c3dc", "#7fa1c6", "#4a74a3", "#1E3A5F")

# ---- Chart palettes per centre (PI 10 Oct 2026) ----------------------------------------------
# The heart-failure house palette (NCD-E-06) with the lead series in the centre colour; same values as arc_mpl.py.
# Named: lead (centre), tint (light shade), accent (second series: gold; navy for ochre) and the fixed hues.
# cat = 9 series colours in order; sev = mild -> severe (teal, gold, rust); age = ordered bands (teal, green, gold,
# orange, rust); seq = light -> centre colour; div = worse -> neutral -> better (centre colour).
ARC_FIX <- c(teal = "#3d7f86", gold = "#C9A04F", rust = "#8f3b17", purple = "#6b5b95", green = "#5b8a5a",
             orange = "#c06a3d", grey = "#6b7280", navy = "#1E3A5F")
.arc_lead <- list(navy = c("#1E3A5F", "#7FA8C9", "gold", "teal", "gold"), maroon = c("#6E1A34", "#C4899C", "gold", "teal", "gold"),
                  teal = c("#1F5E6B", "#7FB6BF", "gold", "navy", "gold"), ochre = c("#8F6418", "#D9B26A", "navy", "teal", "navy"))
.arc_seq <- list(navy = c("#EEF3F8", "#D2E0EE", "#A9C3DC", "#7FA1C6", "#4A74A3", "#1E3A5F", "#12263F"),
                 maroon = c("#F7EEF1", "#EBD5DC", "#D9AEBB", "#C4899C", "#9A4E66", "#6E1A34", "#3A0C1C"),
                 teal = c("#EEF6F7", "#D6E9EC", "#AED3D9", "#7FB6BF", "#4A8C99", "#1F5E6B", "#0C3038"),
                 ochre = c("#FBF5EA", "#F1E3C6", "#E3C890", "#D9B26A", "#B48A3A", "#8F6418", "#4E360C"))
.arc_div <- list(navy = c("#8F3B17", "#C06A3D", "#E2B394", "#ECEFF1", "#A9C3DC", "#5F8FBF", "#1E3A5F"),
                 maroon = c("#2F3B47", "#5B6B7A", "#AEB8C2", "#ECEFF1", "#D9AEBB", "#A05A72", "#6E1A34"),
                 teal = c("#8F3B17", "#C06A3D", "#E2B394", "#ECEFF1", "#AED3D9", "#4A8C99", "#1F5E6B"),
                 ochre = c("#2F3B47", "#5B6B7A", "#AEB8C2", "#ECEFF1", "#E3C890", "#B48A3A", "#8F6418"))
ARC_PALETTES <- lapply(setNames(names(.arc_lead), names(.arc_lead)), function(k) {
  l <- .arc_lead[[k]]
  list(lead = l[[1]], tint = l[[2]], accent = unname(ARC_FIX[l[[3]]]),
       cat = unname(c(l[[1]], l[[2]], ARC_FIX[c(l[[4]], l[[5]], "rust", "purple", "green", "orange", "grey")])),
       sev = unname(ARC_FIX[c("teal", "gold", "rust")]), age = unname(ARC_FIX[c("teal", "green", "gold", "orange", "rust")]),
       seq = .arc_seq[[k]], div = .arc_div[[k]])
})
# The palette of a work code ("MNC-F-08") or a centre name; type = "cat", "sev", "age", "seq", "div", "lead",
# "tint" or "accent"; a fixed hue by name with ARC_FIX["teal"] etc.
arc_palette <- function(code, type = "cat") {
  key <- if (code %in% names(ARC_PALETTES)) code else (ARC_CENTRE_THEME[[substr(toupper(code), 1, 3)]] %||% "navy")
  ARC_PALETTES[[key]][[type]]
}
# ggplot scales on the centre palette: discrete series, and a continuous ramp (seq or div).
scale_colour_arc <- function(code, ...) ggplot2::scale_colour_manual(values = arc_palette(code, "cat"), ...)
scale_fill_arc   <- function(code, ...) ggplot2::scale_fill_manual(values = arc_palette(code, "cat"), ...)
scale_fill_arc_c <- function(code, type = "seq", ...) ggplot2::scale_fill_gradientn(colours = arc_palette(code, type), ...)
scale_colour_arc_c <- function(code, type = "seq", ...) ggplot2::scale_colour_gradientn(colours = arc_palette(code, type), ...)

# ---- Chart theme ---------------------------------------------------------------------------
# Arial, black x and y axis lines, no grid, no panel fill, legend at the bottom, title left.
theme_arc <- function(b = 12) {  # 12 pt base (PI 13 Oct 2026: chart text was too small)
  ggplot2::theme_classic(base_size = b) + ggplot2::theme(
    plot.title = ggplot2::element_text(colour = ARC_INK, face = "bold", size = b + 1, margin = ggplot2::margin(b = 4)),
    plot.subtitle = ggplot2::element_text(colour = ARC_MUTED, size = b - 0.5, lineheight = 1.25, margin = ggplot2::margin(b = 6)),
    plot.caption = ggplot2::element_text(colour = ARC_MUTED, size = b - 2.5, hjust = 0, lineheight = 1.2),
    plot.title.position = "plot", plot.caption.position = "plot",
    plot.background = ggplot2::element_rect(fill = "white", colour = NA),
    panel.background = ggplot2::element_rect(fill = "white", colour = NA),
    axis.line = ggplot2::element_line(colour = "black", linewidth = 0.35),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.3),
    axis.text = ggplot2::element_text(colour = "black", size = b - 1),
    axis.title = ggplot2::element_text(colour = "black", size = b - 0.5),
    legend.position = "bottom", legend.direction = "horizontal", legend.box = "horizontal",
    legend.key.height = ggplot2::unit(0.6, "lines"), legend.key.width = ggplot2::unit(1.6, "lines"), legend.text = ggplot2::element_text(size = b - 1),
    legend.title = ggplot2::element_text(size = b - 1),
    strip.background = ggplot2::element_rect(fill = "#eef3f5", colour = NA),
    strip.text = ggplot2::element_text(colour = ARC_INK, face = "bold", size = b - 0.5),
    plot.margin = ggplot2::margin(6, 18, 6, 6)
  )
}

# ---- Table style (gt) ------------------------------------------------------------------------
# Title on the left above the table, dark header row, light zebra, small source note.
gt_arc <- function(g) {
  g |>
    gt::tab_options(
      table.font.names = c("Arial", "Helvetica", "sans-serif"), table.font.size = gt::px(12),
      table.font.color = ARC_INK, table.width = gt::pct(100),
      table.border.top.style = "none", table.border.bottom.color = "#bfccd4",
      heading.align = "left", heading.background.color = "white", heading.title.font.size = gt::px(13.3),
      heading.subtitle.font.size = gt::px(12), heading.border.bottom.style = "none",
      column_labels.background.color = ARC_INK, column_labels.font.weight = "bold",
      column_labels.font.size = gt::px(12), column_labels.border.top.style = "none",
      column_labels.border.bottom.color = ARC_INK,
      row.striping.include_table_body = TRUE, row.striping.background_color = "#f7f8fa",
      table_body.hlines.color = "#e3e6eb", table_body.border.top.color = ARC_INK,
      data_row.padding = gt::px(4), source_notes.font.size = gt::px(11.3), footnotes.font.size = gt::px(11.3)
    ) |>
    gt::tab_style(style = gt::cell_text(color = "white", weight = "bold"),
                  locations = gt::cells_column_labels(gt::everything()))
}

# ---- Figure size -----------------------------------------------------------------------------
# Draw every figure at the width it is shown (about 9 inches in the report column), keeping its
# shape, so chart text prints at a readable size instead of being shrunk from a wider canvas.
arc_fig_width <- function(max_in = 8) {  # 8 in = the body column at 1:1, so chart text is not shrunk
  knitr::opts_hooks$set(fig.width = function(options) {
    if (options$fig.width > max_in) {
      options$fig.height <- options$fig.height * max_in / options$fig.width
      options$fig.width <- max_in
    }
    options
  })
}

# ---- Long chart titles wrap to the figure width ----------------------------------------------
# Titles, subtitles and source lines written for a wide canvas would run off the right edge once
# the figure is drawn at the width it is shown. Every ggplot a chunk prints is passed through
# arc_wrap_labels() first, which breaks those three labels into lines that fit. Text is unchanged.
# ponytail: width estimated at 0.55 em per character (Arial); patchwork figures are left as they are.
arc_wrap_labels <- function(p) {
  if (inherits(p, "patchwork")) return(p)
  w_in <- knitr::opts_current$get("fig.width") %||% 9
  labs <- tryCatch(ggplot2::get_labs(p), error = function(e) p$labels)
  size_of <- function(el) tryCatch(ggplot2::calc_element(el, ggplot2::theme_get() + p$theme)$size, error = function(e) 10)
  fit <- function(x, el) {
    if (!is.character(x) || length(x) != 1 || grepl("\n", x, fixed = TRUE)) return(x)
    n <- floor(w_in * 72 / (size_of(el) * 0.55))
    if (nchar(x) <= n) x else paste(strwrap(x, n), collapse = "\n")
  }
  new <- list(title = fit(labs$title, "plot.title"), subtitle = fit(labs$subtitle, "plot.subtitle"),
              caption = fit(labs$caption, "plot.caption"))
  new <- new[!vapply(new, is.null, logical(1))]
  if (length(new)) p + do.call(ggplot2::labs, new) else p
}
registerS3method("knit_print", "ggplot", function(x, ...) {
  print(arc_wrap_labels(x))
  invisible()
}, envir = asNamespace("knitr"))
