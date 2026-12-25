# People Analytics · ggplot2
# Load with source(here::here("scripts/charts/pa_charts.R"), local = TRUE).
pa <- list(
  ink = "#182F3B", petrol = "#155D73", slate = "#587187",
  green = "#006D59", rust = "#AD491C", purple = "#69479B",
  text = "#354C5B", muted = "#435969", subtitle = "#395160",
  grid = "#DFE6EA", band = "#C8E1EB", mid = "#81B3C5", context = "#94B9C9",
  pale = "#EBF3F6", paper = "#FFFFFF"
)

theme_pa <- function(grid = "y", base_size = 13, family = "sans") {
  grid <- match.arg(grid, c("y", "x", "both", "none"))
  rule <- ggplot2::element_line(colour = pa$grid, linewidth = 0.4)
  blank <- ggplot2::element_blank()
  txt <- ggplot2::element_text
  gap <- ggplot2::margin
  ggplot2::theme_minimal(base_size = base_size, base_family = family) +
    ggplot2::theme(
      text = txt(colour = pa$ink),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.title = txt(size = base_size + 4, face = "bold", colour = pa$ink,
                       margin = gap(b = 5), hjust = 0, lineheight = 1.05),
      plot.subtitle = txt(size = base_size - 1, colour = pa$subtitle,
                          margin = gap(b = 12), hjust = 0, lineheight = 1.1),
      plot.caption = txt(size = base_size - 2, colour = pa$muted,
                         margin = gap(t = 10), hjust = 0, lineheight = 1.1),
      axis.text = txt(size = base_size - 1, colour = pa$text),
      axis.title = txt(size = base_size, colour = pa$ink),
      axis.title.x = txt(margin = gap(t = 7)),
      axis.title.y = txt(margin = gap(r = 7)),
      axis.ticks = blank, panel.grid.minor = blank,
      panel.grid.major.x = if (grid %in% c("x", "both")) rule else blank,
      panel.grid.major.y = if (grid %in% c("y", "both")) rule else blank,
      strip.text = txt(size = base_size, face = "bold", colour = pa$ink, hjust = 0),
      legend.position = "top", legend.justification = "left",
      plot.margin = gap(8, 12, 8, 8),
      plot.background = ggplot2::element_rect(fill = pa$paper, colour = NA)
    )
}

# Named colours prevent reordering from silently swapping group meanings.
pa_colours <- function(...) {
  keys <- c(...)
  if (!length(keys) || is.null(names(keys)) || any(!nzchar(names(keys))) ||
      anyDuplicated(names(keys)) || !all(keys %in% names(pa)))
    stop("Use named roles, e.g. pa_colours(Current = 'petrol', Previous = 'slate').")
  setNames(unlist(pa[unname(keys)], use.names = FALSE), names(keys))
}

save_pa <- function(plot, path = "chart.png", width = 6.9, height = 4.6, dpi = 192) {
  ext <- tolower(tools::file_ext(path))
  device <- switch(ext,
    png = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png",
    pdf = grDevices::cairo_pdf,
    stop("Use .png or .pdf."))
  ggplot2::ggsave(path, plot = plot, device = device, width = width, height = height,
                  units = "in", dpi = dpi, bg = pa$paper)
}
