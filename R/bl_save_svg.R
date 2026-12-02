#' bl Save Svg
#'
#' Saves a plot to svg. Can either be the last plot that has been drawn, a plot stored as an object, or the result of bl_draw_plot().
#'
#' @param plot The plot to be saved (ggplot or bl_panel object as returned by bl_draw_plot()). Defaults to the last plot created.
#' @param file_path The path of the file to be created.
#' @param width Width of the svg in inches. Optional. For bl_panel objects the stored width is used. For plots with absolute panel size (panel.widths/panel.heights) the total width is measured from the plot. For other plots, defaults to 90 mm. preferably don't set for plots with absolute panel size.
#' @param height Height of the svg in inches. Optional. For bl_panel objects the stored height is used. For plots with absolute panel size the total height is measured. For other plots it is computed from the width and the plot's aspect ratio. preferably don't set for plots with absolute panel size.
#' @examples
#' library (ggplot2)
#'
#' my_plot <- ggplot (iris, aes (Sepal.Length, Sepal.Width, color = Species)) +
#'         geom_point () +
#'         bl_theme ()
#'
#' bl_save_svg (my_plot, "path/to/drive/plotName")
#' bl_save_svg (bl_draw_plot (my_plot, plot_width = 120), "path/to/drive/plotName")
#' @export
bl_save_svg <- function (plot = ggplot2::last_plot(),
                         file_path = NA,
                         width = NA,
                         height = NA,
                         keep_ratio = FALSE) {

    if (is.na(file_path)) {
        stop("Cannot save to .svg if file_path is not set.")
    }
    if (!grepl("\\.svg$", file_path)) {
        file_path <- paste0(file_path, ".svg")
    }

    # bl_panel: Maße und Plot herausholen, Maße sind bereits korrekt
    if (inherits(plot, "bl_panel")) {
        if (is.na(width))  width  <- plot$panel_width
        if (is.na(height)) height <- plot$panel_height
        plot <- plot$plot
        return(bl_save_svg_device(plot, file_path, width, height))
    }

    # altes Verhalten für Plots ohne absolute Panelgröße
    if (!has_absolute_panel(plot)) {
        return(bl_save_svg_legacy(plot = plot,
                                  file_path = file_path,
                                  width = width,
                                  height = height,
                                  keep_ratio = keep_ratio))
    }

    # neue Plots: Gesamtgröße aus der gtable
    size <- with_svg_measure_device(total_size_mm(plot))
    if (is.na(width))  width  <- size[["w"]] / 25.4
    if (is.na(height)) height <- size[["h"]] / 25.4

    bl_save_svg_device(plot, file_path, width, height)
}

bl_save_svg_device <- function(plot, file_path, width, height) {
    grDevices::svg(file = file_path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
    print(plot)
    invisible(file_path)
}

bl_save_svg_legacy <- function (plot = ggplot2::last_plot(),
                         file_path = NA,
                         width = NA,
                         height = NA,
                         keep_ratio = keep_ratio) {

    if (is.na(file_path)) {
        stop("Cannot save to .svg if file_path is not set.")
    }

    # bl_panel-Objekt: Maße und eigentlichen Plot herausholen
    if (inherits(plot, "bl_panel")) {
        if (is.na(width))  width  <- plot$panel_width
        if (is.na(height)) height <- plot$panel_height
        plot <- plot$plot
    }

    # Fallbacks

    if (is.na(width)) {
        if (exists("panel_width")) {
            width <- panel_width
            message("panel width was set by panel_width")
        } else {
            width <- 90 / 25.4
            message("panel width was set to 90 mm")
        }
    }

    if (is.na(height)) {
        if (exists("panel_height")) {
            height <- panel_height
            message("panel height was set by panel_height")
        } else if (keep_ratio == F){
            height <- 90 / 25.4
            message("panel height was set to 90 mm")
        } else if (keep_ratio == T){
            height <- plot_height_for_width(ordinationsplot, width)
        }
    }



    if (!grepl("\\.svg$", file_path)) {
        file_path <- paste0(file_path, ".svg")
    }

    grDevices::svg(file = file_path, width = width, height = height)
    on.exit(grDevices::dev.off(), add = TRUE)
    print(plot)

    invisible(file_path)
}


# führt expr auf einem temporären svg-Device aus (gleiche Schriftmetrik wie beim Speichern)
with_svg_measure_device <- function(expr) {
    old <- grDevices::dev.cur()
    tmp <- tempfile(fileext = ".svg")
    grDevices::svg(tmp, width = 7, height = 7)
    on.exit({
        grDevices::dev.off()
        unlink(tmp)
        if (old > 1) grDevices::dev.set(old)
    }, add = TRUE)
    force(expr)
}



plot_height_for_width <- function(p, width_in) {
    # Seitenverhältnis des Panels (Datenbereich), ratio = 1 durch coord_fixed
    pp  <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
    asp <- diff(pp$y.range) / diff(pp$x.range)

    g <- ggplot2::ggplotGrob(p)

    # Messung auf svg-Device (gleiche Schriftmetrik wie beim Speichern)
    tmp <- tempfile(fileext = ".svg")
    grDevices::svg(tmp, width = 7, height = 7)
    on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)

    is_null_w <- grid::unitType(g$widths)  == "null"
    is_null_h <- grid::unitType(g$heights) == "null"
    fixed_w <- sum(grid::convertWidth(g$widths[!is_null_w],  "in", valueOnly = TRUE))
    fixed_h <- sum(grid::convertHeight(g$heights[!is_null_h], "in", valueOnly = TRUE))

    panel_w <- width_in - fixed_w
    panel_w * asp + fixed_h
}
