# PURPOSE: The shared rendering and export layer -- theme_facto() and its axis titles, the material
#   palettes, ggi(), ggsave2(), as_ggfacto_plot(), and the internal plot_path().
# ROLE: What every 2D graph ends in. as_ggfacto_plot() makes it a ggfacto graph (its class, its
#   render hints), theme_facto() supplies the axis titles carrying eigenvalue percentages, ggi()
#   turns it into a girafe widget (a widget passes through), laid out on ggsave2()'s 21 cm page
#   (page_width_cm()), hovered in one gold (hover_gold()), with the stylesheet that shows an element
#   while another is hovered (reveal_on_hover()), the rule keeping a tooltip's colours against the
#   host page's (tooltip_ink()), the zero strokes ggiraph drops (zero_strokes()), the buttons
#   hiding a role and the tooltips' switch (role_tags(), toggles_js()), or saves it as a
#   standalone page that fills its window or frame (fill_page(), R/knit.R); ggsave2() writes an
#   image. Both name the file through plot_path() and open it in the system's viewer (open_file()).
# KEY CONSTRAINTS:
#   - theme_facto() returns a LIST of ggplot objects, not a theme: it is `+`-ed as a whole.
#   - "Jaune 800" is commented out of both palettes on purpose: its gold is the hover colour
#     (hover_gold()), and a point already painted with it could not be seen to highlight.
#   - ggi()/ggsave2() read css_hover, css_tooltip, height_width_ratio and ggfacto_toggles from the
#     plot object's ATTRIBUTES. They are absent on a plain ggplot, so every read must tolerate NULL.
#   - ggi() hands the girafe to as_ggfacto_widget() (R/knit.R), which records the aspect ratio it
#     just resolved. That attribute is the ONLY geometry a knitted <iframe> has to go on, so it
#     must keep being written here, where width and height are both known.
# See: CLAUDE.md section ggfacto architecture > The plot-object seam.

#' A ggplot2 Theme for Geometrical Data Analysis
#'
#' @param res An analysis, made with \code{\link{multiple_correspondence_analysis}},
#' \code{\link{correspondence_analysis}}, \code{\link{principal_component_analysis}}, FactoMineR or
#' GDAtools.
#' @param axes The axes to print, as a numeric vector of length 2.
#' @param legend.position One of \code{c("none", "left", "right", "bottom", "top")}.
#' @param no_color_scale When TRUE, you can provide color_scale next without warning.
#' @param size_scale_max Maximum size of the points.
#' @param xlim Horizontal axe limits.
#' @param ylim Vertical axe limits.
#'
#' @return A list of ggplot2 objects.
#'
#' @export
theme_facto <- function(res, axes = c(1,2), # res = res.mca
                        legend.position = c("none", "left", "right", "bottom", "top"),
                        no_color_scale = FALSE, size_scale_max = 8, xlim, ylim) {  #no_size_scale = FALSE
  first_axe_title  <- axis_title(res, axes[1])
  second_axe_title <- axis_title(res, axes[2])

  if (no_color_scale == FALSE) {
    scale_color_acm <- ggplot2::scale_color_brewer(palette = "Dark2") #material_colors_light() ?
    scale_fill_acm <- ggplot2::scale_fill_brewer(palette = "Dark2")
  } else {
    scale_color_acm <- NULL
    scale_fill_acm <- NULL
  }

  # the axes keep their proportions, whatever the limits
  coord_graph <- ggplot2::coord_fixed(xlim = if (!missing(xlim)) xlim,
                                      ylim = if (!missing(ylim)) ylim)

  #if (no_size_scale == FALSE) {
  scale_size <- ggplot2::scale_size_area(max_size = size_scale_max)
  #} else {
  #  scale_size <- NULL
  #}
  list(
    ggplot2::geom_hline(yintercept = 0, color="black", linetype = "dashed"), # Horizontal axe
    ggplot2::geom_vline(xintercept = 0, color="black", linetype = "dashed"), # Vertical axe
    ggplot2::labs(x = first_axe_title, y =  second_axe_title),
    scale_size,
    scale_color_acm, #Color palette
    scale_fill_acm,
    coord_graph, #Assure that proportion between the two axes are kept
    ggplot2::theme_minimal(),
    ggplot2::theme(legend.position = legend.position[1],
                   panel.grid.minor = ggplot2::element_blank(), #element_line(size = 0.05, color="gray96"),
                   panel.grid.major = ggplot2::element_blank(), #element_line(size = 0.05, color="gray96"),
                   strip.text = ggplot2::element_text(face = "bold"), #Titles of facets
                   plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"), #Center titre of graph
                   axis.title.x = ggplot2::element_text(size = 12, hjust = 1),
                   axis.title.y = ggplot2::element_text(size = 12, hjust = 1),
                   text = ggplot2::element_text(family = "sans") #"DejaVu Sans Condensed"
    )
  )
}

# The title of an axis: its number, its percentage of variance, and the name the user gave it in
# `res$axes_names`, in the language in effect.
#' @keywords internal
#' @noRd
axis_title <- function(res, a) {
  pct <- gda_num(round(eig_table(res)[a, 2], 1), gda_resolve_lang(NULL))
  nm  <- res$axes_names[a]
  if (length(nm) == 1 && !is.na(nm) && nzchar(nm)) {
    gettextf("Axe %s (%s%%): %s", a, pct, nm)
  } else {
    gettextf("Axe %s (%s%%)", a, pct)
  }
}

#' Light Material palette for MCA points
#'
#' @return A character vector of color codes, with color names.
#' @export
#'
#' @examples material_colors_light()
material_colors_light <- function() {
  c(    # Material colors :
    "Deep purple 300" = "#9575cd", #"#7e57c2",
    "Orange 700"      = "#f57c00",
    "Light green 600" = "#7cb342",

    "Teal 400"        = "#26a69a",
    "Red 700"         = "#d32f2f",
    "Lime 800"        = "#9e9d24",

    #"Jaune 800"       = "#f9a825",  #reserved for hover effect
    "Brown 400"       = "#8d6e63",
    "Purple 300"      = "#ba68c8",

    "Pink 300"        = "#f06292",
    "Green 800"       = "#388e3c",
    "Blue 400"        = "#42a5f5",

    "Blue Grey 500"   = "#607d8b"
  )
}

#' Dark Material palette for MCA level names
#'
#' @return A character vector of color codes, with color names.
#' @export
#'
#' @examples material_colors_dark()
material_colors_dark <- function() {
  c(
    "Deep purple 300"  =    "#65499c", #"#4d2c91",
    "Orange 700"       =    "#bb4d00",
    "Light green 600"  =    "#4b830d",

    "Teal 400"         =    "#00766c",
    "Red 700"          =    "#9a0007",
    "Lime 800"         =    "#6c6f00",

    #"Jaune 800"        =    "#c17900",  #reserved for hover effect
    "Brown 400"        =    "#5f4339",
    "Purple 300"       =    "#883997",

    "Pink 300"         =    "#ba2d65",
    "Green 800"        =    "#00600f",
    "Blue 400"         =    "#0077c2",

    "Blue Grey 500"    =    "#34515e"
  )
}



#' Make a graph interactive
#' @param plot The graph, made with \code{\link{ggfacto}} (or \code{\link{ggmca}},
#' \code{\link{ggca}}, \code{\link{ggpca}}, \code{\link{ggpca_cor_circle}}), with or without
#' \pkg{ggplot2} elements added with \code{+}. A graph that is already interactive is returned as it
#' is.
#' @param width The width of the page the graph is laid out on, in centimeters: 21 by default, as
#' \code{\link{ggsave2}()}'s image. The widget then fills the width of its window or frame, text
#' and points included, so a larger \code{width} makes them smaller on screen.
#' @param height The height in centimeters. By default, the graph's own ratio of height to width.
#' @param keep_ratio By default, the height is forced based of the relative
#' size of the MCA's axes. Set to \code{FALSE} to avoid this behavior.
#' @param savewidget Should the html widget be saved on disk ? The file is standalone:
#' one single \code{.html} carrying its own JavaScript, ready to be sent to someone, or shown
#' in an \code{<iframe>}: the graph fills the window or the frame it is opened in.
#' @param dir If saved as file, the directory in which to save the html widget.
#' Default to temporary directory. Set global option \code{"ggfacto.export_dir"}
#' with \code{\link[base:options]{options}} to change default directory.
#' @param open Should the resulting file be opened at once, in the browser ?
#' @param name The name of the file to save.
#' @param replace Replace file ? By default, number added to find a new name.
#' @param toggles Show the buttons that hide and show again the active variables, the supplementary
#' variables, the points of the cloud or the clusters (with their tooltips), and the button that
#' switches the tooltips between click and hover?
#' @param tooltips When a tooltip shows: \code{"click"} (the default), on a click on an element,
#' while the pointer stays on it, so the graph can be read without a tooltip at every move; or
#' \code{"hover"}, as soon as the pointer is on an element. Set it once for a session or a document
#' with \code{options(ggfacto.tooltips = "hover")}, which \code{ggfacto(interactive = TRUE)} follows
#' too. The button of the graph switches it.
#' @param ... Additional arguments to pass to \code{\link[ggiraph:girafe]{girafe}} and
#' \code{\link[ggiraph:dsvg]{dsvg}}. The widget embeds the Liberation Sans font alone;
#' \code{font_set} (see \code{\link[gdtools:font_set]{gdtools::font_set()}}) embeds others.
#' @param iframe,pixel_width Deprecated and ignored: the widget sizes itself.
#'
#' @return An html plot, of class \code{ggfacto_widget}. In a \pkg{knitr} document,
#' setting option \code{"ggfacto.widget_dir"} writes it to its own file and embeds an
#' \code{<iframe>} instead of the widget itself: see \link{ggfacto_widget}.
#' @export
#'
# @examples
ggi <- function(plot = ggplot2::last_plot(),
                width = NULL, height = NULL, keep_ratio = TRUE,
                savewidget = FALSE, dir = NULL, name = "Plot", replace = FALSE,
                open = rlang::is_interactive(), toggles = TRUE,
                tooltips = getOption("ggfacto.tooltips", "click"), ..., iframe, pixel_width
) {
  if (!missing(iframe) || !missing(pixel_width)) deprecated_notice(
    "ggi::iframe", "ggi(iframe =, pixel_width =) are deprecated and ignored.")

  # DESIGN: a widget passes through, so `ggpca_cor_circle(interactive = TRUE) |> ggi()` and a
  #   second ggi() cost nothing; it can still be saved.
  tooltips <- match.arg(tooltips, c("click", "hover"))
  widget <- if (inherits(plot, "htmlwidget")) plot else girafe_widget(plot, width, height,
                                                                        keep_ratio, toggles,
                                                                        tooltips, ...)

  if (savewidget == FALSE) {
    return(widget)

  } else {
    path <- plot_path(dir = dir, name = name, extension = "html", replace = replace)

    # WARNING: saved from its own directory: saveWidget() writes its `<name>_files` library beside
    #   the file but unlinks it relative to the working directory, and would leave it behind.
    withr::with_dir(dirname(path), htmlwidgets::saveWidget(fill_page(widget), basename(path),
                                                           selfcontained = TRUE, title = name))

    if (isTRUE(open)) open_file(path)

    return(invisible(widget))
  }
}



# The hover colours of every widget: the gold of the course's exercise targets (txtheme's
# `.resultat`) on the marks, so a hovered level and a chosen target read as the same mark, and a
# deeper gold for a text, which the marks' 2:1 on white leaves pale (the maintainer's choice).
#' @keywords internal
#' @noRd
hover_gold <- function() "#e6ae02"

#' @keywords internal
#' @noRd
hover_gold_text <- function() "#ce9c03"

# What a hover does: the marks (a point, a line, a box's border) turn gold and PULSE, so what goes
# together shows at once; a text turns a deeper gold and bold, never pulses -- it must stay legible
# -- and takes a white halo (`paint-order: stroke`), which lifts it off a line passing under it, and
# a pulsing underline (underline_on_hover()). `line` and `area` add declarations to their rule.
# WARNING: no rule sets a FILL but on what is a filled mark (a point): the generic rule reaches every
#   element, and a fill there painted the area under an open path (an ordered variable's dotted
#   line) and a cluster label's box, which then swallowed its text.
# WARNING: an element's own css (ggiraph's `hover_css`, given to a layer) is scoped by its HOVER ID,
#   not by its layer: every element of the id takes it, the labels of a variable as well as the
#   line joining them. So a layer's own css is this whole set, with its additions -- an untyped
#   rule outlined the variable's labels in thick gold.
#' @keywords internal
#' @noRd
hover_css <- function(line = "", area = "") {
  g <- hover_gold()
  ggiraph::girafe_css(
    str_c("stroke:", g, ";"),
    text  = str_c("fill:", hover_gold_text(), ";stroke:#ffffff;stroke-width:3px;",
                  "stroke-opacity:0.95;stroke-linejoin:round;paint-order:stroke;font-weight:bold;"),
    point = str_c("fill:", g, ";stroke:", g, ";stroke-width:1px;", hover_pulse()),
    line  = str_c("stroke:", g, ";fill:none;", hover_pulse(), line),
    area  = str_c("stroke:", g, ";", hover_pulse(), area))
}

# The one pulse, its keyframes in pulse_on_hover(): slow and of low contrast, nothing that flashes;
# slower still under the system's "reduce motion".
# WARNING: its period is ONE custom property, `--ggpulse`, set on the svg (pulse_on_hover()): every
#   animated element -- a hovered mark, an underline, a revealed projection -- reads it. A period
#   set element by element drifted: the "reduce motion" rule slowed the hovered marks and missed the
#   revealed projections, which pulsed twice as fast as their arrow.
#' @keywords internal
#' @noRd
hover_pulse <- function() "animation:ggpulse var(--ggpulse, 0.6s) ease-in-out infinite;"

# The girafe of a ggplot, sized from its own ratio when it has one. Render hints are attributes set
# by the graph builders; a plain ggplot carries none, so every read tolerates NULL.
# DESIGN: `font_set` embeds Liberation Sans alone, the one family theme_facto() draws with, where
#   ggiraph's default embeds sans, serif, mono and symbol: 3.6 MB for a standalone widget instead of
#   9.2 MB. `ggi(font_set =)` passes another through `...`.
#' @keywords internal
#' @noRd
girafe_widget <- function(plot, width, height, keep_ratio, toggles = TRUE, tooltips = "click",
                          font_set = gdtools::font_set(sans = gdtools::font_liberation("sans")),
                          ...) {
  css_hover <- attr(plot, "css_hover", exact = TRUE)
  if (is.null(css_hover)) css_hover <- hover_css()
  css_tooltip <- attr(plot, "css_tooltip", exact = TRUE)
  if (is.null(css_tooltip)) {
    # DESIGN: `white-space:nowrap` -- a tooltip keeps its full width near the right edge, where it
    #   was squeezed into the space left and its lines wrapped; at full width, ggiraph measures it
    #   and places it to the left of the pointer instead.
    # DESIGN: `font-size:0.85em` -- a tooltip of fifteen questions is long, and the page's own size
    #   made it taller than a laptop screen.
    css_tooltip <- str_c("color:#000000;text-align:right;padding:4px 6px;border-radius:5px;",
                         "background-color:#eeeeee;white-space:nowrap;font-size:0.85em;")
  }

  # DESIGN: the widget is laid out on the page ggsave2() draws its image on, 21 cm, whatever the
  #   device: a text of `text_size` mm then reads on screen at mm x container / page, as an image of
  #   the same width does, and ggrepel places the labels as in the image. dev.size() -- 7 in in
  #   knitr, the size of the Plots pane in a session -- made the same text 1.4 times larger in the
  #   widget than in the course's 10 in images, and the layout depend on the pane.
  width <- (if (is.null(width)) page_width_cm() else width) / 2.54
  ratio <- attr(plot, "height_width_ratio", exact = TRUE)
  height <- if (keep_ratio && !is.null(ratio)) {
    width * ratio
  } else if (is.null(height)) {
    width / 1.418919
  } else {
    height / 2.54
  }

  widget <- ggiraph::girafe(ggobj = plot, width_svg = width, height_svg = height,
                            font_set = font_set, ...) |>
    ggiraph::girafe_options(ggiraph::opts_tooltip(css = css_tooltip),
                            ggiraph::opts_hover(css = css_hover))
  widget$x$html <- pulse_on_hover(tooltip_ink(reveal_on_hover(role_tags(zero_strokes(
    widget$x$html)))))
  widget <- htmlwidgets::onRender(widget, underline_js())
  names <- attr(plot, "ggfacto_toggles", exact = TRUE)
  # DESIGN: the script runs on every graph of ggfacto, buttons or not: it carries the tooltips'
  #   mode, clicks by default (`tooltips`), so a cloud can be read without a tooltip unfolding at
  #   every move; a plain ggplot keeps ggiraph's hover.
  if (!is.null(names)) {
    widget <- htmlwidgets::onRender(widget, toggles_js(), data = c(
      as.list(names), list(bar = isTRUE(toggles), tip_mode = tooltips)))
  }
  as_ggfacto_widget(widget, ratio = height / width)
}



#' Save a plot as image
#' @param plot The plot, created with \pkg{ggplot2}.
#' @param xt The extension, i.e. the file format (\code{"png"}, \code{"svg"}, \code{"pdf"}...).
#' An extension written in \code{name} wins.
#' @param dpi The resolution.
#' @param width The width in centimeters.
#' @param height The height in centimeters. By default, the graph's own ratio of height to width
#' (the axes keep the same scale), or \code{width / 1.42} for a plain ggplot.
#' @param scale Multiplies the size of the text and the marks relative to the page, as in
#' \code{\link[ggplot2:ggsave]{ggsave()}}: above 1, everything looks smaller.
#' @param dir The directory in which to save the file, created if needed. Default to the
#' temporary directory: write \code{dir = getwd()} for the working directory, or set
#' global option \code{"ggfacto.export_dir"} with \code{\link[base:options]{options}}.
#' @param open Should the file be opened at once, in the system's image viewer, from which it
#' can be copied into a word processor ?
#' @param name The name of the file to save, with or without its extension.
#' @param replace Replace file ? By default, number added to find a new name.
#'
#' @return The plot, invisibly. Creates a file as a side effect, and prints its path.
#' @export
#'
ggsave2 <- function(plot = ggplot2::last_plot(),
                    dir = NULL, name = "Plot", xt = "png", dpi = 600,
                    width = 21, height, scale = 1,
                    replace = FALSE, open = rlang::is_interactive()) {

  if (missing(height)) {
    if (!is.null(attr(plot, "height_width_ratio", exact = TRUE))) {
      height <- width * attr(plot, "height_width_ratio", exact = TRUE)
    } else {
      height <- width / 1.418919
    }
  }

  path <- plot_path(dir = dir, name = name, extension = xt, replace = replace)

  ggplot2::ggsave(path, plot = plot, height = height, width = width, units = "cm",
                  scale = scale, dpi = dpi)

  if (isTRUE(open)) open_file(path)

  invisible(plot)
}





# The path a graph is saved at: `name` in `dir`, with the extension `name` carries, else
# `extension`; without `replace`, a number is added until the name is free.
# DESIGN: only the NAME loses its extension -- a directory may hold dots (`dir = "."`,
#   `C:/Users/jean.dupont`), and a name's own extension (`"plan.svg"`) wins over `xt`.
#' @keywords internal
#' @noRd
plot_path <- function(dir = NULL, name = "Plot", extension = "png", replace = FALSE) {
  if (is.null(dir)) dir <- getOption("ggfacto.export_dir", tempdir())
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  name <- basename(name)
  if (nzchar(tools::file_ext(name))) extension <- tools::file_ext(name)
  stem <- file.path(dir, tools::file_path_sans_ext(name))
  path <- str_c(stem, ".", extension)
  i <- 0L
  while (!replace && file.exists(path)) {
    i <- i + 1L
    path <- str_c(stem, i, ".", extension)
  }
  writeLines(path)
  path
}

# Opens a saved file where its reader is: the system's image viewer or browser, from which a graph
# is copied into a word processor. file.show() is a text pager, which showed an html file's source.
#' @keywords internal
#' @noRd
open_file <- function(path) {
  if (.Platform$OS.type == "windows") get("shell.exec", envir = baseenv())(path)
  else utils::browseURL(path)
}

# WARNING: an element shown only while another is hovered (a PCA vector's projections) must carry no
#   hover id, or ggiraph lets it catch the pointer and passing near it lights its vector. It is drawn
#   transparent with the id `reveal-<id>`, turned here into a plain attribute, and a stylesheet shows
#   it while an element of hover id <id> is hovered (css :has(), which every current browser reads).
#' @keywords internal
#' @noRd
reveal_on_hover <- function(svg) {
  ids <- unique(regmatches(svg, gregexpr("(?<=data-id='reveal-)[^']+(?=')", svg, perl = TRUE))[[1]])
  if (length(ids) == 0) return(svg)
  svgid <- regmatches(svg, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", svg, perl = TRUE))
  svg   <- gsub("data-id='reveal-([^']+)'", "data-reveal='\\1'", svg)
  shown <- paste0("#", svgid, ":has([data-id='", ids, "'].hover_data_", svgid, ") ")
  # shown, and the projection lines pulse with their arrow -- in this rule alone: an animation of
  # the opacity anywhere else would win over the hidden state, and they would pulse at rest
  rules <- paste0(shown, "[data-reveal='", ids, "'] { stroke-opacity:1; fill-opacity:1; }\n",
                  shown, "line[data-reveal='", ids, "'] { ", hover_pulse(), " }", collapse = "\n")
  # the revealed elements wear the hover's colours, as a hovered arrow and its label do; a
  # coordinate's box is light, its border gold, so its text stays legible
  style <- paste0("<style>[data-reveal] { pointer-events:none; fill-opacity:0; stroke-opacity:0; }\n",
                  "line[data-reveal] { stroke:", hover_gold(), " !important; }\n",
                  "polygon[data-reveal] { fill:#fff8e1 !important; stroke:", hover_gold(),
                  " !important; stroke-width:1px; }\n",
                  "text[data-reveal] { fill:", hover_gold_text(), " !important; font-weight:bold; }\n",
                  rules,
                  "</style>")
  sub("(<svg [^>]*>)", paste0("\\1", style), svg)
}

# The stylesheet a widget carries: its tooltips' (ggiraph's tooltip div is classed
#   `tooltip_<svg id>`), and its lines'. A <style> in an svg is global, so each rule is scoped.
# WARNING: ggiraph gives every element with an id `pointer-events: all`, so an open line -- an
#   ordered variable's, an ellipse, a PCA arrow -- caught the pointer over the whole area its points
#   enclose, and hid what lies under it. A hoverable line answers on its stroke alone
#   (`visibleStroke`); a revealed projection has no `data-id` and keeps its `pointer-events:none`.
# WARNING: a tooltip's bold text inherits its colour -- a graded cell is `<font color><b>`, and a
#   host page's own rule on `b` (bootstrap's `strong, b`, black, gold in dark mode) otherwise wins
#   over inheritance and blanks every colour. `!important`: bootstrap's dark-mode rule is the more
#   specific.
# DESIGN: a tooltip body is a table (`ggt`, R/tooltips.R): the level's name left, its value and
#   its difference right-aligned in tabular figures, so the numbers align in the reading font; a
#   variable is ruled above (`ggs`) and below (`gge`) in thin black, one row or several, a heading row
#   (`ggh`) opens a block, and bold legend cells (`ggl`) name the figure columns, in the levels'
#   font and size. A host page's own table styles (Quarto, bootstrap) are reset.
#' @keywords internal
#' @noRd
tooltip_ink <- function(svg) {
  svgid <- regmatches(svg, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", svg, perl = TRUE))
  if (length(svgid) == 0) return(svg)
  t <- paste0(".tooltip_", svgid)
  style <- paste0(
    "<style>#", svgid, " line[data-id], #", svgid, " polyline[data-id] {",
    " pointer-events:visibleStroke; }\n",
    t, " b, ", t, " strong { color:inherit !important; }\n",
    t, " table.ggt { border-collapse:collapse; margin:0 0 0 auto; width:auto; font-size:inherit;",
    " background:none; border:none; }\n",
    t, " .ggt td { padding:0 0 0 .6em; border:none; white-space:nowrap; text-align:right;",
    " font-variant-numeric:tabular-nums; line-height:1.3; background:none; }\n",
    t, " .ggt td:first-child { padding-left:0; text-align:left; }\n",
    t, " .ggt tr.ggs td { border-top:1px solid #000; }\n",
    t, " .ggt tr.gge td { border-bottom:1px solid #000; }\n",
    t, " .ggt tr.ggh td { padding-top:.5em; text-align:left; }\n",
    t, " .ggt tr:first-child.ggh td { padding-top:.2em; }\n",
    t, " .ggt td.ggl, ", t, " .ggt tr.ggh td.ggl { font-weight:bold; text-align:right;",
    " vertical-align:bottom; }</style>")
  sub("(<svg [^>]*>)", paste0("\\1", style), svg)
}

# The pulse of a hovered mark, and the underline of a hovered text. underline_js() draws, under
# each text of a hover id, a line measured on the text once laid out (getBBox()), hidden; a rule per
# id shows it while an element of that id is hovered (css :has(), as reveal_on_hover() does), and
# it pulses with the marks, both starting at the hover.
# DESIGN: an underline takes no room around a text -- ggrepel placed the labels, and a box drawn
#   around each would cross its neighbours' -- and the text itself never moves nor pulses.
# WARNING: nothing the pulse animates may be `!important`: an important declaration wins over an
#   animation, which then never shows.
# DESIGN: the system's "reduce motion" SLOWS the pulse (1.2s, twice its period), and does not stop it: the preference
#   is about movement, and a pulse of opacity moves nothing; stopped, it hid the very grouping the
#   hover shows from whoever had turned Windows' animation effects off (the maintainer, measured).
#' @keywords internal
#' @noRd
pulse_on_hover <- function(svg) {
  svgid <- regmatches(svg, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", svg, perl = TRUE))
  if (length(svgid) == 0) return(svg)
  ids <- unique(regmatches(svg, gregexpr("(?<=<text )[^>]*?data-id='\\K[^']+", svg,
                                         perl = TRUE))[[1]])
  h <- paste0("hover_data_", svgid)
  rules <- paste0("#", svgid, ":has([data-id='", ids, "'].", h, ") [data-under='", ids,
                  "'] { visibility:visible; ", hover_pulse(), " }", collapse = "\n")
  style <- paste0(
    "<style>@keyframes ggpulse { 0%, 100% { stroke-opacity:1; } 50% { stroke-opacity:0.3; } }\n",
    "#", svgid, " { --ggpulse:0.6s; }\n",
    "#", svgid, " .gg-under { visibility:hidden; pointer-events:none; stroke:", hover_gold(), ";",
    " stroke-width:1.3px; }\n", if (length(ids)) paste0(rules, "\n"),
    "@media (prefers-reduced-motion: reduce) { #", svgid, " { --ggpulse:1.2s; } }</style>")
  sub("(<svg [^>]*>)", paste0("\\1", style), svg)
}

# The browser half of pulse_on_hover(): an underline under each text that has a hover id, measured
# in bold (a hovered text turns bold, and wider), once the widget's embedded font is loaded. A label in a box -- a cluster's -- has its border
# to pulse, and none. Run once per widget, by htmlwidgets::onRender().
#' @keywords internal
#' @noRd
underline_js <- function() "function(el) {
  var svg = el.querySelector('svg');
  if (!svg || svg.querySelector('.gg-under')) return;
  var NS = 'http://www.w3.org/2000/svg';
  var fonts = document.fonts && document.fonts.ready ? document.fonts.ready : Promise.resolve();
  fonts.then(function() { svg.querySelectorAll('text[data-id]').forEach(function(t) {
    var id = t.getAttribute('data-id'), p = t.previousElementSibling;
    if (p && p.tagName === 'polygon' && p.getAttribute('data-id') === id) return;
    var fw = t.style.fontWeight;
    t.style.fontWeight = 'bold';
    var b = t.getBBox();
    t.style.fontWeight = fw;
    var y = b.y + b.height + 0.8, u = document.createElementNS(NS, 'line');
    u.setAttribute('x1', b.x); u.setAttribute('x2', b.x + b.width);
    u.setAttribute('y1', y); u.setAttribute('y2', y);
    u.setAttribute('class', 'gg-under');
    u.setAttribute('data-under', id);
    if (t.hasAttribute('data-ggrole')) u.setAttribute('data-ggrole', t.getAttribute('data-ggrole'));
    t.parentNode.insertBefore(u, t);
  }); });
}"

# WARNING: ggiraph's device writes no `stroke-width` on an element whose stroke is 0 -- and SVG's
#   default is 1: a clustered point (`stroke = 0`) took a 1-unit contour at the point's opacity,
#   larger and more saturated than in the image (svglite writes `stroke-width: 0.00`). Every element
#   that has a stroke and no width gets its 0 back; a width of 1 is written, so nothing else moves.
#   A hovered point's css gives it a contour of its own, which pulses (hover_css()).
#' @keywords internal
#' @noRd
zero_strokes <- function(svg) {
  m <- gregexpr("<(circle|line|polyline|polygon|path|rect) [^>]*>", svg, perl = TRUE)
  regmatches(svg, m) <- lapply(regmatches(svg, m), function(tag) {
    bare <- grepl(" stroke='", tag, fixed = TRUE) & !grepl("stroke-width=", tag, fixed = TRUE)
    tag[bare] <- sub(" stroke='", " stroke-width='0' stroke='", tag[bare], fixed = TRUE)
    tag
  })
  svg
}

# The width of the page a graph is laid out on, in cm: ggsave2()'s image and ggi()'s widget alike.
#' @keywords internal
#' @noRd
page_width_cm <- function() 21

# Writes the role each element carries in its hover id (role_id(), `ggr-<role>-<id>`) as an
# attribute of its own, `data-ggrole`, and leaves the bare hover id everywhere the svg names it --
# the elements and a layer's own hover css -- so ggiraph lights a variable's elements together, as
# before. A stylesheet hides a role while the svg carries the class `ggoff-<role>`, which the
# buttons of toggles_js() switch.
# WARNING: `display:none`, never `visibility`: ggiraph gives every element with an id
#   `pointer-events: all`, which catches the pointer through `visibility:hidden` -- a hidden level
#   would still light up and show its tooltip. Out of the rendering, it does neither.
#' @keywords internal
#' @noRd
role_tags <- function(svg) {
  if (!grepl("ggr-", svg, fixed = TRUE)) return(svg)
  svg <- gsub("data-id='(reveal-)?ggr-([a-z]+)-([^']+)'", "data-id='\\1\\3' data-ggrole='\\2'", svg)
  svg <- gsub("ggr-[a-z]+-", "", svg)
  svgid <- regmatches(svg, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", svg, perl = TRUE))
  if (length(svgid) == 0) return(svg)
  roles <- c("profiles", "active", "sup", "clust")
  style <- paste0("<style>", paste0("#", svgid, ".ggoff-", roles, " [data-ggrole='", roles,
                                    "'] { display:none !important; }", collapse = "\n"),
                  "</style>")
  sub("(<svg [^>]*>)", paste0("\\1", style), svg)
}

# The look of the buttons, the course's clickable plans' (webex.css): a role shown is CHOSEN, gold
# as a chosen target; a role hidden is a target still to choose, blue (txtheme's light blue) in a
# dashed border; a hovered or focused button pulses its border, as a hovered target does. Opaque
# fills: the bar sits over the panel, and a point under a translucent one blurred its words.
# DESIGN: the tooltips' switch is a MODE, not a role to show: a round button set apart from the
#   filters, a bubble alone, blue in a solid border -- outlined at click, filled at hover (tooltips
#   that come by themselves) -- where a gold button reads as "this is shown".
# WARNING: inserted in a JavaScript string between single quotes: no quote of either kind here.
#' @keywords internal
#' @noRd
toggles_css <- function() paste0(
  ".gg-toggles { position:absolute; z-index:3; display:flex; flex-wrap:wrap; gap:4px;",
  " max-width:calc(100% - 8px); }",
  " .gg-toggles button { margin:0; padding:2px 9px; border-radius:1em; cursor:pointer;",
  " font:600 12px/1.25 system-ui, -apple-system, Arial, sans-serif; letter-spacing:normal;",
  " text-transform:none; box-shadow:none; }",
  " .gg-toggles button[aria-pressed=true] { border:2px solid ", hover_gold(), ";",
  " background:#f8e7b3; color:#5c4400; }",
  " .gg-toggles button[aria-pressed=false] { border:2px dashed #2c5d8f; background:#eaeff4;",
  " color:#2c5d8f; }",
  " @keyframes gg-tog-or { 0%, 100% { border-color:rgba(230, 174, 2, 1); }",
  " 50% { border-color:rgba(230, 174, 2, 0.3); } }",
  " @keyframes gg-tog-bleu { 0%, 100% { border-color:rgba(44, 93, 143, 1); }",
  " 50% { border-color:rgba(44, 93, 143, 0.3); } }",
  " .gg-toggles button[aria-pressed=true]:hover, .gg-toggles button[aria-pressed=true]:focus-visible",
  " { animation:gg-tog-or 0.6s ease-in-out infinite; }",
  " .gg-toggles button[aria-pressed=false]:hover, .gg-toggles button[aria-pressed=false]:focus-visible",
  " { animation:gg-tog-bleu 0.6s ease-in-out infinite; }",
  " .gg-toggles button.gg-tipbtn { margin-left:12px; padding:2px 7px; border:2px solid #2c5d8f;",
  " background:#ffffff; color:#2c5d8f; line-height:0; }",
  " .gg-toggles button.gg-tipbtn:first-child { margin-left:0; }",
  " .gg-toggles button.gg-tipbtn[aria-pressed=true] { background:#2c5d8f; color:#ffffff; }",
  " .gg-tipbtn svg { width:15px; height:15px; fill:none; stroke:currentColor; stroke-width:1.6;",
  " stroke-linejoin:round; }",
  " .gg-tipbtn[aria-pressed=true] svg { fill:currentColor; }",
  " .gg-toggles button.gg-tipbtn:hover, .gg-toggles button.gg-tipbtn:focus-visible",
  " { animation:gg-tog-bleu 0.6s ease-in-out infinite; }",
  " @media (prefers-reduced-motion: reduce) { .gg-toggles button { animation-duration:1.2s !important; } }")

# The buttons that hide a role and show it again, one per role the graph draws, none for a single
# role, in the order a reading takes -- active variables, supplementary ones, the cloud, the
# clusters: a bar of our own in the top left corner of the panel (the y axis's title is above it),
# outside ggiraph's toolbar, whose internals change between versions. It sits in the svg's own box,
# which is as tall as the graph, where a widget's box can be shorter (a page saved without
# fill_page()). Its stylesheet (toggles_css()) is added once to the page. `data` names the buttons, in the graph's language. Run once
# per widget, by htmlwidgets::onRender(), after underline_js().
#' @keywords internal
#' @noRd
# WARNING: a ggrepel segment has no hover id (ggiraph gives its attributes to a label's text and box
#   alone), and ggrepel draws ALL the segments of a layer before all its labels, so a segment is not
#   next to its label. Each solid line of the untagged run that precedes a layer's labels takes the
#   role of the label of its own colour whose box its label end touches (the end away from its
#   arrowhead, the polyline after it, which takes the same role); the axes, dashed, never do.
# WARNING: measured once the fonts are loaded (`document.fonts.ready`): the widget's own font is
#   embedded and loads after the first render, and a label measured in the fallback font missed
#   its segment by a few pixels on a dense MCA.
toggles_js <- function() paste0("function(el, x, data) {
  var toggles_css = '", toggles_css(), "';
  var svg = el.querySelector('svg');
  if (!svg || !data || el.querySelector('.gg-toggles')) return;
  var ink = function(c) { return (c || '#000000').toLowerCase(); };
  var free = function(e) {
    return /^(line|polyline)$/.test(e.tagName) && !e.hasAttribute('data-id') &&
      !e.hasAttribute('data-reveal') && !e.classList.contains('gg-under');
  };
  var gap = function(px, py, b) {
    var dx = Math.max(b.x - px, 0, px - b.x - b.width);
    var dy = Math.max(b.y - py, 0, py - b.y - b.height);
    return Math.sqrt(dx * dx + dy * dy);
  };
  var fonts = document.fonts && document.fonts.ready ? document.fonts.ready : Promise.resolve();
  fonts.then(function() { svg.querySelectorAll('g').forEach(function(g) {
    var c = Array.prototype.slice.call(g.children), i = 0;
    while (i < c.length) {
      var run = [];
      while (i < c.length && free(c[i])) { run.push(c[i]); i++; }
      if (!run.length) { i++; continue; }
      var labs = [];
      for (var j = i; j < c.length; j++) {
        var e = c[j];
        if (e.classList.contains('gg-under')) continue;
        if (!e.hasAttribute('data-ggrole') || !/^(text|polygon|rect)$/.test(e.tagName)) break;
        if (e.tagName === 'text') labs.push({ role: e.getAttribute('data-ggrole'),
          ink: ink(e.getAttribute('fill')), box: e.getBBox() });
      }
      var last = null;
      run.forEach(function(s) {
        if (s.tagName === 'polyline') {
          if (last) s.setAttribute('data-ggrole', last);
          return;
        }
        last = null;
        if (s.getAttribute('stroke-dasharray')) return;
        var x1 = +s.getAttribute('x1'), y1 = +s.getAttribute('y1'),
            x2 = +s.getAttribute('x2'), y2 = +s.getAttribute('y2'), best = null, bd = Infinity;
        // the label's end: the one away from the arrowhead, when the polyline after it is one
        var head = s.nextElementSibling, ends = [[x1, y1], [x2, y2]];
        if (head && head.tagName === 'polyline' && free(head) && head.points &&
            head.points.numberOfItems > 1) {
          var tip = head.points.getItem(1),
              d1 = Math.hypot(x1 - tip.x, y1 - tip.y), d2 = Math.hypot(x2 - tip.x, y2 - tip.y);
          ends = [d1 > d2 ? [x1, y1] : [x2, y2]];
        }
        labs.forEach(function(l) {
          if (l.ink !== ink(s.getAttribute('stroke'))) return;
          var d = Math.min.apply(null, ends.map(function(e) { return gap(e[0], e[1], l.box); }));
          if (d < bd) { bd = d; best = l; }
        });
        if (best && bd <= Math.max(4, 0.6 * best.box.height)) {
          s.setAttribute('data-ggrole', best.role);
          last = best.role;
        }
      });
    }
  }); });
  var roles = ['active', 'sup', 'profiles', 'clust'].filter(function(r) {
    return data[r] && svg.querySelector('[data-ggrole=\"' + r + '\"]');
  });
  var sid = svg.id, tips = !!(data.tip_hover && svg.querySelector('[title]')),
      showBar = data.bar !== false;
  if (!tips && (!showBar || roles.length < 2)) return;
  if (!document.getElementById('gg-toggles-css')) {
    var css = document.createElement('style');
    css.id = 'gg-toggles-css';
    css.textContent = toggles_css;
    document.head.appendChild(css);
  }
  var bar = document.createElement('div');
  bar.className = 'gg-toggles';
  bar.setAttribute('role', 'group');
  if (showBar && roles.length >= 2) roles.forEach(function(r) {
    var b = document.createElement('button');
    b.type = 'button';
    b.textContent = data[r];
    b.setAttribute('aria-pressed', 'true');
    b.addEventListener('click', function() {
      var off = svg.classList.toggle('ggoff-' + r);
      b.setAttribute('aria-pressed', off ? 'false' : 'true');
    });
    bar.appendChild(b);
  });
  // The tooltips at a click only (the default, `tip_mode`) or at hover (ggiraph's way): one round
  // button, a bubble, outlined for the click, filled for the hover; its title says the mode and
  // what a click does. ggiraph
  // fills and places its tooltip at hover whatever the mode: a class on the body hides it
  // (`visibility`, which its opacity fade leaves alone), and a click on an element shows it until
  // the pointer leaves the element. Its one handle is its class, `tooltip_<svg id>`, which
  // tooltip_ink() styles too.
  // WARNING: ggiraph clears its tooltip on `pointerdown`, the start of any click: in click mode, a
  //   listener capturing on the document stops a pointerdown aimed at the graph before it reaches
  //   ggiraph; the click itself, and the hover's gold, do not depend on it.
  if (tips) {
    var st = document.createElement('style');
    st.textContent = 'body.ggtip-click-' + sid + ' .tooltip_' + sid +
      ' { visibility:hidden !important; } body.ggtip-click-' + sid + '.ggtip-open-' + sid +
      ' .tooltip_' + sid + ' { visibility:visible !important; }';
    document.head.appendChild(st);
    var tb = document.createElement('button'), cls = document.body.classList, opened = null;
    tb.type = 'button';
    tb.className = 'gg-tipbtn';
    var NS = 'http://www.w3.org/2000/svg', ic = document.createElementNS(NS, 'svg'),
        pa = document.createElementNS(NS, 'path');
    ic.setAttribute('viewBox', '0 0 16 16');
    ic.setAttribute('aria-hidden', 'true');
    pa.setAttribute('d', 'M2.5 2.5h11a1 1 0 0 1 1 1v6.5a1 1 0 0 1-1 1H7.5l-3.5 3v-3H2.5a1 1 0 0 1-1-1V3.5a1 1 0 0 1 1-1z');
    ic.appendChild(pa);
    tb.appendChild(ic);
    var clicking = function() { return cls.contains('ggtip-click-' + sid); };
    var close = function() { opened = null; cls.remove('ggtip-open-' + sid); };
    var show = function() {
      var c = clicking();
      tb.setAttribute('aria-pressed', c ? 'false' : 'true');
      tb.title = c ? data.tip_click : data.tip_hover;
      tb.setAttribute('aria-label', tb.title);
    };
    tb.addEventListener('click', function() {
      cls.toggle('ggtip-click-' + sid);
      close();
      show();
    });
    if (data.tip_mode !== 'hover') cls.add('ggtip-click-' + sid);
    show();
    if (showBar) bar.appendChild(tb);
    document.addEventListener('pointerdown', function(ev) {
      if (clicking() && svg.contains(ev.target)) ev.stopPropagation();
    }, true);
    svg.addEventListener('click', function(ev) {
      var t = ev.target.closest && ev.target.closest('[title]');
      if (!t || !clicking()) return;
      opened = t;
      cls.add('ggtip-open-' + sid);
    });
    svg.addEventListener('mouseover', function(ev) {
      if (opened && opened !== ev.target && !opened.contains(ev.target)) close();
    });
    svg.addEventListener('mouseleave', close);
  }
  if (!bar.children.length) return;
  // in the top left corner of the panel, read in pixels on the svg as laid out, so the bar keeps
  // it when the widget rescales or ggiraph's fullscreen moves the svg into a letterboxed modal
  var g = (svg.querySelector('[data-ggrole]') || svg.querySelector('[data-id]'));
  g = g && g.closest('g[clip-path]');
  var m = g && /#([^)'\"]+)/.exec(g.getAttribute('clip-path')),
      clip = m && document.getElementById(m[1]),
      r = clip && clip.querySelector('rect');
  var place = function() {
    var host = svg.parentNode;
    if (!host) return;
    if (getComputedStyle(host).position === 'static') host.style.position = 'relative';
    if (bar.parentNode !== host) host.appendChild(bar);
    var ctm = svg.getScreenCTM(), hb = host.getBoundingClientRect(), sb = svg.getBoundingClientRect(),
        x0 = sb.left - hb.left, x1 = sb.right - hb.left, y0 = sb.top - hb.top;
    if (r && ctm) {
      x0 = ctm.a * r.x.baseVal.value + ctm.e - hb.left;
      x1 = ctm.a * (r.x.baseVal.value + r.width.baseVal.value) + ctm.e - hb.left;
      y0 = ctm.d * r.y.baseVal.value + ctm.f - hb.top;
    }
    bar.style.left = Math.max(0, x0 + host.scrollLeft + 4) + 'px';
    bar.style.top  = Math.max(0, y0 + host.scrollTop + 4) + 'px';
    bar.style.maxWidth = Math.max(80, x1 - x0 - 8) + 'px';
  };
  // WARNING: ggiraph's fullscreen is no Fullscreen API: it MOVES the svg into a modal appended to
  //   the body, and back on close. The controls follow it: an observer on the svg's own box, which
  //   loses then regains it.
  var home = svg.parentNode;
  if (window.MutationObserver) new MutationObserver(function() {
    setTimeout(place, 0);
  }).observe(home, { childList: true });
  if (window.ResizeObserver) new ResizeObserver(place).observe(svg);
  window.addEventListener('resize', place);
  place();
}")

# Why this exists: every 2D graph ends here, so that it is a ggplot that knows what it is -- its
# class for knit_print() (R/knit.R), its render hints for ggi() and ggsave2().
# DESIGN: the class is PREPENDED and the hints ride as ATTRIBUTES, which both survive `+`. Never list
#   slots, and never an append(): that flattens the S7 ggplot into a plain list, and ggplot_build(),
#   grid.draw() and so ggsave2() stop dispatching on it. `ratio` is height / width, NULL when the
#   graph has no opinion; `toggles` names the buttons of each role the widget can hide.
#' @keywords internal
#' @noRd
as_ggfacto_plot <- function(p, ratio = NULL, css_hover = NULL, toggles = NULL) {
  if (!is.null(ratio) && (length(ratio) != 1 || !is.finite(ratio) || ratio <= 0)) ratio <- NULL
  attr(p, "height_width_ratio") <- ratio
  if (!is.null(css_hover)) attr(p, "css_hover") <- css_hover
  if (!is.null(toggles)) attr(p, "ggfacto_toggles") <- toggles
  class(p) <- unique(c("ggfacto_plot", class(p)))
  p
}
