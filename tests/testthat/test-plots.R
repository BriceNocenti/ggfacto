# PURPOSE: Check that every graph entry point returns a real, buildable ggplot, and that the render
#   hints it carries survive the round trip into ggi() and ggsave2().
# ROLE: Guards the plot-object seam. ggmca_plot() and ggca() attach css_hover, css_tooltip and
#   height_width_ratio to the returned object; ggi()/ggsave2() read them back.
# KEY CONSTRAINTS:
#   - The hints are ATTRIBUTES. They were list slots bolted on with append(), which flattened the
#     S7 ggplot into a plain list: ggplot_build(), grid.draw() and so ggsave2() stopped dispatching,
#     and print() only drew by accident while dumping the list to stdout. Never reintroduce that.
#   - Every test that draws opens local_null_device() first, or Rscript writes Rplots.pdf into the
#     working directory and R CMD check reports a NOTE.
#   - Assertions stay at the level a user can see -- the object builds, the layers are there, the
#     widget is a girafe, the file is written. ggplot internals are not the contract.
# See: CLAUDE.md section ggfacto architecture > The plot-object seam.

# --- every entry point builds -------------------------------------------------------------------

test_that("the MCA graphs build", {
  local_null_device()
  expect_s3_class(quietly(ggmca(fx_mca(), fx_tea())), "ggplot")
  expect_s3_class(quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC")), "ggplot")
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca(fx_mca(), fx_tea()))))
})

test_that("the teaching graphs build, including on all-binary variables", {
  # ggmca_initial_dims() used to fail outright whenever every active variable was binary -- the
  # ordinary MCA input -- because the x* columns are one per level of a variable group and a
  # battery of yes/no items never produces an x2.
  local_null_device()
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca_initial_dims(fx_mca(), fx_tea()))))
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca_with_base_ref(fx_mca()))))
})

test_that("the teaching graphs build when FactoMineR renames levels (y/n, shared)", {
  local_null_device()
  d <- fx_tea()[1:6]
  d$always    <- factor(ifelse(d$always == "always", "y", "n"))
  d$breakfast <- factor(ifelse(d$breakfast == "breakfast", "yes", "no"))
  d$lunch     <- factor(ifelse(d$lunch == "lunch", "yes", "no"))
  res <- fit_mca(d, 1:6)
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca_initial_dims(res, d))))
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca_with_base_ref(res, d))))
})

test_that("the base reference draws any pair of axes", {
  local_null_device()
  p <- quietly(ggmca_with_base_ref(fx_mca(), axes = c(1, 3)))
  expect_no_error(ggplot2::ggplot_build(p))
  expect_match(p$labels$y, "^Axe 3")
})

test_that("every 2D graph is a ggfacto_plot, and stays one after `+`", {
  local_null_device()
  graphs <- list(quietly(ggmca(fx_mca(), fx_tea())), quietly(ggca(fx_ca())),
                 quietly(ggmca_initial_dims(fx_mca(), fx_tea())),
                 quietly(ggmca_with_base_ref(fx_mca())))
  for (p in graphs) {
    expect_s3_class(p, c("ggfacto_plot", "ggplot"))
    expect_s3_class(p + ggplot2::labs(caption = "c"), "ggfacto_plot")
  }
})

test_that("keep = selects a few variables on both teaching graphs", {
  # `keep` on ggmca_initial_dims() called purrr::keep() unqualified and died with
  # "could not find function keep" -- a hard error on a documented argument.
  local_null_device()
  three <- fx_active()[1:3]
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca_initial_dims(fx_mca(), fx_tea(), keep = three))))
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca_with_base_ref(fx_mca(), keep = three))))
})

test_that("ggca builds", {
  local_null_device()
  expect_s3_class(quietly(ggca(fx_ca())), "ggplot")
  expect_no_error(ggplot2::ggplot_build(quietly(ggca(fx_ca()))))
})

test_that("ggpca_cor_circle returns a ggplot when not interactive, a widget when it is", {
  local_null_device()
  expect_s3_class(quietly(ggpca_cor_circle(fx_pca(), interactive = FALSE)), "ggplot")
  expect_s3_class(quietly(ggpca_cor_circle(fx_pca(), interactive = TRUE)), "girafe")
})

test_that("the text and labels types build on a plain call", {
  local_null_device()
  for (ty in c("text", "labels")) {
    expect_no_error(ggplot2::ggplot_build(quietly(ggmca(fx_mca(), fx_tea(), type = ty))))
  }
})

test_that("type = 'points' builds on a plain call and with a table", {
  # `points` sizes its points by wcount. wcount used to exist only once a tooltip table had been
  # built, so the plain call failed; it is now derived from the column margin on every path.
  local_null_device()
  expect_no_error(ggplot2::ggplot_build(quietly(ggmca(fx_mca(), fx_tea(), type = "points"))))
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", type = "points"))))
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea(), active_tables = "active", type = "points"))))
})

# The names a graph repels: its ggrepel layers, and where ggrepel put each label once drawn.
repel_layers <- function(p) {
  Filter(function(l) inherits(l$geom, c("GeomTextRepel", "GeomLabelRepel")), p$layers)
}
repel_xy <- function(p) {
  grid::grid.newpage()
  grid::grid.draw(ggplot2::ggplotGrob(p))
  grid::grid.force()
  tr  <- grid::grid.get("textrepeltree", grep = TRUE, global = TRUE)
  if (!inherits(tr, "gTree")) tr <- tr[[1]]
  txt <- Filter(function(x) inherits(x, "text"), tr$children)
  t(vapply(txt, function(x) c(grid::convertX(x$x, "mm", TRUE), grid::convertY(x$y, "mm", TRUE)),
           numeric(2)))
}

test_that("a CA's active and supplementary names are one layer, so they repel each other", {
  local_null_device()
  # ggrepel repels within a layer only: two layers let the names overlap freely
  for (ty in c("points", "labels")) {
    p <- quietly(ggca(fx_ca_multi(), type = ty))
    l <- repel_layers(p)
    expect_length(l, 1)
    expect_setequal(unique(l[[1]]$data$role), c("active", "sup"))
    # a level too crowded is never silently left out
    expect_identical(l[[1]]$geom_params$max.overlaps, Inf)
  }
  # in `points`, a name starts right of its point and avoids it; a level without one is centred
  d <- repel_layers(quietly(ggca(fx_ca_multi())))[[1]]$data
  expect_true(all(d$point_size[d$role == "active"] > 0))
  expect_true(all(d$point_size[d$role == "sup"] == 0))
  expect_true(all(d$nudge[d$role == "active"] > 0) && all(d$nudge[d$role == "sup"] == 0))
  # in `labels`, only the coloured levels are boxed, in bold
  d <- repel_layers(quietly(ggca(fx_ca_multi(), type = "labels")))[[1]]$data
  expect_true(all(is.na(d$box_fill[d$role == "sup"])) && all(d$box_lwd[d$role == "sup"] == 0))
  expect_true(all(grepl("bold", d$face[d$role == "active"])))
  expect_false(any(grepl("bold", d$face[d$role == "sup"])))
  # an MCA's points too: its active levels (no point) and its supplementary ones (points)
  l <- repel_layers(quietly(ggmca(fx_mca(), fx_tea(), sup_vars = SPC, type = "points",
                                  profiles = FALSE)))
  expect_length(l, 1)
  expect_setequal(unique(l[[1]]$data$role), c("active", "sup"))
})

test_that("a seed lays the names out the same every time, and another seed otherwise", {
  local_null_device()
  a <- repel_xy(quietly(ggca(fx_ca_multi())))
  expect_identical(repel_xy(quietly(ggca(fx_ca_multi()))), a)
  expect_false(isTRUE(all.equal(repel_xy(quietly(ggca(fx_ca_multi(), seed = 2))), a)))
  # ggfacto() passes it on, and ggrepel leaves the session's random state alone
  set.seed(42)
  r1 <- stats::runif(1)
  set.seed(42)
  repel_xy(quietly(ggfacto(fx_ca_multi(), seed = 3)))
  expect_identical(stats::runif(1), r1)
  expect_identical(repel_layers(quietly(ggfacto(fx_ca_multi(), seed = 3)))[[1]]$geom_params$seed,
                   3)
})

test_that("every documented type builds, and an undocumented one errors", {
  # The `type` vocabulary is the user-facing contract; "numbers" was removed because it mapped an
  # aesthetic to a column nothing ever created and so failed in every configuration.
  local_null_device()
  for (type in c("text", "labels", "points", "active_vars_only")) {
    expect_no_error(ggplot2::ggplot_build(
      quietly(ggmca(fx_mca(), fx_tea_clust(), sup_vars = SPC, clust = clust, type = type))))
  }
  expect_error(quietly(ggmca(fx_mca(), fx_tea(), type = "numbers")), "unknown type")
})

test_that("type = 'active_vars_only' draws the active levels alone, and keeps the cloud", {
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea_clust(), sup_vars = SPC, clust = clust,
                     type = "active_vars_only"))
  drawn <- unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) as.character(d$label)))
  expect_false(any(c("employee", levels(fx_tea_clust()$clust)) %in% drawn))
  expect_true(all(c("breakfast", "Not.breakfast") %in% drawn))
})

test_that("out_lims_move moves the levels outside the limits to the edges", {
  local_null_device()
  lim   <- c(-0.3, 0.3)
  moved <- quietly(ggmca(fx_mca(), fx_tea(), xlim = lim, out_lims_move = TRUE, get_data = TRUE))
  kept  <- quietly(ggmca(fx_mca(), fx_tea(), xlim = lim, get_data = TRUE))
  expect_equal(nrow(moved$vars_data), nrow(fx_pd_plain()$vars_data) - 1L)   # the central point
  expect_true(all(moved$vars_data$`Dim 1` >= lim[1] & moved$vars_data$`Dim 1` <= lim[2]))
  expect_lt(nrow(kept$vars_data), nrow(moved$vars_data))
})

test_that("a moved level keeps its true place, and an arrow points there from the edge", {
  local_null_device()
  lim   <- c(-0.3, 0.3)
  g     <- quietly(ggmca(fx_mca(), fx_tea(), xlim = lim, out_lims_move = TRUE, get_data = TRUE))
  vd    <- g$vars_data
  moved <- vd[vd$moved, ]
  expect_gt(nrow(moved), 0)
  expect_true(all(abs(moved$x_true) > 0.3 & abs(moved$`Dim 1`) == 0.3))
  expect_equal(vd$x_true[!vd$moved], vd$`Dim 1`[!vd$moved])
  # one arrow per moved level, outward: a little farther from the centre, along the true direction
  a <- g$moved_coord
  expect_equal(nrow(a), nrow(moved))
  expect_true(all(sign(a$xend - a$`Dim 1`) == sign(a$x_true - a$`Dim 1`)))
  expect_true(all(abs(a$xend) > 0.3 & abs(a$xend) < 0.3 + 0.05 * diff(lim) + 1e-9))
  # its name is justified inward: ending on the right edge, starting on the left one
  expect_equal(moved$lab_hjust, ifelse(moved$x_true > 0, 1, 0))
  # drawn as an interactive segment carrying its variable's hover id
  p <- quietly(ggmca(fx_mca(), fx_tea(), xlim = lim, out_lims_move = TRUE))
  seg <- Filter(function(l) inherits(l$geom, "GeomInteractiveSegment"), p$layers)
  expect_length(seg, 1)
  expect_true(all(grepl("^ggr-active-", ggplot2::ggplot_build(p)$data[[
    which(vapply(p$layers, function(l) inherits(l$geom, "GeomInteractiveSegment"), TRUE))]]$data_id)))
})

test_that("no arrow, and no trace of a move, without out_lims_move", {
  local_null_device()
  g <- quietly(ggmca(fx_mca(), fx_tea(), xlim = c(-0.3, 0.3), get_data = TRUE))
  expect_null(g$moved_coord)
  expect_false(any(c("moved", "x_true", "lab_hjust") %in% names(g$vars_data)))
  p <- quietly(ggmca(fx_mca(), fx_tea(), xlim = c(-0.3, 0.3)))
  expect_false(any(vapply(p$layers, function(l) inherits(l$geom, "GeomInteractiveSegment"), TRUE)))
})

test_that("a CA's moved levels get their arrow too, and their names stay inside", {
  local_null_device()
  g <- quietly(ggca(fx_ca_multi(), xlim = c(-0.2, 0.2), ylim = c(-0.2, 0.2), out_lims_move = TRUE,
                    get_data = TRUE))
  expect_gt(nrow(g$moved_coord), 0)
  expect_no_error(ggplot2::ggplot_build(quietly(
    ggca(fx_ca_multi(), xlim = c(-0.2, 0.2), ylim = c(-0.2, 0.2), out_lims_move = TRUE))))
})

test_that("suggest_lims() frames on the active levels and says what lies outside", {
  local_null_device()
  # a rare level alone at the end of an axis: the analysis, not the frame, is to be reviewed
  expect_identical(isolated_levels(c(-0.2, -0.1, 0.05, 0.1, 0.15, 0.2, 0.18, 1.5), 1.5),
                   c(rep(FALSE, 7), TRUE))
  # a continuous tail is not isolated
  expect_false(any(isolated_levels(c(-1, -0.8, -0.6, -0.4, 0.4, 0.6, 0.8, 1), 1.5)))
  # below six levels, nothing is
  expect_false(any(isolated_levels(c(-0.1, 0.1, 5), 1.5)))
  # the frame holds the core and the centre, rounded outward
  expect_equal(frame_lim(c(-0.21, 0.33, 2), c(TRUE, TRUE, FALSE), rep(FALSE, 3)), c(-0.22, 0.34))
  # a supplementary level a little beyond widens the frame; a far one does not
  expect_equal(frame_lim(c(-0.2, 0.3, 0.35, 2), c(TRUE, TRUE, FALSE, FALSE),
                         c(FALSE, FALSE, TRUE, TRUE)), c(-0.2, 0.36))

  l <- suggest_lims(fx_mca(), fx_tea(), lang = "en")
  expect_s3_class(l, "ggfacto_lims")
  expect_true(all(c("vars", "lvs", "role", "share", "x", "y", "diagnosis") %in% names(l$outside)))
  expect_true(all(l$outside$diagnosis %in% c("rare", "axis", "keep", "sup", "clust", "profile")))
  if (nrow(l$outside) != 0) {
    expect_length(l$xlim, 2)
    expect_true(l$xlim[1] <= 0 && l$xlim[2] >= 0)
  }
  expect_output(print(l), "Axes 1 and 2")
})

test_that("suggest_lims() reads a circle of correlations and a graph without active levels", {
  local_null_device()
  acp <- fx_pca2()
  expect_s3_class(suggest_lims(acp, profiles = FALSE), "ggfacto_lims")
  # no arrow drawn: the supplementary levels and the cloud frame, never a frame of zero width
  expect_equal(frame_lim(c(0.5, -0.4, 1), rep(FALSE, 3), c(TRUE, TRUE, FALSE)), c(-0.4, 0.5))
  l <- suggest_lims(acp, data = fx_cars(), sup_vars = cyl, variables = FALSE)
  if (!is.null(l$xlim)) expect_gt(diff(l$xlim), 0)
})

test_that("a vars_data built by hand, without the newer columns, draws without a warning", {
  local_null_device()
  pd <- ggmca_data(fx_mca(), fx_tea(), sup_vars = SPC)
  pd$vars_data$lv_rank <- NULL
  expect_no_warning(ggmca_plot(pd))
})

test_that("the largest point is sized from the drawn points' weights, unless a size is given", {
  expect_identical(auto_size_max(c(1, 1, 1)), 1.5)                  # equal weights
  expect_identical(auto_size_max(c(1, 1, 2, 9)), 4)                 # a mild spread keeps 4
  expect_equal(auto_size_max(c(rep(1, 99), 196)), 14)               # sqrt(max / median)
  expect_identical(auto_size_max(c(rep(1, 99), 1e4)), 20)           # capped
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea(), profiles = TRUE, size_scale_max = 7))
  sizes <- unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) d$size))
  expect_equal(max(sizes, na.rm = TRUE), 7)
})

test_that("the colour groups are announced only when asked for", {
  local_null_device()
  expect_no_message(ggmca(fx_mca(), fx_tea(), sup_vars = c(SPC, sex)))
  withr::local_options(ggfacto.verbose = TRUE)
  expect_message(ggmca(fx_mca(), fx_tea(), sup_vars = c(SPC, sex)), "colornames_recode")
})

test_that("type = 'facets' builds with the arguments its example passes", {
  # facets draws one panel per level of the first sup_var, over the profile cloud, so it needs both
  # sup_vars and profiles = TRUE. That is how the roxygen example calls it.
  local_null_device()
  expect_no_error(ggplot2::ggplot_build(quietly(
    ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", type = "facets",
          ellipses = 0.5, profiles = TRUE))))
})

test_that("xlim/ylim and text_repel build, which a plain call does not reach", {
  local_null_device()
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea(), xlim = c(-1, 1), ylim = c(-1, 1)))))
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea(), text_repel = TRUE))))
})

test_that("profiles and ellipses build", {
  local_null_device()
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea_clust(), clust = "clust", profiles = TRUE))))
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", profiles = TRUE, ellipses = 0.5))))
  expect_no_error(ggplot2::ggplot_build(
    quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", profiles = TRUE, type = "facets"))))
})

test_that("ellipses cover every individual, and need no profiles", {
  # An ellipse describes the individuals of a level, not the profiles that happen to be drawn:
  # max_profiles thins the cloud, never the ellipses.
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", ellipses = 0.5))
  expect_true(any(vapply(p$layers, function(l) inherits(l$stat, "StatEllipse"), logical(1))))

  pd <- md(fx_mca(), fx_tea(), sup_vars = "SPC", profiles = TRUE, max_profiles = 5)
  coord <- quietly(ggmca_plot(pd, ellipses = 0.5, get_data = TRUE))$ellipses_coord
  expect_equal(nrow(coord), sum(!is.na(fx_tea()$SPC)))
  expect_lte(nrow(pd$ind_data), 5L)
})

# The ellipse a layer draws, as ggplot2 builds it.
ellipse_of <- function(p) {
  i <- which(vapply(p$layers, function(l) inherits(l$stat, "StatEllipse"), logical(1)))
  ggplot2::ggplot_build(p)$data[[i]][c("x", "y", "group")]
}

test_that("the ellipses are weighted by the survey weights, and unchanged without", {
  local_null_device()
  by_hand <- function(res, data, weighted) {
    pd    <- md(res, data, sup_vars = "SPC")
    coord <- quietly(ggmca_plot(pd, ellipses = 0.5, get_data = TRUE))$ellipses_coord
    aes   <- if (weighted) {
      ggplot2::aes(.data$`Dim 1`, .data$`Dim 2`, group = .data$lvs, weight = .data$row.w)
    } else {
      ggplot2::aes(.data$`Dim 1`, .data$`Dim 2`, group = .data$lvs)
    }
    ellipse_of(ggplot2::ggplot(coord, aes) +
                 ggplot2::stat_ellipse(type = "t", level = 0.5, segments = 360))
  }
  pw <- quietly(ggmca(fx_mca_wt(), fx_tea_wt(), sup_vars = "SPC", ellipses = 0.5))
  expect_equal(ellipse_of(pw), by_hand(fx_mca_wt(), fx_tea_wt(), weighted = TRUE))
  expect_false(isTRUE(all.equal(ellipse_of(pw), by_hand(fx_mca_wt(), fx_tea_wt(), FALSE))))
  pu <- quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", ellipses = 0.5))
  expect_equal(ellipse_of(pu), by_hand(fx_mca(), fx_tea(), weighted = FALSE))
})

test_that("facets draw the profiles of each level, with or without profiles = TRUE", {
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea(), sup_vars = "SPC", type = "facets"))
  facet_counts <- ggplot2::ggplot_build(p)$data[[1]]
  expect_gt(nrow(facet_counts), nlevels(fx_tea()$SPC))
  expect_error(quietly(ggmca(fx_mca(), fx_tea(), type = "facets")), "supplementary variable")
})

test_that("axes_reverse = 1:2 reverses both axes", {
  local_null_device()
  pd <- fx_pd_sup()
  flipped <- quietly(ggmca_plot(pd, axes_reverse = 1:2, get_data = TRUE))$vars_data
  plain   <- quietly(ggmca_plot(pd, get_data = TRUE))$vars_data
  expect_equal(flipped$`Dim 1`, -plain$`Dim 1`)
  expect_equal(flipped$`Dim 2`, -plain$`Dim 2`)
})

# --- the seam -----------------------------------------------------------------------------------

test_that("a graph is a real ggplot, not a list wearing its class", {
  # The regression that broke ggsave2(): append() flattened the S7 object, so the class was right
  # but no ggplot generic dispatched on it.
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea()))
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_no_error(grid::grid.draw(p))
})

test_that("the render hints ride as attributes and survive `+`", {
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea()))
  expect_false(is.null(attr(p, "height_width_ratio", exact = TRUE)))
  # Users are invited to extend the plot with +; the hints must not fall off when they do.
  expect_false(is.null(attr(p + ggplot2::labs(title = "x"), "height_width_ratio", exact = TRUE)))
})

test_that("ggca carries the ratio of its axes", {
  local_null_device()
  pc <- quietly(ggca(fx_ca()))
  expect_gt(attr(pc, "height_width_ratio", exact = TRUE), 0)
})

test_that("printing a graph draws it without printing anything", {
  # print() used to dump the whole flattened list to stdout and draw only as a side effect of
  # print.default() recursing into element [[1]].
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea()))
  expect_output(print(p), NA)
})

test_that("ggi returns a girafe widget for both graph families", {
  local_null_device()
  expect_s3_class(quietly(ggi(quietly(ggmca(fx_mca(), fx_tea())))), "girafe")
  expect_s3_class(quietly(ggi(quietly(ggca(fx_ca())))), "girafe")
})

test_that("the ggfacto_widget tag sits where neither dispatch nor htmlwidgets is broken", {
  # class(x)[1] is what htmlwidgets reads to find the JavaScript binding, and knit_print.htmlwidget
  # is what wins if our tag lands after "htmlwidget". Both mistakes are silent: the first gives a
  # blank graph, the second leaves the payload inline.
  local_null_device()
  w <- quietly(ggi(quietly(ggca(fx_ca()))))
  expect_identical(class(w), c("girafe", "ggfacto_widget", "htmlwidget"))
  expect_s3_class(w, "ggfacto_widget")
})

test_that("a tooltip keeps its lines in ggiraph, and its width near the right edge", {
  # ggiraph leaves "\n" alone in a text that both starts and ends with a tag, taking it for html:
  # the breaks are made before, every one
  expect_identical(ggiraph_text(c("<b>a</b>\nb", "<b>a</b>\n<table></table>")),
                   c("<b>a</b><br/>b", "<b>a</b><br/><table></table>"))
  local_null_device()
  pts <- suppressMessages(ggpca(fx_pca2(), get_data = TRUE))$profiles_coord$interactive_text
  expect_false(any(grepl("\n", pts, fixed = TRUE)))
  css <- quietly(ggi(quietly(ggmca(fx_mca()))))$x$settings$tooltip$css
  expect_match(css, "white-space:nowrap", fixed = TRUE)
})

test_that("a tooltip's bold text keeps its colour against the host page's rule on `b`", {
  # bootstrap's `strong, b { color: #000 }` blanked every graded cell on the pkgdown site
  local_null_device()
  html  <- quietly(ggi(quietly(ggmca(fx_mca(), fx_tea()))))$x$html
  svgid <- regmatches(html, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", html, perl = TRUE))
  expect_match(html, paste0(".tooltip_", svgid, " b"), fixed = TRUE)
  expect_match(html, "color:inherit !important", fixed = TRUE)
  # an open line catches the pointer on its stroke, not over the area its points enclose
  expect_match(html, paste0("#", svgid, " polyline[data-id] { pointer-events:visibleStroke; }"),
               fixed = TRUE)
})

test_that("ggi passes a graph that is already interactive through unchanged", {
  local_null_device()
  w <- quietly(ggi(quietly(ggmca(fx_mca(), fx_tea()))))
  expect_identical(ggi(w), w)
})

test_that("ggi embeds Liberation Sans alone, and takes another font_set", {
  # ggiraph's default embeds four families, 9.2 MB in a standalone page; the graphs draw with one.
  local_null_device()
  fonts <- function(w) vapply(w$dependencies, `[[`, "", "name")
  w <- quietly(ggi(quietly(ggmca(fx_mca()))))
  expect_identical(fonts(w), "liberation-sans")
  w <- quietly(ggi(quietly(ggmca(fx_mca())), font_set = gdtools::font_set_liberation()))
  expect_gt(length(fonts(w)), 1)
})

test_that("ggi(savewidget = TRUE) writes one standalone file and nothing beside it", {
  local_null_device()
  dir <- withr::local_tempdir()
  quietly(ggi(quietly(ggca(fx_ca())), savewidget = TRUE, dir = dir, name = "ca", open = FALSE))
  expect_identical(list.files(dir), "ca.html")
})

test_that("ggsave2 writes a non-empty file", {
  # Broken before the hints became attributes: grid.draw() could not dispatch on the flattened list.
  local_null_device()
  dir <- withr::local_tempdir()
  quietly(ggsave2(quietly(ggmca(fx_mca(), fx_tea())), dir = dir, name = "mca", replace = TRUE))
  f <- file.path(dir, "mca.png")
  expect_true(file.exists(f))
  expect_gt(file.info(f)$size, 1000)
})

test_that("plot_path keeps a directory with dots, and a name's own extension wins over xt", {
  # `C:/Users/jean.dupont`, or `dir = "."`: the path was cut at its first dot
  dir <- file.path(withr::local_tempdir(), "jean.dupont")
  p <- function(...) quietly(plot_path(dir = dir, ...))
  expect_identical(p(name = "plan"), file.path(dir, "plan.png"))
  expect_identical(p(name = "plan.svg"), file.path(dir, "plan.svg"))
  expect_identical(p(name = "plan", extension = "pdf"), file.path(dir, "plan.pdf"))
  file.create(file.path(dir, "plan.svg"))
  # a taken name is numbered, its extension kept
  expect_identical(p(name = "plan.svg"), file.path(dir, "plan1.svg"))
  expect_identical(p(name = "plan.svg", replace = TRUE), file.path(dir, "plan.svg"))
  withr::with_dir(dir, expect_identical(quietly(plot_path(dir = ".", name = "x")), "./x.png"))
})

test_that("ggsave2 saves in the format its name says, in a directory with dots", {
  local_null_device()
  dir <- file.path(withr::local_tempdir(), "a.b")
  quietly(ggsave2(quietly(ggmca(fx_mca(), profiles = FALSE)), dir = dir, name = "plan.pdf",
                  open = FALSE))
  expect_identical(list.files(dir), "plan.pdf")
})

test_that("a widget lights what is hovered in one gold, the exercises' targets'", {
  local_null_device()
  w <- quietly(ggi(quietly(ggmca(fx_mca(), profiles = FALSE))))
  css <- w$x$settings$hover$css
  expect_match(css, hover_gold(), fixed = TRUE)
  expect_false(grepl("d2b200|ffe348|8b7500|orange", css))
  # a text: a deeper gold, bold, a white halo; never a pulse. A mark pulses.
  expect_match(css, paste0("text.hover_data_SVGID_ { fill:#ce9c03;stroke:#ffffff;stroke-width:3px;",
                           "stroke-opacity:0.95;stroke-linejoin:round;paint-order:stroke;",
                           "font-weight:bold; }"), fixed = TRUE)
  expect_match(css, "circle.hover_data_SVGID_ { fill:#e6ae02;stroke:#e6ae02;stroke-width:1px;animation:ggpulse", fixed = TRUE)
  # a cluster's box thickens its border, a css of its own
  d <- dplyr::mutate(fx_tea(), cl = hierarchical_clust(fx_mca(), ncp = 2, nb_clust = 3, tree = FALSE))
  html <- quietly(ggi(quietly(ggmca(fx_mca(), d, clust = cl, profiles = FALSE))))$x$html
  expect_match(html, "polygon.hover_data_[^{]*\\{ stroke:#e6ae02;animation:ggpulse[^}]*stroke-width:2.5px;")
})

test_that("ggi and ggsave2 tolerate a plain ggplot, which carries no hints at all", {
  local_null_device()
  plain <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, hp)) + ggplot2::geom_point()
  expect_s3_class(quietly(ggi(plain)), "girafe")
  dir <- withr::local_tempdir()
  expect_no_error(quietly(ggsave2(plain, dir = dir, name = "plain", replace = TRUE)))
})

# --- data_id banding ----------------------------------------------------------------------------

test_that("hover ids are banded so a whole cluster lights up together", {
  # Active variables from 1000, HCPC clusters and answer profiles from 10000: every point of one
  # cluster shares an id, which is what makes hovering any of them highlight them all.
  plot_data <- fx_pd_clust()
  actives <- plot_data$vars_data$id[plot_data$vars_data$role == "active"]
  expect_true(all(actives >= 1000L))
  clust_ids <- plot_data$vars_data$id[plot_data$vars_data$vars == "clust"]
  expect_true(all(clust_ids >= 10000L))
  expect_true(all(plot_data$ind_data$id >= 10000L))
})

# --- 3D, behind Suggests ------------------------------------------------------------------------

test_that("the 3D graphs build when plotly is available", {
  skip_if_not_installed("plotly")
  local_null_device()
  expect_s3_class(quietly(ggmca_3d(fx_mca(), fx_tea())), "plotly")
  expect_s3_class(quietly(ggpca_3d(fx_pca())), "plotly")
})

test_that("the 3D graphs follow reverse_axes(), on every axis they draw", {
  skip_if_not_installed("plotly")
  local_null_device()
  coords <- function(p, axis) {
    d <- plotly::plotly_build(p)$x$data
    sort(suppressWarnings(as.numeric(unlist(lapply(d, function(t)
      if (identical(t$mode, "markers")) t[[axis]])))))
  }
  expect_equal(coords(quietly(ggmca_3d(reverse_axes(fx_mca(), 3), fx_tea())), "z"),
               sort(-coords(quietly(ggmca_3d(fx_mca(), fx_tea())), "z")))
  expect_equal(coords(quietly(ggpca_3d(reverse_axes(fx_pca(), 1))), "x"),
               sort(-coords(quietly(ggpca_3d(fx_pca())), "x")))
})

test_that("ggmca_3d draws in two dimensions too, with no 3D attribute left over", {
  skip_if_not_installed("plotly")
  local_null_device()
  p <- quietly(ggmca_3d(fx_mca(), fx_tea(), axes = 1:2))
  expect_s3_class(p, "plotly")
  expect_no_warning(plotly::plotly_build(p))
})

test_that("a supplementary level is in italics in every graph, a cluster stays upright", {
  local_null_device()
  faces <- function(p) {
    d <- ggplot2::ggplot_build(p)$data
    unlist(lapply(d, function(l) if ("fontface" %in% names(l)) as.character(l$fontface)))
  }
  tea <- fx_tea()
  tea$cl <- factor(rep(c("a", "b"), length.out = nrow(tea)))
  mca <- faces(ggmca(fx_mca(), tea, sup_vars = SPC, clust = cl, profiles = FALSE))
  expect_true(any(grepl("italic", mca)))
  expect_true(any(!grepl("italic", mca)))
  expect_true(any(grepl("italic", faces(ggmca(fx_mca(), tea, sup_vars = SPC, type = "labels")))))
  expect_false(any(grepl("italic", faces(ggmca(fx_mca(), tea, sup_vars = SPC,
                                               sup_in_italic = FALSE)))))
  expect_true(any(grepl("italic", faces(ggpca(fx_pca2(), fx_cars(), sup_vars = cyl)))))
})


# --- proj: the projections of some levels on the two axes -----------------------------------------

test_that("proj draws two dashed lines per level, ending on its coordinates", {
  local_null_device()
  g  <- quietly(ggmca(fx_mca(), fx_tea(), proj = "breakfast", get_data = TRUE))
  pc <- g$projections_coord
  vd <- g$vars_data[g$vars_data$lvs == "breakfast", ]
  expect_equal(nrow(pc), 2L)
  expect_equal(pc$x[1], vd$`Dim 1`, ignore_attr = TRUE)
  expect_equal(pc$y[2], vd$`Dim 2`, ignore_attr = TRUE)
  expect_equal(c(pc$y[1], pc$x[2]), c(0, 0))
  # nothing is drawn unless asked
  expect_null(quietly(ggmca(fx_mca(), fx_tea(), get_data = TRUE))$projections_coord)
})

test_that("proj follows axes_reverse, writes a decimal comma in French, and takes TRUE", {
  local_null_device()
  flip <- quietly(ggmca(fx_mca(), fx_tea(), proj = "breakfast", axes_reverse = 1,
                        get_data = TRUE))$projections_coord
  base <- quietly(ggmca(fx_mca(), fx_tea(), proj = "breakfast", get_data = TRUE))$projections_coord
  expect_equal(flip$x0, -base$x0)
  fr <- quietly(ggmca(fx_mca(), fx_tea(), proj = "breakfast", lang = "fr",
                      get_data = TRUE))$projections_coord
  expect_true(all(grepl(",", fr$label, fixed = TRUE)))
  # a CA prints its column levels in uppercase, and a level is named as the data writes it
  col_lv <- as.character(fx_ca()$call$X |> colnames())[1]
  expect_equal(nrow(quietly(ggca(fx_ca(), proj = col_lv, get_data = TRUE))$projections_coord), 2L)
  all_lv <- quietly(ggca(fx_ca(), proj = TRUE, get_data = TRUE))
  expect_equal(nrow(all_lv$projections_coord), 2L * nrow(all_lv$vars_data))
})

test_that("proj refuses a name the graph does not print, and builds in every level type", {
  local_null_device()
  expect_error(quietly(ggmca(fx_mca(), fx_tea(), proj = "nope")), "proj")
  for (t in c("text", "points", "labels")) {
    p <- quietly(ggfacto(fx_mca(), fx_tea(), proj = "breakfast", type = t))
    expect_s3_class(ggplot2::ggplot_build(p), "ggplot2::ggplot_built")
  }
  expect_s3_class(quietly(ggfacto(fx_ca(), proj = TRUE, interactive = TRUE)), "girafe")
})


test_that("a hovered text is underlined, the underline pulsing with the marks", {
  local_null_device()
  w <- quietly(ggi(quietly(ggmca(fx_mca(), fx_tea(), sup_vars = SPC, profiles = FALSE))))
  html  <- w$x$html
  svgid <- regmatches(html, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", html, perl = TRUE))
  expect_match(html, "@keyframes ggpulse", fixed = TRUE)
  # one rule per hover id of a text, which shows its underline while that id is hovered
  expect_match(html, paste0("#", svgid, ":has([data-id='1'].hover_data_", svgid,
                            ") [data-under='1'] { visibility:visible; animation:ggpulse"),
               fixed = TRUE)
  expect_match(html, "prefers-reduced-motion: reduce", fixed = TRUE)
  # the browser draws the underlines: a hook run once the widget is laid out
  expect_true(any(grepl("gg-under", vapply(w$jsHooks$render, `[[`, "", "code"), fixed = TRUE)))
})

# --- the widget: its page, its roles, its buttons ------------------------------------------------

test_that("a widget is laid out on ggsave2()'s 21 cm page, whatever the device", {
  # The text's size on screen is its mm x container / page: dev.size() made it depend on the Plots
  # pane, and 1.4 times larger in a 7 in knitr widget than in the course's 10 in images.
  grDevices::pdf(NULL, width = 4, height = 4)
  on.exit(grDevices::dev.off(), add = TRUE)
  p <- quietly(ggmca(fx_mca(), profiles = FALSE))
  html <- quietly(ggi(p))$x$html
  expect_match(html, "viewBox='0 0 595.28 ", fixed = TRUE)
  expect_match(quietly(ggi(p, width = 10))$x$html, "viewBox='0 0 283.46 ", fixed = TRUE)
  expect_identical(formals(ggmca)$text_size, 3.5)
})

test_that("a clustered point keeps its zero contour in the widget, as in the image", {
  # ggiraph writes no stroke-width for a stroke of 0, and SVG's default is 1: the points of a
  # cluster took a contour that made them larger and more saturated than in the image.
  local_null_device()
  d <- dplyr::mutate(fx_tea(), cl = hierarchical_clust(fx_mca(), ncp = 2, nb_clust = 3, tree = FALSE))
  html <- quietly(ggi(quietly(ggmca(fx_mca(), d, clust = cl))))$x$html
  pts <- regmatches(html, gregexpr("<circle [^>]*data-ggrole='profiles'[^>]*>", html))[[1]]
  expect_true(length(pts) > 0)
  expect_true(all(grepl("stroke-width='0'", pts, fixed = TRUE)))
  # a width that is written is left alone
  expect_identical(zero_strokes("<line x1='0' stroke='#000' stroke-width='1'/>"),
                   "<line x1='0' stroke='#000' stroke-width='1'/>")
})

test_that("a point of a cloud without clusters has its own hover id, a clustered one its cluster's", {
  pd <- md(fx_mca(), fx_tea())
  expect_identical(pd$ind_data$id, 10000L + seq_len(nrow(pd$ind_data)))
  cl <- fx_pd_clust()
  expect_true(all(cl$ind_data$id %in% cl$vars_data$id[cl$vars_data$role == "clust"]))
})

test_that("every element of a widget says its role, and the hover ids stay bare", {
  local_null_device()
  d <- dplyr::mutate(fx_tea(), cl = hierarchical_clust(fx_mca(), ncp = 2, nb_clust = 3, tree = FALSE))
  html <- quietly(ggi(quietly(ggmca(fx_mca(), d, sup_vars = SPC, clust = cl))))$x$html
  expect_false(grepl("ggr-", html, fixed = TRUE))
  for (r in c("profiles", "active", "sup", "clust")) {
    expect_match(html, paste0("data-ggrole='", r, "'"), fixed = TRUE)
  }
  # a cluster's points and its label share its id, and each keeps its own role
  id <- regmatches(html, regexpr("(?<=data-id=')100[0-9]{2}(?=' data-ggrole='clust')", html,
                                 perl = TRUE))
  expect_match(html, paste0("<circle [^>]*data-id='", id, "' data-ggrole='profiles'"))
  # a layer's own hover css (an ordered variable's line) is keyed on the bare id
  expect_false(grepl("data-id = \"ggr", html))
  # one rule per role hides it while the svg carries its class
  svgid <- regmatches(html, regexpr("(?<=<svg )[^>]*?id='\\K[^']+", html, perl = TRUE))
  expect_match(html, paste0("#", svgid, ".ggoff-sup [data-ggrole='sup'] { display:none !important; }"),
               fixed = TRUE)
})

test_that("a CA's levels coloured by a cluster hide with the active variables, its label apart", {
  local_null_device()
  ac <- fx_ca_multi()
  cl <- hierarchical_clust(ac, ncp = 2, nb_clust = 3, tree = FALSE)
  html <- quietly(ggi(quietly(ggca(ac, clust = cl))))$x$html
  ids <- unique(regmatches(html, gregexpr("(?<=data-id=')100[0-9]{2}(?=' data-ggrole='clust')",
                                          html, perl = TRUE))[[1]])
  expect_length(ids, 3L)
  expect_true(all(vapply(ids, function(i) grepl(paste0("data-id='", i, "' data-ggrole='active'"),
                                                html, fixed = TRUE), logical(1))))
})

test_that("a widget carries the buttons that hide a role, in the graph's language", {
  local_null_device()
  p <- quietly(ggmca(fx_mca(), fx_tea(), sup_vars = SPC))
  code <- function(w) vapply(w$jsHooks$render, `[[`, "", "code")
  w <- quietly(ggi(p))
  expect_true(any(grepl("gg-toggles", code(w), fixed = TRUE)))
  hook <- w$jsHooks$render[[which(grepl("gg-toggles", code(w), fixed = TRUE))]]
  expect_identical(hook$data$sup, "Supplementary variables")
  # the stylesheet rides a single-quoted JavaScript string: a quote would end it
  expect_false(grepl("['\"]", toggles_css()))
  expect_match(hook$code, "gg-tog-or", fixed = TRUE)
  # the switch of the tooltips: hover or click, hiding ggiraph's tooltip by its class alone
  expect_match(hook$data$tip_hover, "^Tooltips on hover")
  expect_match(hook$code, "ev.stopPropagation()", fixed = TRUE)
  expect_match(hook$code, "ggtip-click-", fixed = TRUE)
  # tooltips on click by default; `tooltips` or the option for the hover; without buttons, the
  # script still carries the mode
  expect_identical(hook$data$tip_mode, "click")
  expect_identical(hook$data$bar, TRUE)
  hook_of <- function(w) w$jsHooks$render[[which(grepl("gg-toggles", code(w), fixed = TRUE))]]
  expect_identical(hook_of(quietly(ggi(p, tooltips = "hover")))$data$tip_mode, "hover")
  withr::with_options(list(ggfacto.tooltips = "hover"),
                      expect_identical(hook_of(quietly(ggi(p)))$data$tip_mode, "hover"))
  expect_error(ggi(p, tooltips = "never"))
  expect_identical(hook_of(quietly(ggi(p, toggles = FALSE)))$data$bar, FALSE)
  plain <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, hp)) + ggplot2::geom_point()
  expect_false(any(grepl("gg-toggles", code(quietly(ggi(plain))), fixed = TRUE)))
  skip_if_no_gettext()
  fr <- quietly(ggmca(fx_mca(), fx_tea(), sup_vars = SPC, lang = "fr"))
  expect_identical(attr(fr, "ggfacto_toggles")[["sup"]], "Variables suppl\u00e9mentaires")
  expect_match(attr(fr, "ggfacto_toggles")[["tip_click"]], "^Bulles au clic")
})
