# PURPOSE: suggest_lims() -- the first check of any graph: is its cloud readable, or crushed at the
#   centre by a few far points? It proposes a frame, and says what each point outside it is.
# ROLE: A diagnostic over the graph's own data (ggfacto(get_data = TRUE)), so it sees exactly the
#   points the graph would draw, with the same arguments; ggfacto(xlim =, ylim =,
#   out_lims_move = TRUE) then draws the frame, each moved level on the edge with an arrow
#   (moved_arrows(), R/plot-render.R).
# KEY CONSTRAINTS:
#   - The frame holds the active levels, which make the axes, unless one stands alone far from the
#     others: an isolated active level. The supplementary levels and the clusters are framed by
#     the actives (a far one is moved, never the reason to shrink everything else), and the frame
#     keeps the central 95 % of the cloud's weight, whose points outside are not drawn.
#   - An isolated active level is a question about the analysis before it is one about the graph: a
#     rare level, or one that makes most of the axis alone, may make a specific axis -- the advice
#     is then to review the active variables, not to frame.
#   - Thresholds are named and documented (`gap`, 2 % of a variable, 25 % of an axis): they decide
#     a diagnosis, never a number of the analysis. `gap = 2` was set on Virage's figure 2a and on
#     tea: at 1.5, a level a third farther than its neighbours already passed for isolated.
# See: CLAUDE.md section ggfacto architecture > How a graph is built.

#' Suggest the Limits of a Graph, and Say Which Points Fall Outside
#'
#' @description
#' A graph whose cloud is crushed at the centre by a few far points cannot be read. Before
#' interpreting it, check its frame: \code{suggest_lims()} proposes `xlim` and `ylim` holding the
#' active levels, and says what each point outside is, and what to do:
#'
#' \itemize{
#'   \item \strong{an active level standing alone}, far from the others on its side of an axis,
#'   that weighs little in its variable or makes much of the axis by itself: the axis may be that
#'   level's (a specific axis). Review the active variables --- merge the rare level, or make it
#'   supplementary --- and redo the analysis before reading it;
#'   \item \strong{an active level standing alone} that the analysis means to keep: frame the graph
#'   on the other levels;
#'   \item \strong{a supplementary level, a cluster or a point of the cloud} far from the active
#'   levels: frame the graph on the active levels.
#' }
#'
#' With `out_lims_move = TRUE`, the graph draws each level outside the frame on its edge, with an
#' arrow pointing to where it really lies; the points of the cloud outside are not drawn.
#'
#' @param res An analysis, as given to \code{\link{ggfacto}}.
#' @param ... The other arguments of the graph, as given to \code{\link{ggfacto}}
#' (`data`, `sup_vars`, `clust`, `profiles`...), so the diagnostic sees the points it draws.
#' @param axes The two axes drawn.
#' @param gap How far from the centre an active level must stand to be isolated, as a multiple of
#' the distance most active levels stay within (their 80th percentile).
#' @param lang The language of the printed diagnostic, as in \code{\link{ggfacto}}.
#'
#' @return A list of class `ggfacto_lims`: `xlim` and `ylim`, the frame proposed (`NULL` when every
#' point fits), and `outside`, a data frame of the points outside it --- variable, level, role,
#' share of its variable, coordinates, contributions to the two axes, and `diagnosis`: `"rare"`,
#' `"axis"` or `"keep"` for an isolated active level, `"sup"`, `"clust"` or `"profile"`. Printed,
#' it says what to do, and the call to draw the frame.
#' @export
#'
#' @examples
#' \donttest{
#' data(tea, package = "FactoMineR")
#' res <- multiple_correspondence_analysis(tea, c(breakfast, tea.time, evening, lunch, dinner,
#'                                                always, Tea, How, sugar, how, where))
#' lims <- suggest_lims(res, data = tea, sup_vars = SPC)
#' lims
#' ggfacto(res, data = tea, sup_vars = SPC, xlim = lims$xlim, ylim = lims$ylim,
#'         out_lims_move = TRUE)
#' }
suggest_lims <- function(res, ..., axes = c(1, 2), gap = 2, lang = NULL) {
  stopifnot(length(axes) == 2, is.numeric(gap), length(gap) == 1, gap > 1)
  g  <- ggfacto(res, ..., axes = axes, lang = lang, get_data = TRUE)
  d1 <- paste("Dim", axes[1])
  d2 <- paste("Dim", axes[2])

  vd  <- g$vars_data
  # a column the graph has not (a circle of correlations draws no level at all), at its length
  col <- function(name, fill) if (is.null(vd[[name]])) rep(fill, nrow(vd)) else vd[[name]]
  pts <- data.frame(vars = as.character(vd$vars), lvs = as.character(vd$lvs),
                    role = as.character(vd$role), weight = as.numeric(col("wcount", NA_real_)),
                    x = vd[[d1]], y = vd[[d2]],
                    ctr_x = col("ctr_x", NA_real_), ctr_y = col("ctr_y", NA_real_),
                    side = as.character(col("side", NA_character_)),
                    stringsAsFactors = FALSE)
  # a PCA's variables are its actives, its arrows rescaled onto the cloud
  if (!is.null(g$vectors_coord) && nrow(g$vectors_coord) != 0) pts <- rbind(pts, data.frame(
    vars = as.character(g$vectors_coord$name), lvs = as.character(g$vectors_coord$name),
    role = "active", weight = NA_real_, x = g$vectors_coord[[d1]], y = g$vectors_coord[[d2]],
    ctr_x = NA_real_, ctr_y = NA_real_, side = NA_character_, stringsAsFactors = FALSE))
  pc <- g$profiles_coord
  if (!is.null(pc) && nrow(pc) != 0) pts <- rbind(pts, data.frame(
    vars = NA_character_, lvs = NA_character_, role = "profile", weight = as.numeric(pc$wcount),
    x = pc[[d1]], y = pc[[d2]], ctr_x = NA_real_, ctr_y = NA_real_, side = NA_character_,
    stringsAsFactors = FALSE))
  # a level's share of its variable: what makes it rare, whatever the analysis weighs
  key <- paste(pts$role, pts$vars)
  pts$share <- pts$weight / stats::ave(pts$weight, key,
                                       FUN = function(w) sum(w, na.rm = TRUE))

  # DESIGN: a CA's rows and columns are two clouds, often of different spreads (the rows of a
  #   juxtaposed table far wider than its columns): each is judged on its own scale.
  #   A cloud of fewer than eight levels has no "most of them": it is judged on all the actives.
  act <- pts$role == "active"
  iso_x <- iso_y <- rep(FALSE, nrow(pts))
  for (s in unique(pts$side[act])) {
    at  <- act & pts$side %in% s
    ref <- if (sum(at) >= 8) at else act
    iso_x[at] <- isolated_levels(pts$x[at], gap, pts$x[ref])
    iso_y[at] <- isolated_levels(pts$y[at], gap, pts$y[ref])
  }
  # a level within the span of the actives that are not isolated is not alone: the frame holds it
  inside <- function(v, iso) {
    r <- range(c(0, v[act & !iso]), na.rm = TRUE)
    iso & (v < r[1] | v > r[2]) %in% TRUE
  }
  iso_x <- inside(pts$x, iso_x)
  iso_y <- inside(pts$y, iso_y)

  near  <- pts$role %in% c("sup", "clust")
  cloud <- pts$role == "profile"
  xlim <- frame_lim(pts$x, act & !iso_x, near, pts$weight[cloud], pts$x[cloud])
  ylim <- frame_lim(pts$y, act & !iso_y, near, pts$weight[cloud], pts$y[cloud])
  out_x <- pts$x < xlim[1] | pts$x > xlim[2]
  out_y <- pts$y < ylim[1] | pts$y > ylim[2]
  outside <- (out_x | out_y) %in% TRUE

  diag <- dplyr::case_when(
    pts$role == "active" & pts$share < 0.02                               ~ "rare",
    pts$role == "active" & ((out_x & pts$ctr_x >= 25) | (out_y & pts$ctr_y >= 25)) %in% TRUE ~
      "axis",
    pts$role == "active"                                                  ~ "keep",
    pts$role == "sup"                                                     ~ "sup",
    pts$role == "clust"                                                   ~ "clust",
    TRUE                                                                  ~ "profile")
  out <- tibble::as_tibble(pts[outside, ])
  out$diagnosis <- diag[outside]
  out <- out[order(match(out$diagnosis, c("rare", "axis", "keep", "sup", "clust", "profile")),
                   -pmax(abs(out$x), abs(out$y))), ]

  structure(list(xlim = if (nrow(out) != 0) xlim, ylim = if (nrow(out) != 0) ylim,
                 outside = out, axes = axes, lang = gda_resolve_lang(lang)),
            class = "ggfacto_lims")
}

# Which active levels stand alone at the far end of an axis: farther from the centre than `gap`
# times the distance most levels of `ref` (their cloud, or all the actives) stay within (their
# 80th percentile).
# DESIGN: a scale of the levels themselves, not a jump between two neighbours -- a jump cuts a
#   continuous tail of four levels in two, where this keeps them; a level isolated here is one an
#   eye would see alone. Below six levels, nothing is isolated: there is no "most of them".
#' @keywords internal
#' @noRd
isolated_levels <- function(v, gap, ref = v) {
  a <- abs(ref)
  if (sum(!is.na(a)) < 6) return(rep(FALSE, length(v)))
  (abs(v) > gap * stats::quantile(a, 0.8, na.rm = TRUE, names = FALSE)) %in% TRUE
}

# The frame on one axis: the core active levels and the centre; then the supplementary levels and
# clusters only a little beyond (15 % of the core's span), and the central 95 % of the cloud's
# weight; then rounded outward to a readable step.
#' @keywords internal
#' @noRd
frame_lim <- function(v, core, near, w_cloud = NULL, v_cloud = NULL) {
  # a graph drawing no active level (a PCA biplot without its arrows) is framed on its
  #   supplementary levels and clusters, and its cloud
  if (!any(core %in% TRUE)) core <- near
  r <- range(c(0, v[core]), na.rm = TRUE)
  span <- diff(r)
  if (is.finite(span) && span >= 1e-10) {
    nv <- v[near]
    nv <- nv[!is.na(nv) & nv >= r[1] - 0.15 * span & nv <= r[2] + 0.15 * span]
    r <- range(c(r, nv))
  }
  if (length(v_cloud) != 0) r <- range(c(r, weighted_quantile(v_cloud, w_cloud, c(0.025, 0.975))))
  # an axis without variance (an analysis of one dimension) has no frame to propose
  if (!is.finite(diff(r)) || diff(r) < 1e-10) return(r)
  step <- 10^floor(log10(diff(r))) / 5
  # rounded outward, with a hair of tolerance so a level on a round value stays inside
  c(floor(r[1] / step + 1e-9) * step, ceiling(r[2] / step - 1e-9) * step)
}

# The quantiles of a weighted cloud: the points of an MCA weigh their individuals.
#' @keywords internal
#' @noRd
weighted_quantile <- function(v, w, probs) {
  ok <- !is.na(v) & !is.na(w)
  v <- v[ok]
  w <- w[ok]
  o <- order(v)
  cw <- cumsum(w[o]) / sum(w)
  vapply(probs, function(p) v[o][which(cw >= p)[1]], numeric(1))
}

#' @export
print.ggfacto_lims <- function(x, ...) {
  with_gda_lang(x$lang, function(lg) {
    num <- function(v) gda_num(format(round(v, 2), nsmall = 2, trim = TRUE), lg)
    # the limits are R code, to copy: a decimal point in every language
    lim <- function(l) paste0("c(", format(l[1]), ", ", format(l[2]), ")")
    o <- x$outside
    if (nrow(o) == 0) {
      cat(gettextf("Axes %d and %d: every point fits in the frame of the active levels.",
                   x$axes[1], x$axes[2]), "\n", sep = "")
      return(invisible(x))
    }
    cat(gettextf("Axes %d and %d: frame proposed, xlim = %s, ylim = %s.",
                 x$axes[1], x$axes[2], lim(x$xlim), lim(x$ylim)), "\n", sep = "")
    what <- c(
      rare    = gettext("a rare active level, standing alone: it may make the axis by itself. Merge it or make it supplementary, then redo the analysis."),
      axis    = gettext("an active level standing alone, which makes much of the axis: the axis may be this level's. Review the active variables before reading it."),
      keep    = gettext("an active level standing alone: if the analysis keeps it, frame the graph on the others."),
      sup     = gettext("a supplementary level far from the active ones: frame the graph on the active levels."),
      clust   = gettext("a cluster far from the active levels: frame the graph on the active levels."))
    lv <- o[o$diagnosis != "profile", ]
    for (i in seq_len(nrow(lv))) {
      share <- if (is.na(lv$share[i])) "" else
        paste0(", ", gda_num(format(round(100 * lv$share[i], 1), nsmall = 1, trim = TRUE), lg),
               " %")
      cat("- ", lv$vars[i], ": ", lv$lvs[i], " (", num(lv$x[i]), " ; ", num(lv$y[i]), share,
          ") -- ", what[[lv$diagnosis[i]]], "\n", sep = "")
    }
    pr <- o[o$diagnosis == "profile", ]
    if (nrow(pr) != 0) {
      w <- sum(pr$share, na.rm = TRUE)
      cat("- ", gettextf("%d points of the cloud (%s %% of its weight) fall outside: they are not drawn.",
                         nrow(pr), num(100 * w)), "\n", sep = "")
    }
    cat(gettextf("Draw it with xlim = %s, ylim = %s, out_lims_move = TRUE: each level outside sits on the edge, with an arrow pointing to where it really lies.",
                 lim(x$xlim), lim(x$ylim)), "\n", sep = "")
    invisible(x)
  })
}
