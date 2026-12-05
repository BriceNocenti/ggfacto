# PURPOSE: The analyses every test file builds on, computed once and cached.
# ROLE: ggfacto computes no analysis of its own, so every test needs a fitted FactoMineR object
#   first. Building one per test_that() would dominate the suite's runtime.
# KEY CONSTRAINTS:
#   - MCA fixtures use tea[1:6]: six binary questions exercise every code path the eighteen do, and
#     keep the goldens short.
#   - mca_ind() is FactoMineR on the individuals: the reference a fit on the answer profiles must
#     equal, since multiple_correspondence_analysis() feeds FactoMineR the profiles.
#   - The fixtures mirror the datasets the roxygen examples use (tea, mtcars, gss_cat), so a test
#     failure points at a call a user can actually reproduce from the manual.
#   - testthat sources helpers once per worker, so the cache is shared across files.

fx_cache <- new.env(parent = emptyenv())

fx <- function(name, compute) {
  if (is.null(fx_cache[[name]])) assign(name, compute(), envir = fx_cache)
  fx_cache[[name]]
}

# --- the data ----------------------------------------------------------------------------------

fx_tea <- function() fx("tea", function() {
  e <- new.env(); utils::data("tea", package = "FactoMineR", envir = e); e$tea
})

# tea[1:6] are all binary ("Not.breakfast" / "breakfast"). That is deliberate: a battery of yes/no
# items is the ordinary MCA input, and it is the shape that used to break ggmca_initial_dims().
fx_active <- function() names(fx_tea())[1:6]

# tea plus an HCPC cluster column, which is what `clust =` names. Clusters are a column of the data,
# never the HCPC object itself.
fx_tea_clust <- function() fx("tea_clust", function() {
  d <- fx_tea()
  d$clust <- hierarchical_clust(fx_mca(), ncp = 3, nb_clust = 4, tree = FALSE)
  d
})

# A deterministic, non-constant weight, so a weighted result is provably different from an
# unweighted one rather than accidentally equal to it.
fx_tea_wt <- function() fx("tea_wt", function() {
  d <- fx_tea()
  d$w <- rep(c(0.5, 1.5), length.out = nrow(d))
  d
})

# tea with missing answers in two active variables, so the `<VAR>.NA` levels and `excl = NA` have
# something to act on.
fx_tea_na <- function() fx("tea_na", function() {
  d <- fx_tea()
  d$breakfast[1:20] <- NA
  d$lunch[10:40]    <- NA
  d
})

# --- the analyses ------------------------------------------------------------------------------

# The profile fit under a short name. A true alias, never a wrapper: the ingress replays the pipe
# from its caller's frame. MCA2(), the fit on the individuals, is tested apart (test-ingress.R).
fit_mca <- multiple_correspondence_analysis

fx_mca    <- function() fx("mca",    function() fit_mca(fx_tea(), 1:6))
fx_mca_wt <- function() fx("mca_wt", function() fit_mca(fx_tea_wt(), 1:6, wt = "w"))

# An MCA of a SUBSET, piped from a named data frame: it records which of its rows it analysed.
fx_mca_young <- function() fx("mca_young", function() {
  d <- fx_tea()
  d |> dplyr::filter(age < 30) |> multiple_correspondence_analysis(1:6)
})

# FactoMineR::MCA() on the INDIVIDUALS, through ggfacto's own ingress (the `<VAR>.NA` levels, the
# `excl` rule): the reference an analysis fitted on the answer profiles must equal.
mca_ind <- function(data, vars, wt = NULL, excl = NA, ncp = Inf) {
  X <- na_levels(as.data.frame(data[vars]), names(data[vars]))
  FactoMineR::MCA(X, ncp = ncp, row.w = if (!is.null(wt)) data[[wt]], graph = FALSE,
                  excl = excl_index(X, names(X), excl))
}

fx_pca <- function() fx("pca", function() {
  d <- mtcars[1:7]; names(d)[names(d) == "wt"] <- "weight"
  FactoMineR::PCA(d, graph = FALSE)
})

# mtcars with two factors to project and a weight: the PCA a graph of individuals is drawn from.
fx_cars <- function() fx("cars", function() {
  d <- mtcars
  d$cyl  <- factor(d$cyl)
  d$gear <- factor(d$gear)
  d$w    <- rep(c(0.5, 1.5), length.out = nrow(d))
  d
})
fx_pca_vars <- function() c("mpg", "disp", "hp", "drat", "wt", "qsec")
fx_pca2 <- function() fx("pca2", function() {
  PCA2(fx_cars(), tidyselect::all_of(fx_pca_vars()), wt = w)
})

# gss_cat without its non-answers, with a weight that is not exact in binary: the CA's data.
fx_gss_wt <- function() fx("gss_wt", function() {
  d <- forcats::gss_cat |>
    dplyr::filter(!relig %in% c("No answer", "Don't know", "Not applicable"),
                  !partyid %in% c("No answer", "Don't know"))
  d$w <- rep(c(0.7, 1.3, 1.1), length.out = nrow(d))
  d
})
# A table of two row and two column variables: the first of each active, the others supplementary.
fx_tab_multi <- function() fx("tab_multi", function() {
  tabxplor::tab(fx_gss_wt(), c(relig, marital), c(partyid, race), wt = w)
})
fx_ca_multi <- function() fx("ca_multi", function() correspondence_analysis(fx_tab_multi()))
# A juxtaposed table, partyid and race both active, and two religions supplementary.
fx_ca_juxt <- function() fx("ca_juxt", function() {
  correspondence_analysis(tabxplor::tab(fx_gss_wt(), relig, c(partyid, race), wt = w),
                          active_vars = c(relig, partyid, race),
                          sup_levels = c("Other eastern", "Native american"))
})

fx_ca <- function() fx("ca", function() {
  FactoMineR::CA(as.matrix(tabxplor::tab(forcats::gss_cat, race, marital)), graph = FALSE)
})

# --- plot models -------------------------------------------------------------------------------

# A plot model, the messages of a zero-weight or deprecated call aside.
md <- function(...) suppressMessages(ggmca_data(...))

# The handful of ggmca_data() calls the suite makes over and over, cached rather than rebuilt.
# A caller may edit what it gets back: R copies on modify, so the cache cannot be corrupted.
fx_pd <- function(name, ...) {
  args <- list(...)
  fx(paste0("pd_", name), function() suppressMessages(do.call(ggmca_data, args)))
}

fx_pd_plain    <- function() fx_pd("plain",    fx_mca(), fx_tea())
fx_pd_active   <- function() fx_pd("active",   fx_mca(), fx_tea(), active_tables = "active")
fx_pd_sup      <- function() fx_pd("sup",      fx_mca(), fx_tea(), sup_vars = "SPC")
fx_pd_profiles <- function() fx_pd("profiles", fx_mca(), fx_tea(), profiles = TRUE)
fx_pd_clust    <- function() fx_pd("clust",    fx_mca(), fx_tea_clust(),
                                 clust = "clust", profiles = TRUE)

# --- snapshot variants ---------------------------------------------------------------------------

# WARNING: an interpretation table's eigenvalue footer is printed by tabxplor's markdown writer, and
#   its layout (header rows, the bold Total, the closing note) differs between tabxplor's CRAN
#   release and its development build. The four interpretation snapshots keep one file per layout,
#   under _snaps/<variant>/: the probe reads the layout itself, not a version number, which both
#   builds share.
tabxplor_md_variant <- function() fx("md_variant", function() {
  withr::local_options(tabxplor.print = "console")
  out <- utils::capture.output(print(mca_interpret(fx_mca(), axes = 1), n = Inf, width = Inf))
  if (any(grepl("**Note**", out, fixed = TRUE))) "tabxplor-md-dev" else "tabxplor-md-cran"
})

# --- drawing -----------------------------------------------------------------------------------

# Rscript writes Rplots.pdf into the working directory whenever a plot prints with no device open,
# which turns R CMD check into a NOTE. Every test that draws opens this first.
local_null_device <- function(.env = parent.frame()) {
  grDevices::pdf(tempfile(fileext = ".pdf"))
  withr::defer(grDevices::dev.off(), envir = .env)
}

# ggsave2() and ggi(savewidget = TRUE) print the saved file path with writeLines(), which is not
# under test; this keeps the reporter readable.
quietly <- function(expr) {
  utils::capture.output(out <- suppressMessages(force(expr)))
  out
}

# A tooltip read as lines, "level: +diff% value", whatever markup lays it out: a body is an html
# table (R/tooltips.R), a rendered tooltip has its "\n" made <br/>. The tests assert what a tooltip
# SAYS; test-tooltips.R pins the table it is laid out in.
tip_text <- function(x) {
  x <- gsub("<br/>", "\n", x, fixed = TRUE)
  x <- gsub("</?table[^>]*>", "", x)
  x <- gsub("<td class=ggl>[^<]*", "", x)                 # the legend of the figure columns
  x <- gsub("<tr class=ggl><td>", "", x, fixed = TRUE)
  x <- gsub("<tr class=ggh><td(?: colspan=[0-9]+)?>", "\n", x, perl = TRUE)
  # a row: its label, its value, then its difference and its ratio when the table has them; read
  # as "label: diff value", the ratio left out
  x <- gsub(paste0("<tr[^>]*><td>([^\n]*?)<td>((?:(?!<tr|\n).)*?)",
                   "(?:<td>((?:(?!<tr|<td>|\n).)*))?(?:<td>((?:(?!<tr|\n).)*))?(?=<tr|\n|$)"),
            "\n\\1: \\3 \\2", x, perl = TRUE)
  gsub(": {2,}", ": ", x)
}
