# PURPOSE: Internal helpers shared across the package -- factor cleaning, the <tidy-select> reader
#   of variable arguments, weighted variance, and the base-R string functions that replaced stringr.
# ROLE: Leaf module. Depends on nothing in the package; every other file in R/ may call it.
# KEY CONSTRAINTS:
#   - The string helpers reproduce stringr's semantics, NOT base R's. See their section comment
#     and tests/testthat/test-str-shim.R before changing one.
#   - Vendored code is credited in place (stringr, tidyselect).
# See: dev/dependency-audit.md for why stringr, stringi and ggforce are gone.



#Fonctions and options to work with factors and lists -------------

#' A regex pattern to clean the names of factors.
#' @keywords internal
# @export
cleannames_condition <- function() {
   "^[^- ]+-(?![[:lower:]])|^[^- ]+(?<![[:lower:]])-| *\\(.+\\)"
}



# === SECTION: String helpers ==================================================

# Base-R stand-ins for the twelve stringr functions this package used, so stringr
# (and through it stringi) is not a dependency. Semantics are stringr's, not base R's:
# each one is parity-tested against the documented stringr behaviour in
# tests/testthat/test-str-shim.R. Do not "simplify" these to bare paste0()/sub()/formatC()
# -- every deviation below is load-bearing and was measured.
#
# Reimplemented from the stringr API (MIT licence: https://stringr.tidyverse.org/LICENSE.html).
# Thanks to Hadley Wickham and the stringr authors.

# DESIGN: str_c() propagates NA where paste0() would render the string "NA", and returns
# character(0) for a zero-length input where paste0() returns a length-1 string. Several
# callers use that NA as a guard (a name later dropped by !is.na(), a replace_na() to "").
#' @keywords internal
str_c <- function(..., sep = "", collapse = NULL) {
  args <- Filter(Negate(is.null), list(...))
  if (length(args) == 0L) return(character(0))
  if (any(lengths(args) == 0L)) {
    return(if (is.null(collapse)) character(0) else paste(character(0), collapse = collapse))
  }
  out <- do.call(paste, c(args, list(sep = sep, collapse = collapse)))
  n   <- max(lengths(args))
  na  <- Reduce(`|`, lapply(args, function(a) rep_len(is.na(a), n)))
  if (is.null(collapse)) { out[na] <- NA_character_ } else if (any(na)) { out <- NA_character_ }
  out
}

# DESIGN: base sub()/gsub()/grepl() take only pattern[1] (with a warning); stringr recycles
# pattern element-wise against string. Used where a per-row prefix is stripped.
str_vapply <- function(fn, string, pattern, replacement = NULL, out_chr = TRUE) {
  n <- max(length(string), length(pattern))
  string <- rep_len(string, n); pattern <- rep_len(pattern, n)
  if (is.null(replacement)) {
    out <- mapply(function(s, p) fn(p, s), string, pattern, USE.NAMES = FALSE)
  } else {
    replacement <- rep_len(replacement, n)
    out <- mapply(function(s, p, r) fn(p, r, s), string, pattern, replacement, USE.NAMES = FALSE)
  }
  if (out_chr) as.character(out) else as.logical(out)
}

# WARNING: perl = TRUE is mandatory throughout, not a preference. cleannames_condition()
# uses lookahead and lookbehind, which base TRE cannot compile at all -- it errors.
#' @keywords internal
str_detect <- function(string, pattern, negate = FALSE) {
  out <- if (length(pattern) > 1L) {
    str_vapply(function(p, s) grepl(p, s, perl = TRUE), string, pattern, out_chr = FALSE)
  } else {
    grepl(pattern, string, perl = TRUE)
  }
  out[is.na(string)] <- NA
  if (negate) !out else out
}

#' @keywords internal
str_replace <- function(string, pattern, replacement) {
  if (length(pattern) > 1L || length(replacement) > 1L) {
    return(str_vapply(function(p, r, s) sub(p, r, s, perl = TRUE), string, pattern, replacement))
  }
  sub(pattern, replacement, string, perl = TRUE)
}

#' @keywords internal
str_replace_all <- function(string, pattern, replacement) {
  if (length(pattern) > 1L || length(replacement) > 1L) {
    return(str_vapply(function(p, r, s) gsub(p, r, s, perl = TRUE), string, pattern, replacement))
  }
  gsub(pattern, replacement, string, perl = TRUE)
}

#' @keywords internal
str_remove <- function(string, pattern) str_replace(string, pattern, "")

#' @keywords internal
str_remove_all <- function(string, pattern) str_replace_all(string, pattern, "")

# DESIGN: regmatches() drops non-matches, returning a vector SHORTER than its input, which
# silently corrupts a mutate() and can error a case_when(). Fill NA and place only the hits.
#' @keywords internal
str_extract <- function(string, pattern) {
  m   <- regexpr(pattern, string, perl = TRUE)
  out <- rep(NA_character_, length(string))
  hit <- !is.na(m) & m != -1L
  out[hit] <- regmatches(string, m)
  out[is.na(string)] <- NA_character_
  out
}

# DESIGN: padding lines up a few tooltip lines (the contributions, a PCA arrow's coordinates, the 3D
# PCA's), so it must be exact; a tooltip BODY is a table and needs none. formatC() cannot do what is
# needed here: it errors on a vector `width` (used with a per-row max_length column). strrep() is
# vectorised over both arguments. Like str_pad(), this never truncates.
#' @keywords internal
str_pad <- function(string, width, side = c("left", "right", "both"), pad = " ") {
  side   <- match.arg(side)
  string <- as.character(string)
  n      <- max(length(string), length(width))
  string <- rep_len(string, n); width <- rep_len(width, n)
  short  <- pmax(0L, width - nchar(string, type = "chars"))
  short[is.na(string)] <- 0L
  out <- switch(
    side,
    left  = paste0(strrep(pad, short), string),
    right = paste0(string, strrep(pad, short)),
    both  = paste0(strrep(pad, floor(short / 2)), string, strrep(pad, ceiling(short / 2)))
  )
  out[is.na(string)] <- NA_character_
  out
}

#' @keywords internal
str_length <- function(string) nchar(string, type = "chars")

# DESIGN: substr() cannot take negative indices, and ifelse() returns a result as long as its
# TEST, so a scalar start against a vector string would silently collapse to length 1.
# Recycle everything to a common length first.
#' @keywords internal
str_sub <- function(string, start = 1L, end = -1L) {
  n  <- nchar(string, type = "chars")
  ln <- max(length(string), length(start), length(end))
  n <- rep_len(n, ln); start <- rep_len(start, ln); end <- rep_len(end, ln)
  string <- rep_len(string, ln)
  s <- ifelse(start < 0L, pmax(1L, n + start + 1L), pmax(1L, start))
  e <- ifelse(end   < 0L, n + end + 1L,             pmin(n, end))
  out <- substr(string, s, e)
  out[is.na(string)] <- NA_character_
  out
}

#' @keywords internal
str_squish <- function(string) gsub("\\s+", " ", trimws(string), perl = TRUE)

# NOTE: stringr took locale = "en"; toupper() follows the session locale instead.
#' @keywords internal
str_to_upper <- function(string, locale = "en") toupper(string)


# Is a captured argument given at all? Missing, NULL or empty (`c()`, `character()`) is not; a
# selection is, never evaluated outside its data frame; a symbol is when it names a column or a
# non-empty value.
quo_given <- function(quo) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) return(FALSE)
  expr <- rlang::quo_get_expr(quo)
  if (rlang::is_call(expr)) return(!(rlang::is_call(expr, c("c", "character")) && length(expr) == 1))
  tryCatch(length(rlang::eval_tidy(quo)) != 0, error = function(e) TRUE)
}

# The column names a <tidy-select> argument names in `data`, as in tab(). A symbol holding a
# character vector (`sup_vars = my_vars`) reads as all_of(), silently: the course writes its lists
# of variables once, in an object, and passes it to the analysis, the graph and clust_tab() alike.
# DESIGN: every selector of the package goes through here -- active_vars, sup_vars, row_vars --, so
#   that one object of names works everywhere, without all_of() and without tidyselect's notice.
select_vars <- function(quo, data) {
  if (!quo_given(quo)) return(character())
  expr <- rlang::quo_get_expr(quo)
  if (is.symbol(expr) && !as.character(expr) %in% names(data)) {
    value <- tryCatch(rlang::eval_tidy(quo), error = function(e) NULL)
    if (is.character(value)) quo <- rlang::quo(tidyselect::all_of(!!value))
  }
  names(tidyselect::eval_select(quo, data))
}


#tidyselect:::where
# MIT + Lience : https://tidyselect.r-lib.org/LICENSE.html
# Thanks to Hadley Wickham and Lionel Henry
#' @keywords internal
where <- function (fn)
{
  predicate <- rlang::as_function(fn)
  function(x, ...) {
    out <- predicate(x, ...)
    if (!rlang::is_bool(out)) {
      rlang::abort("`where()` must be used with functions that return `TRUE` or `FALSE`.")
    }
    out
  }
}


#' @keywords internal
unbrk <- "\u202f" # narrow no-break space




# The weighted (maximum-likelihood) variance, as Hmisc::wtd.var(method = "ML").
# WARNING: `na.rm` drops a missing value's WEIGHT too: summing every weight under the observed
#   deviations alone gave the variance a missing value placed at the mean would have.
#' @keywords internal
weighted.var <- function(x, wt, na.rm = FALSE) {
  if (na.rm) {
    ok <- !is.na(x) & !is.na(wt)
    x  <- x[ok]
    wt <- wt[ok]
  }
  round(sum(wt * (x - stats::weighted.mean(x, wt))^2) / sum(wt), 10)
}


# Soft-deprecated names and forms ------------------------------------

# One warning per session per former name, the way lifecycle::deprecate_soft() behaves, without
# taking lifecycle as a dependency. Each notice is one line, pointing to the guide for the new usage.
deprecated_args_warned <- new.env(parent = emptyenv())

GGFACTO_GUIDE <- "https://bricenocenti.github.io/ggfacto/articles/ggfacto.html"

#' @keywords internal
#' @noRd
deprecated_notice <- function(key, msg) {
  if (!isTRUE(deprecated_args_warned[[key]])) {
    assign(key, TRUE, envir = deprecated_args_warned)
    warning(msg, " See ", GGFACTO_GUIDE, call. = FALSE)
  }
  invisible(NULL)
}

# A former function name, or with `msg` a former calling form.
#' @keywords internal
#' @noRd
deprecated_fn <- function(old, new, msg = str_c(old, "() is deprecated: use ", new, "().")) {
  deprecated_notice(str_c("fn::", old), msg)
}

# A renamed argument: callers pass the OLD argument's value and get it back; the caller does the
# missing() test, since missing() only works in its own frame.
#' @keywords internal
#' @noRd
renamed_arg <- function(value, old, new, fn) {
  deprecated_notice(str_c(fn, "::", old),
                    str_c(fn, "(", old, " =) is deprecated: use `", new, "`."))
  value
}

# Why this exists: the 3D views pick one scene LIST by a scalar condition; dplyr::case_when() would
# recycle the condition over the list's elements, which dplyr 1.2 deprecates.
first_case <- function(...) {
  for (f in list(...)) {
    if (isTRUE(rlang::eval_tidy(rlang::f_lhs(f), env = rlang::f_env(f)))) {
      return(rlang::eval_tidy(rlang::f_rhs(f), env = rlang::f_env(f)))
    }
  }
  NULL
}
