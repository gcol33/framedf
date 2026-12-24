#' Show Relationships Found by `triage()`
#'
#' Prints a structured listing of the relationship findings, grouped by
#' kind: meaningful, suspicious, structural, weak, and negligible, followed
#' by the ignored columns. Each pair is described qualitatively (direction,
#' strength, stability, method).
#'
#' Numeric evidence (correlation coefficients, F-statistics, p-values) is
#' available on the returned object; the printed view is meant to be
#' skimmable.
#'
#' @param x A `frame_df` object.
#' @param ... Additional arguments (unused).
#' @return The list of printed findings, invisibly.
#'
#' @examples
#' set.seed(1)
#' df <- data.frame(
#'   x = rnorm(100),
#'   y = rnorm(100)
#' )
#' df$z <- 0.8 * df$x + 0.2 * stats::rnorm(100)
#' relationships(triage(df))
#' @export
relationships <- function(x, ...) UseMethod("relationships")

#' @param min_strength Minimum strength to display: `"negligible"`,
#'   `"weak"`, `"moderate"`, or `"strong"`. The default is `"weak"`, or
#'   `"negligible"` when `kind = "negligible"`. Structural relationships are
#'   always shown.
#' @param kind Restrict to a single kind: `"meaningful"`, `"suspicious"`,
#'   `"structural"`, `"weak"`, `"negligible"`, `"ignored"`, or `NULL` (all).
#' @rdname relationships
#' @export
relationships.frame_df <- function(x, min_strength = NULL,
                                   kind = NULL, ...) {
  kinds <- c(.relationship_kinds, "ignored")
  if (!is.null(kind) &&
      (!is.character(kind) || length(kind) != 1L || !kind %in% kinds)) {
    stop("`kind` must be NULL or one of ",
         paste0('"', kinds, '"', collapse = ", "))
  }
  if (is.null(min_strength)) {
    min_strength <- if (identical(kind, "negligible")) "negligible" else "weak"
  }
  rank <- c(negligible = 0L, weak = 1L, moderate = 2L, strong = 3L,
            structural = 3L)
  if (!is.character(min_strength) || length(min_strength) != 1L ||
      !min_strength %in% names(rank)) {
    stop("`min_strength` must be one of ",
         paste0('"', setdiff(names(rank), "structural"), '"', collapse = ", "))
  }
  cutoff <- rank[[min_strength]]

  findings <- Filter(function(f) {
    s <- rank[[f$strength]]
    if (is.null(s)) s <- 0L
    s >= cutoff && (is.null(kind) || (f$kind %||% "") == kind)
  }, x$relationship_findings)

  cat("Relationships\n\n")

  any_shown <- FALSE
  for (k in .relationship_kinds) {
    block <- Filter(function(f) (f$kind %||% "") == k, findings)
    if (length(block) == 0L) next
    any_shown <- TRUE
    .section(k)
    for (f in block) {
      .print_relationship_block(f)
    }
  }

  if (is.null(kind) || kind == "ignored") {
    if (length(x$ignored_cols) > 0L) {
      any_shown <- TRUE
      .section("ignored")
      .print_ignored_pairs(x)
    }
  }

  if (!any_shown) {
    message("No relationships meet the criteria.")
  }

  invisible(findings)
}

# Kinds of finding in print order. The overview printed by print.frame_df()
# shows the notable ones only.
.notable_kinds      <- c("meaningful", "suspicious", "structural")
.relationship_kinds <- c(.notable_kinds, "weak", "negligible")

# Each pair gets a short structured block:
#   y ~ x
#     direction: positive
#     strength:  strong
#     stability: high
#     method:    numeric screening
.print_relationship_block <- function(f) {
  cat(.relationship_header(f), "\n", sep = "")
  fields <- .relationship_fields(f)
  for (nm in names(fields)) {
    cat(sprintf("  %s: %s\n", nm, fields[[nm]]))
  }
  cat("\n")
}

# A multi-target finding has several response columns; they are listed
# separated by commas on the left-hand side.
.relationship_header <- function(f) {
  y <- if (f$type == "multi_target") {
    paste(f$evidence$targets, collapse = ", ")
  } else {
    f$y
  }
  sprintf("%s ~ %s", y, f$x)
}

# The fields shown for one finding, by finding type, in print order.
# Fields without a value are dropped.
.relationship_fields <- function(f) {
  stability <- f$stability %||% "high"
  concern   <- f$concern %||% NA_character_
  fields <- switch(f$type,
    numeric_numeric = list(
      direction = f$direction,
      strength  = f$strength,
      stability = stability,
      method    = if (isTRUE(f$adjusted)) "numeric screening (adjusted)"
                  else "numeric screening"
    ),
    categorical_numeric = list(
      pattern   = "group effect",
      strength  = f$strength,
      stability = stability,
      method    = "categorical numeric screen",
      concern   = concern
    ),
    drift = list(
      pattern   = "temporal spatial drift",
      strength  = f$strength,
      stability = stability,
      method    = "drift screen",
      concern   = concern
    ),
    compositional = list(
      pattern   = "constrained complement",
      concern   = if (is.na(concern)) "compositional relationship" else concern,
      method    = "compositional sum check"
    ),
    confounded = list(
      pattern        = "weakens after adjustment",
      direction      = f$direction,
      strength       = f$strength,
      `adjusted for` = paste(f$adjustment_vars, collapse = ", "),
      method         = "partial regression screen",
      concern        = concern
    ),
    nonlinear = list(
      pattern   = "curved relationship",
      strength  = f$strength,
      stability = stability,
      method    = "quadratic screen",
      concern   = concern
    ),
    multi_target = list(
      pattern   = "group effect on several columns",
      strength  = f$strength,
      stability = stability,
      method    = "categorical numeric screen",
      concern   = concern
    ),
    cat_cat = list(
      pattern   = "association between categories",
      strength  = f$strength,
      stability = stability,
      method    = "Cramer's V screen"
    ),
    list(
      strength  = f$strength,
      stability = stability,
      method    = f$type,
      concern   = concern
    )
  )
  fields[!vapply(fields, function(v) is.null(v) || is.na(v), logical(1L))]
}

.print_ignored_pairs <- function(x) {
  roles <- x$roles
  for (nm in x$ignored_cols) {
    reason <- .role_ignore_reason(roles[[nm]])
    if (is.null(reason)) reason <- paste0("role = ", roles[[nm]])
    # Pick a representative measurement column to make the pair concrete,
    # mirroring the example output style ("X ~ measurement").
    target <- .pick_target_for(x)
    if (is.null(target)) {
      cat(sprintf("%s\n  reason: %s\n\n", nm, reason))
    } else {
      cat(sprintf("%s ~ %s\n  reason: %s\n\n", nm, target, reason))
    }
  }
}

.pick_target_for <- function(x) {
  # Pick the first measurement column as a generic stand-in.
  meas <- names(x$roles)[x$roles %in% c("measurement", "compositional")]
  if (length(meas) == 0L) return(NULL)
  meas[[1]]
}
