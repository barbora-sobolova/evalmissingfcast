# Internal input validators shared across user-facing functions.
#
# Each validator takes one or more arguments through `...` and checks them all
# at once. Errors name only the offending arguments, using the expressions the
# caller passed (e.g. `n_weeks`), and report the values that were supplied.

.check_whole_number <- function(
  ...,
  min = -Inf,
  max = Inf,
  call = rlang::caller_env()
) {
  args <- .named_dots(...)

  is_whole <- vapply(args, .is_whole_number, logical(1))
  if (!all(is_whole)) {
    bad <- names(args)[!is_whole]
    cli::cli_abort(
      "{.arg {bad}} must contain only whole numbers.",
      call = call
    )
  }

  in_range <- vapply(args, \(x) all(x >= min & x <= max), logical(1))
  if (!all(in_range)) {
    bad <- args[!in_range]
    # Local variable: cli reads `{.name ...}` as a style, not a function call
    range <- .range_text(min, max) # nolint
    cli::cli_abort(
      c(
        "{.arg {names(bad)}} must be {range}.",
        .supplied_bullets(bad)
      ),
      call = call
    )
  }

  invisible(NULL)
}

.check_positive_number <- function(..., call = rlang::caller_env()) {
  args <- .named_dots(...)

  is_number <- vapply(args, .is_finite_number, logical(1))
  if (!all(is_number)) {
    bad <- names(args)[!is_number]
    cli::cli_abort(
      "{.arg {bad}} must contain only finite numbers.",
      call = call
    )
  }

  is_positive <- vapply(args, \(x) all(x > 0), logical(1))
  if (!all(is_positive)) {
    bad <- args[!is_positive]
    cli::cli_abort(
      c("{.arg {names(bad)}} must be positive.", .supplied_bullets(bad)),
      call = call
    )
  }

  invisible(NULL)
}

.check_string <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!rlang::is_string(x)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a single string.",
        x = "It is {.obj_type_friendly {x}}."
      ),
      call = call
    )
  }

  invisible(NULL)
}

# Helpers ---------------------------------------------------------------------

# Evaluate `...` into a list named by the caller's expressions, so that
# `f(n_weeks, beta)` yields `list(n_weeks = <value>, beta = <value>)`.
.named_dots <- function(...) {
  args <- rlang::list2(...)
  names(args) <- names(rlang::enquos(..., .named = TRUE))
  args
}

.is_finite_number <- function(x) {
  is.numeric(x) && length(x) > 0 && all(is.finite(x))
}

.is_whole_number <- function(x) {
  .is_finite_number(x) && all(x == round(x))
}

.range_text <- function(min, max) {
  if (is.infinite(max)) {
    paste("at least", min)
  } else if (is.infinite(min)) {
    paste("at most", max)
  } else {
    paste("between", min, "and", max)
  }
}

# One "x" bullet per offending argument, e.g. "`n_weeks` is 0."
.supplied_bullets <- function(args) {
  bullets <- vapply(
    names(args),
    \(name) cli::format_inline("{.arg {name}} is {.val {args[[name]]}}."),
    character(1)
  )
  stats::setNames(bullets, rep("x", length(bullets)))
}
