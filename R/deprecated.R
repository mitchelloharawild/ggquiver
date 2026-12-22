# Warn about the deprecated arguments that are used, with an error if their replacements are used too
check_deprecated <- function(fn, deprecated, supplied, user_env) {
  force(user_env)
  replacements <- list(center = "pivot", rescale = "normalize", vecsize = c("scale_to", "scale"))
  for (arg in names(deprecated)) {
    both <- intersect(replacements[[arg]], supplied)
    if (length(both) > 0) {
      cli::cli_abort(c(
        "{.arg {arg}} cannot be used with {.arg {both}}.",
        "i" = "{.arg {arg}} is deprecated, so remove it from {.fn {fn}}."
      ), call = NULL)
    }
  }

  if ("center" %in% names(deprecated)) {
    pivot <- if (isTRUE(deprecated$center)) 0.5 else 0
    lifecycle::deprecate_warn(
      "1.0.0", paste0(fn, "(center)"), paste0(fn, "(pivot)"),
      details = c("i" = paste0("Replace `center = ", deprecated$center, "` with `pivot = ", pivot, "`.")),
      user_env = user_env
    )
  }
  if ("rescale" %in% names(deprecated)) {
    lifecycle::deprecate_warn(
      "1.0.0", paste0(fn, "(rescale)"),
      details = c(
        "i" = "`normalize = TRUE` draws arrows of equal length that keep their direction.",
        "!" = "It is not equivalent to `rescale = TRUE`, which changes arrow directions."
      ),
      user_env = user_env
    )
  }
  if ("vecsize" %in% names(deprecated)) {
    size <- deprecated$vecsize
    new <- if (is.null(size)) {
      "scale_to = \"auto\""
    } else if (size == 0) {
      "scale_to = \"data\""
    } else {
      paste0("scale_to = \"spacing\", scale = ", size)
    }
    lifecycle::deprecate_warn(
      "1.0.0", paste0(fn, "(vecsize)"),
      I("the `scale_to` and `scale` arguments"),
      details = c("i" = paste0("Replace `vecsize = ", if (is.null(size)) "NULL" else size, "` with `", new, "`.")),
      user_env = user_env
    )
  }
}
