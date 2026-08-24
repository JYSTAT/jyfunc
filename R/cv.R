#' Coefficient of Variation
#'
#' Computes the coefficient of variation (CV), defined as the ratio of the
#' standard deviation to the mean. The CV expresses variability relative to
#' the mean, which makes it useful when comparing the spread of variables
#' measured on different scales.
#'
#' @param x A numeric vector with at least two non-missing values.
#' @param na.rm Logical. Should missing values be removed before the
#'   computation? Defaults to `FALSE`.
#'
#' @return A single numeric value representing the standard deviation of `x`
#'   divided by its mean. Returns `NA` if `x` contains missing values and
#'   `na.rm = FALSE`.
#'
#' @details
#' The coefficient of variation is calculated as
#' \deqn{CV = \frac{s}{\bar{x}},}
#' where \eqn{s} is the sample standard deviation and \eqn{\bar{x}} is the
#' sample mean.
#'
#' The coefficient of variation is undefined when the mean is zero. In this
#' case, the function returns an error rather than `Inf`.
#'
#' @seealso [desc_stats()] for a broader summary of a numeric vector.
#'
#' @examples
#' cv(c(10, 12, 14, 11, 13))
#'
#' # Handle missing values
#' x <- c(10, 12, NA, 11)
#' cv(x)
#' cv(x, na.rm = TRUE)
#'
#' @export
cv <- function(x, na.rm = FALSE) {

  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.", call. = FALSE)
  }

  if (na.rm) {
    x <- x[!is.na(x)]
  }

  if (length(x) < 2L) {
    stop("`x` must have at least 2 non-missing values.", call. = FALSE)
  }

  m <- mean(x)

  if (isTRUE(all.equal(m, 0))) {
    stop(
      "The coefficient of variation is undefined when the mean is 0.",
      call. = FALSE
    )
  }

  stats::sd(x) / m
}
