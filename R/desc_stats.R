#' One-Row Summary of a Numeric Vector
#'
#' Returns a compact one-row data frame containing the number of non-missing
#' observations, number of missing values, and common measures of location
#' and spread.
#'
#' @param x A numeric vector.
#' @param digits A non-negative integer specifying the number of decimal
#'   places used to round the summary statistics. Defaults to `2`.
#'
#' @return A one-row `data.frame` with the following columns:
#'   `n`, `n_miss`, `mean`, `sd`, `median`, `min`, and `max`.
#'
#' @details
#' Missing values are excluded when calculating the summary statistics.
#' The column `n` gives the number of non-missing observations, whereas
#' `n_miss` gives the number of missing observations.
#'
#' @seealso [cv()] for calculating the coefficient of variation.
#'
#' @examples
#' x <- c(10, 12, 14, NA, 11, 13)
#'
#' desc_stats(x)
#' desc_stats(x, digits = 4)
#'
#' @export
desc_stats <- function(x, digits = 2) {

  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.", call. = FALSE)
  }

  if (length(digits) != 1L ||
      !is.numeric(digits) ||
      is.na(digits) ||
      digits < 0 ||
      digits != as.integer(digits)) {
    stop("`digits` must be a non-negative integer.", call. = FALSE)
  }

  x_clean <- x[!is.na(x)]

  if (length(x_clean) == 0L) {
    stop("`x` has no non-missing values.", call. = FALSE)
  }

  out <- data.frame(
    n      = length(x_clean),
    n_miss = sum(is.na(x)),
    mean   = mean(x_clean),
    sd     = stats::sd(x_clean),
    median = stats::median(x_clean),
    min    = min(x_clean),
    max    = max(x_clean)
  )

  stat_cols <- c("mean", "sd", "median", "min", "max")

  out[stat_cols] <- lapply(
    out[stat_cols],
    round,
    digits = digits
  )

  out
}
