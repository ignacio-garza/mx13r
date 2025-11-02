#' Deseasonalize a column in a tidy format usin X13-ARIMA-SEATS
#'
#' @param data numerical, a column with a time series.
#' @param start numerical, a vector with a year %Y and a month %m, argument passed to stats::ts().
#' @param frequency numerical, the number of observations in a year, argument passed to stats::ts().
#' @param ... Arguments passed to seasonal::seas().
#'
#' @return
#' The input \code{df} with a new numeric column containing the
#' seasonally adjusted series.
#'
#' @examples
#' library(tibble)
#' library(dplyr)
#'
#' set.seed(123)
#' n <- 12 * 10
#'
#' df <- tibble(
#'   fecha = seq.Date(as.Date("1993-01-01"), by = "month", length.out = n),
#'   index = 100 + seq_len(n) * 0.2 + sin(pi * (seq_len(n) %% 12) / 12) + rnorm(n)
#'   )
#'
#' df |>
#'   mutate(
#'     index_sa = deseasonalize(indice, start = c(1993, 1), frequency = 12)
#'   )
#'
#' @importFrom seasonal seas
#' @export
deseasonalize <- function(data, start = c(2003, 1), frequency = 12, ...) {
  data_sa <- data |>
    stats::ts(start = start, frequency = frequency) |>
    seasonal::seas(...) |>
    stats::predict() |>
    as.vector()
  return(data_sa)
}
