#' Despike a vector
#'
#'
#' @param vec                   A list of numbers
#' @param sw_method             The method of despiking
#' @param sw_arguments_hampel   Arguments for \code{hampel} method
#'
#' @return out                  \code{vec} with spikes removed
#' @export
#'
#' @examples
#' vec <- rnorm(100); vec[20] <- 10; vec[60] <- -5;
#' out <-
#'   e_calc_despike(
#'     vec
#'   , sw_method = c("hampel")[1]
#'   , sw_arguments_hampel = list(k = 4, t0 = 3)
#'   )
#'
#' dat <-
#'   tibble::tibble(
#'     id      = 1:100
#'   , org     = vec
#'   , despike = out
#'   ) |>
#'   tidyr::pivot_longer(
#'     cols      = -id
#'   , names_to  = "name"
#'   , values_to = "value"
#'   ) |>
#'   dplyr::mutate(
#'     name = name |> factor(levels = c("org", "despike"))
#'   )
#'
#' p <- ggplot(dat, aes(x = id, y = value, color = name))
#' p <- p + theme_bw()
#' p <- p + geom_line(alpha = 1, linewidth = 1)
#' p <- p + theme(legend.position = "bottom") # "none"
#' print(p)
#'
e_calc_despike <-
  function(
    vec
  , sw_method = c("hampel")[1]
  , sw_arguments_hampel = list(k = 7, t0 = 1)
  ) {

  # Hampel Filter
  # Median absolute deviation (MAD) outlier in Time Series
  # x = numeric vector representing a time series
  # k = window length 2*k+1 in indices
  # t0 = threshold, default is 3 (Pearson's rule), see below.
  out <-
    pracma::hampel(
      x   = vec
    , k   = sw_arguments_hampel$k
    , t0  = sw_arguments_hampel$t0
    )$y

  return(out)
} # e_calc_despike
