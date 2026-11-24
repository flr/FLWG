# utilities.R - Format table numbers and summarise iterations
# FLWG/R/utilities.R

# Authors: Ernesto JARDIM <ernesto.jardim@ipma.pt>
#          Colin MILLAR <colin.millar@ices.dk>
#          Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

#' Format numbers for report tables
#'
#' Values below 10 are rounded with `icesAdvice::icesRound`, values of 10 and
#' above are rounded to whole numbers with a comma as thousands separator.
#'
#' @param v numeric vector to format.
#'
#' @return A character vector of the same length as `v`.
#'
#' @seealso [icesAdvice::icesRound()]
#' @export
#' @examples
#' table_numbers(c(2.63, 17.1, 1234.5, 1234567.8))
table_numbers <- function(v) {

  out <- as.character(icesAdvice::icesRound(v))
  big <- which(abs(v) >= 10)

  out[big] <- format(base::round(v[big]), big.mark=",",
    scientific=FALSE, trim=TRUE)

  return(out)
}

#' Median and MAD across iterations
#'
#' Computes the median and median absolute deviation (MAD) of the iterations
#' for each cell of an `FLQuant`, with the first five dimensions kept.
#'
#' @param x An `FLQuant` with iterations (dimension 6).
#' @param constant Scale factor passed to [stats::mad()]. The default of 1
#'   returns the raw median absolute deviation.
#'
#' @return An array with dimensions `c(2, dim(x)[1:5])`, where `[1, , , , , ]`
#'   holds the medians and `[2, , , , , ]` the MADs.
#'
#' @keywords internal
.median_mad <- function(x, constant=1)
  apply(x@.Data, 1:5, function(v)
    c(stats::median(v), stats::mad(v, constant=constant)))
