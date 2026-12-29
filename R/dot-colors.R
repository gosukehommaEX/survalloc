#' Colors of the Plots
#'
#' @param n Number of colors.
#'
#' @return Vector of \code{n} colors that are distinguishable with color
#'   vision deficiency; the colors are recycled after the seventh.
#'
#' @noRd
.colors <- function(n) {
  rep_len(c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9",
            "#000000"), n)
}
