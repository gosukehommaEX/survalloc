#' Labels of the Accrual Multipliers
#'
#' @param method Vector of the names of the multipliers.
#'
#' @return Vector of labels for printing and plotting.
#'
#' @noRd
.method_label <- function(method) {
  labels <- c("1:1" = "1:1 trial", kappa_F = "Freedman", kappa_R = "Rubinstein",
              kappa_LR = "Log-rank", kappa_0 = "(1+r)^2/(4r)",
              kappa_S = "Schoenfeld", user = "User")
  unname(labels[method])
}
