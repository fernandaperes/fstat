#' Calcula o R2 marginal proposto por Zheng (2000) para GEE
#'
#' @param mod
#'
#' @returns
#' @export
#'
#' @examples
r2_zheng_gee <- function(mod){

  y_obs <- mod$y
  y_hat <- predict(mod, type = "response")
  y_bar <- mean(y_obs, na.rm = TRUE)

  R2_m <- 1 - (sum((y_obs - y_hat)^2, na.rm = TRUE) /
                 sum((y_obs - y_bar)^2, na.rm = TRUE))

  return(list(R2_marginal = R2_m))

}
