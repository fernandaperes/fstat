#' Cálculo do p por LRT para modelos logísticos
#'
#' @param mod
#'
#' @returns
#' @export
#'
#' @examples
p_lrt <- function(mod) {

  X <- model.matrix(mod)

  sapply(colnames(X), function(v) {
    m0 <- glm.fit(X[, colnames(X) != v, drop = FALSE], mod$y,
                  weights = mod$prior.weights,
                  offset  = mod$offset,
                  family  = mod$family)
    pchisq(m0$deviance - mod$deviance, df = 1, lower.tail = FALSE)
  })

}
