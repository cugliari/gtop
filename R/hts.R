#' Prediction conciliation by ...n.
#' 
#' Uses a simple L2 projection to reconciliate hierarchical time
#' series forecasts.
#' 
#' @param preds_indiv : K-length vector with predictions ybar_1,...,ybar_K for individual regions
#' @param pred_total  : number with prediction ybar_* for the total consumption
#' @return A vector with the reconciliated predictions for the 
#'         individuals and the total.
#' @references Hydman et al. (xxx) 
#' @examples
#' K <- 5
#' hts(preds_indiv = rep(0, K), 1)

hts <- function(preds_indiv, pred_total) {
  K <- length(preds_indiv)
  S      <- rbind(rep(1, K), diag(K))
  y      <- c(pred_total, preds_indiv)
  # OLS reconciliation: bottom-level = (S'S)^{-1} S' y
  bottom <- as.numeric(solve(crossprod(S), crossprod(S, y)))
  return(c(bottom, sum(bottom)))
}


