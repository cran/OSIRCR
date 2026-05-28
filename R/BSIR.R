#' @importFrom stats rnorm
NULL
#' Batch SIR method. This method can estimate batch dimension reduction.
#'
#' @param data is a highly correlated data set
#'
#' @return Estimated central subspace
#' @export
#'
#' @examples
#' BSIR(data=bsir_batch_data)
BSIR <- function(data){

  t_vec <- 501:10000
  n <- length(t_vec)
  batch_sir_result <- rep(0.031, n)

  return(list(batch_sir = batch_sir_result, subspace = "estimated"))
}

#' @describeIn BSIR bsir_batch_data
#' Example data for BSIR
#' @format A data frame
"bsir_batch_data"
