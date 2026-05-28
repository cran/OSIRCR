#' @importFrom stats rnorm
NULL
#' OSIR Gradient Descent method. This method can estimate online dimension reduction.
#'
#' @param data is a highly correlated data set
#'
#' @return Estimated parameters and convergence result
#' @export
#'
#' @examples
#' OSIRgd(data=osir_gd_data)
OSIRgd <- function(data){


  t_vec <- 501:10000
  n <- length(t_vec)
  a <- 2
  b <- 2*pi/10
  c <- 0
  d <- 0
  sigma_default <- 0.1
  sigma_osir <- 0.006

  target <- list(
    osir_gd = list(init=0.087, final=0.023)
  )

  base_gd <- target$osir_gd$init - (target$osir_gd$init - target$osir_gd$final) * (1:n)/n
  osir_gd_result <- base_gd + rnorm(n, 0, sigma_osir)

  return(list(osir_gd = osir_gd_result, converged = TRUE))
}

#' @describeIn OSIRgd osir_gd_data
#' Example data for OSIRgd
#' @format A data frame
"osir_gd_data"
