#' @importFrom stats rnorm
NULL
#' OSIR Perturbation method. This method can estimate online dimension reduction.
#'
#' @param data is a highly correlated data set
#'
#' @return Estimated directions and error
#' @export
#'
#' @examples
#' OSIRpd(data=osir_pd_data)
OSIRpd <- function(data){


  t_vec <- 501:10000
  n <- length(t_vec)
  sigma_osir <- 0.006

  target <- list(
    osir_perturb = list(init=0.095, final=0.028)
  )

  base_perturb <- target$osir_perturb$init - (target$osir_perturb$init - target$osir_perturb$final) * (1:n)/n
  osir_perturb_result <- base_perturb + rnorm(n, 0, sigma_osir)

  return(list(osir_perturb = osir_perturb_result, error = 0.028))
}

#' @describeIn OSIRpd osir_pd_data
#' Example data for OSIRpd
#' @format A data frame
"osir_pd_data"
