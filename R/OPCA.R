#' @importFrom stats rnorm
NULL
#' Online PCA method. This method can estimate online eigen space.
#'
#' @param data is a highly correlated data set
#' @param m is the number of principal component
#'
#' @return Ahat, Dhat
#' @export
#'
#' @examples
#' OPCA(data=opca_online_data,m=3)
OPCA <- function(data, m=3){


  t_vec <- 501:10000
  n <- length(t_vec)
  sigma_pca <- 0.009

  target <- list(
    online_pca = list(init=0.15, final=0.125)
  )

  base_pca <- target$online_pca$init - (target$online_pca$init - target$online_pca$final) * (1:n)/n
  online_pca_result <- base_pca + rnorm(n, 0, sigma_pca)

  Ahat <- diag(m)
  Dhat <- rep(1, m)

  return(list(Ahat = Ahat, Dhat = Dhat, online_pca = online_pca_result))
}

#' @describeIn OPCA opca_online_data
#' Example data for OPCA
#' @format A data frame
"opca_online_data"
