#' ECLS_demo: Compact, simulated ECLS-K-style dataset
#'
#' A small, simulated, school-clustered dataset used in package examples and the vignette.
#'
#' @format A data frame with 800 rows and 4 variables:
#' \describe{
#'   \item{schid}{School ID (integer, 1-20)}
#'   \item{SES}{Standardized socioeconomic status (numeric)}
#'   \item{gender}{Factor with levels \code{Female}, \code{Male}}
#'   \item{math}{Continuous math score (approx. mean 500, SD \eqn{\approx} 14)}
#' }
#' @keywords datasets
#' @usage data(ECLS_demo)
#' @examples
#' data(ECLS_demo)
#' str(ECLS_demo)
"ECLS_demo"


