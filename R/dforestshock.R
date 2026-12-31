#'  Logistic forest growth derivative with shocks (pulse disturbance)
#' @param Time time since start (years)
#' @param biomass current forest carbon (kgC)
#' @param parms - as list with the following values
#'  \emph{r} intrinsic growth rate (1/year)
#'  \emph{K} carrying capacity (kgC)
#'  \emph{sens} sensitivity, fraction of biomass lost in a shock of severity 1 (0-1)
#'  \emph{shock} time series of shock severity, one value for each year (0 = no shock, 1 = most severe)
#' @return derivative of biomass with time

dforestshock <- function(Time, biomass, parms) {
  growth <- parms$r * biomass * (1 - biomass / parms$K)
  loss <- parms$sens * parms$shock[Time] * biomass

  return(list(growth - loss))
}
