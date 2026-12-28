#' compute_power_profit
#'
#' Wrapper that couples a power generation model to the profit model
#'   type = "solar"      solarpv    -> compute_profit_frompower
#'   type = "reservoir"  power_gen  -> compute_profit_frompower
#' Source solarpv.R, power_gen.R, compute_NPV.R and compute_profit_frompower.R first
#'
#' @param type which power model to run: "solar" or "reservoir"
#' @param price price of electricity ($/kWh)
#' @param discount discount rate (0-1)
#' @param elect TRUE/FALSE also return electricity? default FALSE
#'
#' solar only
#' @param solar daily radiation data (see solarpv)
#' @param area panel area (m2)
#' @param eff panel efficiency (0-1)
#' @param ethresh radiation below which efficiency declines (kJ/m2)
#'
#' reservoir only
#' @param years years to run
#' @param height water height (m), one value or one per year
#' @param flow flow rate (m3/s), one value or one per year
#' @param Keff turbine efficiency (0-1)
#' @param hours hours per year that the turbine runs
#'
#' @return list with mean_profit ($/yr) and annual_profit (year, profit), both as
#'   net present value in dollars of the first year;
#'   if elect = TRUE also mean_elect (kWh/yr) and annual_elect (year, elect)

compute_power_profit <- function(
  type, price = 0.3, discount = 0.04, elect = FALSE,
  # solar
  solar, area = 20, eff = 0.6, ethresh = 20000,
  # reservoir
  years, height = 15, flow = 0.15, Keff = 0.6, hours = 600
) {
  # step 1: electricity for each year (kWh), from the model we picked
  if (type == "solar") {
    power <- solarpv(
      area = area, eff = eff, ethresh = ethresh, solar = solar,
      etype = "direct", eunits = "kWhr", g = FALSE
    )$annual
  } else if (type == "reservoir") {
    watts <- power_gen(height = height, flow = flow, Keff = Keff)
    power <- data.frame(year = years, elect = watts / 1000 * hours)
  } else {
    stop("type must be 'solar' or 'reservoir'")
  }

  # step 2: profit from that electricity - same function for both
  profit <- compute_profit_frompower(
    energy = power$elect, year = power$year,
    price = price, discount = discount
  )

  # step 3: outputs
  result <- list(
    mean_profit = mean(profit$netpre),
    annual_profit = data.frame(year = profit$year, profit = profit$netpre)
  )
  if (elect) {
    result$mean_elect <- mean(power$elect)
    result$annual_elect <- data.frame(year = power$year, elect = power$elect)
  }
  return(result)
}
