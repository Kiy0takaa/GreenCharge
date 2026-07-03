#' Utilization Rate
#'
#' @description A Function to Calculate the Percentage of Utilization per Day in GCI Electric Vehicle Charging Station
#' @param data Input Data to be Calculated
#' @param chargers Number of Chargers in the Station
#' @return The Percentage of Charger Utilization per Day
#'
#' @importFrom stats aggregate lm predict
#'
#' @export
#'
#' @examples
#' # Create a sample data frame
#' ev_data <- data.frame(
#'   Date = as.Date("2025-06-12"),
#'   session_hours = 2,
#'   energy_kwh = 18,
#'   charger_type = "regular"
#' )
#'
#' # Run the function
#' utilization_rate(ev_data)
#'
#' @description The variable's name must be "session_hours", "energy_kwh" and "charger_type" to avoid error

utilization_rate <-
  function(
    data,
    chargers = 1
  ){

    daily_usage <- aggregate(
      session_hours ~ Date,
      data = data,
      FUN = sum
    )

    daily_usage$utilization_rate <-
      round(
        daily_usage$session_hours /
          (24 * chargers) * 100,
        2
      )

    return(daily_usage)

  }
