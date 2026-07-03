#' Charging Rate
#'
#' @description Calculate the total rate/fee of charging electric vehichle
#' @param data Input Data to be Calculated
#' @return The Total Revenue of Charging per Day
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
#' charging_rate(ev_data)
#'
#' @description The variable's name must be "session_hours", "energy_kwh" and "charger_type" to avoid error

charging_rate <-
  function(
    data
  ){

    price_per_kwh <-
      2466.74


    service_fee <-
      ifelse(

        data$charger_type
        ==
          "fast",

        25000,

        ifelse(

          data$charger_type
          ==
            "ultra_fast",

          57000,

          0

        )

      )

    data$rate <-
      (
        data$energy_kwh
        *
          price_per_kwh
      )
    +
      service_fee

    daily_revenue <-
      aggregate(
        rate ~ Date,
        data = data,
        FUN = sum
      )

    daily_revenue$rate <-
      round(
        daily_revenue$rate,
        0
      )

    return(
        daily_revenue
      )


  }
