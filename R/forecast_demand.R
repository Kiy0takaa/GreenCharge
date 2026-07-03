#' Forecast Demand Function
#'
#' @description A Function to Predict the Next Month Demand of Electrical Energy
#' @param data Input Data to Be Analyzed
#' @param period The Time-Range of Analysis in Terms of Day, default = 30 Days
#' @return Returns the Energy Needs Predictions in Terms of Kilowatt Hour per Day
#'
#' @importFrom stats aggregate lm predict
#'
#' @export
#'
#' @examples
#' #' @examples
#' # Create a sample data frame
#' ev_data <- data.frame(
#'   Date = as.Date("2025-06-12"),
#'   session_hours = 2,
#'   energy_kwh = 18,
#'   charger_type = "regular"
#' )
#'
#' # Run the function
#' forecast_demand(ev_data)
#'
#' @description The variable's name must be "session_hours", "energy_kwh" and "charger_type" to avoid error
#' @description This function is still prototype since the model is "linear" and needs further development

forecast_demand <- function(data, period = 30){

  if (!inherits(data$Date, "Date")) {
    data$Date <- as.Date(
      data$Date,
      format = "%d/%m/%Y"
    )
  }

  daily_energy <-
    aggregate(
      energy_kwh ~ Date,
      data = data,
      FUN = sum
    )

  time <- seq_len(nrow(daily_energy))

  model <-
    lm(
      energy_kwh ~ time,
      data = data.frame(
        time,
        energy_kwh = daily_energy$energy_kwh
      )
    )

  future_time <-
    (max(time) + 1):(max(time) + period)

  prediction <-
    pmax(
      predict(
        model,
        newdata = data.frame(
          time = future_time
        )
      ),
      0
    )

  future_date <-
    seq(
      from = max(daily_energy$Date) + 1,
      by = "day",
      length.out = period
    )

  result <-
    data.frame(
      Date = as.Date(future_date),
      forecast_energy_kwh = round(prediction, 2)
    )

  return(result)

}
