#' Calculate Markov Trace
#'
#' This function calculates the state membership (Markov trace) for different
#' health states based on predicted survival curves.
#'
#' @inheritParams run_psm
#' @param df_survival_curves_long A data frame containing the predicted
#' cumulative survival curves in long format with columns for time, treatment,
#' end_point, and survival probabilities.
#'
#' @details At the cure threshold, each treatment retains its event-free
#' (EFS) and post-progression (PPS) shares. After that time, only deaths
#' reduce these shares. The threshold must coincide with a model time point
#' when the horizon extends beyond it.
#'
#' The model interprets `df_life_table$probs` at age x as the probability
#' of death before age x + 1. It assumes a constant hazard within each
#' year of age and multiplies that hazard by `smr_EFS` or `smr_PPS`.
#' Survival is conditional on being alive at the threshold.
#'
#' @return A data frame in wide format with columns for time, treatment, and
#' state occupancy (`EFS`, `PPS`, `D`).
#'
#' @seealso \code{\link{life_table_hazard}} for the background mortality
#'   calculation after the cure threshold.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Load the fitted Gompertz model parameters
#' models_fit <- NeuroblastomaPSM::parametric_models
#'
#' # Define model parameters
#' params <- c(
#'   time_horizon = 10,
#'   cycle_length = 1/12,
#'   disc_rate_costs = 0.035,
#'   disc_rate_qalys = 0.015,
#'   NeuroblastomaPSM::l_psm_parameters
#' )
#'
#' # Predict cumulative survival
#' df_survival_curves_long <- NeuroblastomaPSM::predict_cumulative_survival(
#'   models_fit = models_fit,
#'   l_params = params
#' )
#'
#' # Generate Markov trace
#' df_markov_trace <- NeuroblastomaPSM::calculate_markov_trace(
#'   df_survival_curves_long = df_survival_curves_long,
#'   l_params = params
#' )
#'
#' rbind(
#'   head(df_markov_trace, n = 5),
#'   tail(df_markov_trace, n = 5)
#' )
#'
#' # Extend the horizon beyond the cure threshold
#' params2 <- c(
#'   time_horizon = 25,
#'   cycle_length = 1/12,
#'   disc_rate_costs = 0.035,
#'   disc_rate_qalys = 0.015,
#'   NeuroblastomaPSM::l_psm_parameters
#' )
#'
#' # Predict cumulative survival
#' df_survival_curves_long2 <- NeuroblastomaPSM::predict_cumulative_survival(
#'   models_fit = models_fit,
#'   l_params = params2
#' )
#'
#' # Generate Markov trace
#' df_markov_trace2 <- NeuroblastomaPSM::calculate_markov_trace(
#'   df_survival_curves_long = df_survival_curves_long2,
#'   l_params = params2
#' )
#'
#' rbind(
#'   head(df_markov_trace2, n = 5),
#'   tail(df_markov_trace2, n = 5)
#' )
#' }
calculate_markov_trace <- function(
    df_survival_curves_long,
    l_params) {
  # Put EFS and OS on the same row for each treatment and time point.
  df_survival_curves <- stats::reshape(
    data = df_survival_curves_long,
    timevar = "end_point",
    idvar = c("time", "treatment"),
    direction = "wide"
  )

  # Remove the "survival." prefix added by reshape().
  names(df_survival_curves) <- gsub(
    pattern = "survival\\.",
    replacement = "",
    x = names(df_survival_curves)
  )

  # Overall survival includes both event-free and progressed survivors.
  df_survival_curves$PPS <- df_survival_curves$OS - df_survival_curves$EFS
  df_survival_curves$D <- 1 - df_survival_curves$OS

  # Keep the fitted curves through the cure threshold, including that cycle.
  if (l_params$time_horizon > l_params$cure_threshold) {
    model_starting_age <- l_params$age
    cure_threshold <- l_params$cure_threshold
    curve_starting_age <- model_starting_age + cure_threshold

    # Allow for rounding when model time is measured in fractions of a year.
    v_time_points <- df_survival_curves$time
    v_treatment <- df_survival_curves$treatment
    time_tolerance <- sqrt(.Machine$double.eps)
    v_threshold_rows <- which(
      abs(v_time_points - cure_threshold) <= time_tolerance
    )
    v_post_threshold_rows <- which(
      v_time_points > cure_threshold + time_tolerance
    )

    # Match each later row to its own treatment's threshold row. This also
    # works when the GD2 and TT observations are interleaved.
    v_matched_threshold_rows <- v_threshold_rows[
      match(v_treatment[v_post_threshold_rows], v_treatment[v_threshold_rows])
    ]
    if (anyNA(v_matched_threshold_rows) ||
        anyDuplicated(v_treatment[v_threshold_rows]) > 0L) {
      stop("The cure threshold must be a model time point for each treatment.")
    }
    if (any(df_survival_curves$PPS[v_threshold_rows] < 0)) {
      stop("Event-free survival exceeds overall survival at the cure threshold.")
    }

    # Convert follow-up times to attained ages. The background hazard starts
    # at zero at the threshold, so the first cycle includes only its own risk.
    v_curve_interpolation_ages <-
      model_starting_age + v_time_points[v_post_threshold_rows]
    v_cum_hazard <- life_table_hazard(
      life_table = l_params$df_life_table,
      start_age = curve_starting_age,
      ages = v_curve_interpolation_ages
    )

    # Apply each state's mortality multiplier to the same background hazard.
    for (state in c("EFS", "PPS")) {
      smr_multiplier <- l_params[[paste0("smr_", state)]]
      if (length(smr_multiplier) != 1L ||
          !is.finite(smr_multiplier) || smr_multiplier < 0) {
        stop(
          "Expected a finite, non-negative mortality multiplier for ", state, "."
        )
      }
    }
    v_cure_EFS_curve <- exp(-l_params$smr_EFS * v_cum_hazard)
    v_cure_PPS_curve <- exp(-l_params$smr_PPS * v_cum_hazard)

    # Each curve gives survival since the threshold. Apply it once to that
    # state's original share. Children in PPS remain in PPS until death.
    df_survival_curves$EFS[v_post_threshold_rows] <-
      df_survival_curves$EFS[v_matched_threshold_rows] * v_cure_EFS_curve
    df_survival_curves$PPS[v_post_threshold_rows] <-
      df_survival_curves$PPS[v_matched_threshold_rows] * v_cure_PPS_curve

    # Beyond the threshold the two living states determine overall survival.
    df_survival_curves$D[v_post_threshold_rows] <- 1 - (
      df_survival_curves$EFS[v_post_threshold_rows] +
        df_survival_curves$PPS[v_post_threshold_rows]
    )
  }

  # Retain the three state proportions used in the economic analysis.
  df_markov_trace <- df_survival_curves[
    ,
    c("time", "treatment", "EFS", "PPS", "D")
  ]

  # Each treatment cohort must sum to one at every time point.
  stopifnot(
    "Markov trace does not sum up to 1." =
      all(abs(rowSums(df_markov_trace[, c("EFS", "PPS", "D")]) - 1) < 1e-12)
  )

  return(df_markov_trace)
}

#' Calculate Cumulative Mortality Hazard from a Life Table
#'
#' This function calculates the background mortality hazard accumulated
#' between an exact starting age and each requested age. The model uses
#' the age at the cure threshold as the starting age.
#'
#' @param life_table A data frame with one row per year of age. The column
#'   \code{age} gives age in completed years. The column \code{probs} gives
#'   the conditional probability of dying before the next birthday. Each
#'   probability must be at least zero and less than one.
#' @param start_age A single non-negative age in years. The cumulative
#'   hazard is zero at this age.
#' @param ages A numeric vector of attained ages in years, each at or after
#'   \code{start_age}. Both the starting age and the requested ages may
#'   include fractions of a year.
#'
#' @details The function assumes a constant mortality hazard between
#'   successive birthdays. For a death probability \eqn{q_x} at age
#'   \eqn{x}, the annual hazard is
#'   \deqn{h_x = -\log(1 - q_x).}
#'   Each year contributes its hazard multiplied by the fraction of that
#'   year spent between \code{start_age} and the requested age.
#'   \code{\link{calculate_markov_trace}} applies the mortality multiplier
#'   for each health state to the resulting cumulative hazard.
#'
#' @return A numeric vector of cumulative hazards in the same order as
#'   \code{ages}, with one value for each requested age.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Start at age 14 and evaluate the first month and first year.
#' df_life_table <- data.frame(age = 14, probs = 0.12)
#' v_cum_hazard <- NeuroblastomaPSM:::life_table_hazard(
#'   life_table = df_life_table,
#'   start_age = 14,
#'   ages = c(14, 14 + 1/12, 15)
#' )
#'
#' # Background survival equals 1, 0.88^(1/12) and 0.88.
#' exp(-v_cum_hazard)
#' }
life_table_hazard <- function(life_table, start_age, ages) {
  if (length(start_age) != 1L || !is.finite(start_age) || start_age < 0) {
    stop("Expected a finite, non-negative age at the cure threshold.")
  }
  if (all(ages == start_age)) return(numeric(length(ages)))

  # The interval ending on a birthday uses the preceding year's probability.
  v_life_table_ages <- seq.int(floor(start_age), ceiling(max(ages)) - 1)
  v_life_table_rows <- match(v_life_table_ages, life_table$age)
  if (anyNA(v_life_table_rows) || anyDuplicated(life_table$age) > 0L) {
    stop("The life table must have one row for each required year of age.")
  }
  v_life_table_probs <- life_table$probs[v_life_table_rows]
  if (!is.numeric(v_life_table_probs) ||
      any(!is.finite(v_life_table_probs)) ||
      any(v_life_table_probs < 0 | v_life_table_probs >= 1)) {
    stop("Annual death probabilities must be finite and in [0, 1).")
  }

  # Count only the time remaining until the first birthday after start_age.
  v_age_breaks <- c(start_age, v_life_table_ages + 1)
  v_annual_hazard <- -log1p(-v_life_table_probs)
  v_cum_hazard <- c(0, cumsum(v_annual_hazard * diff(v_age_breaks)))

  # Interpolate cumulative hazard between birthdays at the model cycle times.
  v_interpolated_hazard <- stats::approx(
    x = v_age_breaks, y = v_cum_hazard, xout = ages
  )$y

  return(v_interpolated_hazard)
}
