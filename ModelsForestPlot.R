
#' Creates a forest plot for pairwise MA which can be standard or cumulative. The standard one contains fixed and random effects pooled results. Colours can be applied and the rows can be sorted by risk of bias. The function does not match colours to risk of bias, so this should be done in advance.
#'
#' @param results Data frame containing the columns 'model', 'treatment_effect', 'ci_lower', 'ci_upper', 'pi_lower' and 'pi_upper'. The last two can be NA.
#' @param outcome_type "binary" or "continuous".
#' @param x_axis_limits Named vector of x-axis limits with names "lower" and "upper", to override the default. Defaults to NULL.
#' @return Forest plot of different model results.
ModelsForestPlot <- function(results, outcome_type, x_axis_limits = NULL) {
  
  n_models <- length(results$model)
  
  if (is.null(x_axis_limits)) {
    x_limits <- .FindModelsXLimits(results)[c("lower", "upper")]
  } else {
    x_limits <- x_axis_limits
  }
  x_width <- x_limits["upper"] - x_limits["lower"]
  increment <- .FindModelsXLimits(results)["increment"]
  
  x_label <- switch(
    outcome_type,
    "continuous" = "Mean difference",
    "binary" = "Odds ratio"
  )
  outcome_label <- paste0(x_label, "  (95% CI)  [95% PI]")
  
  #Set the margins
  margin_factor <- 0.5
  right_margin <- nchar(outcome_label)
  right_margin <- ceiling(margin_factor * right_margin)
  left_margin <- max(nchar(results$model))
  left_margin <- ceiling(margin_factor * left_margin)
  par(mar = c(4, left_margin, 1, right_margin))
  
  #x-position for the treatment effect and confidence interval text
  x_text_position <- x_limits["upper"] + 0.1 * x_width
  
  #x-position for the heterogeneity values
  x_het_position <- x_limits["upper"] + 1 * x_width
  
  # title <- "Comparison of models"
  title <- ""
  
  plot(
    x = NA,
    y = NA,
    xlim = x_limits,
    ylim = c(0, n_models + 2),
    yaxt = "n",
    xaxt = "n",
    ylab = "",
    xlab = x_label,
    main = title,
    bty = "n",
    xaxs = "i",
    yaxs = "i"
  )
  
  #Define the ticks and labels for the x-axis
  x_ticks <- seq(from = x_limits["lower"], to = x_limits["upper"], by = increment)
  if (outcome_type == "binary") {
    x_labels <- signif(exp(x_ticks), digits = 2)
  } else if (outcome_type == "continuous") {
    x_labels <- x_ticks
  }
  
  #x-axis
  axis(
    side = 1,
    at = x_ticks,
    labels = x_labels
  )
  
  #Line of no effect
  lines(
    x = rep(0, times = 2),
    y = c(0.5, n_models + 0.5),
    lty = 2
  )
  
  #Header of the results
  mtext(
    text = outcome_label,
    side = 4,
    line = 1,
    font = 2,
    las = 1,
    at = n_models + 1
  )
  
  #Model header
  mtext(
    text = "Model",
    side = 2,
    line = 1,
    font = 2,
    las = 1,
    at = n_models + 1
  )
  
  #Model labels
  mtext(
    text = results$model,
    side = 2,
    line = 1,
    font = 1,
    las = 1,
    at = 1:n_models
  )
  
  #Heterogeneity variance header
  # text(
  #   x = x_het_position,
  #   y = n_models + 1,
  #   labels = "Heterogeneity\nparameter",
  #   adj = 0,
  #   font = 2
  # )
  
  #Heterogeneity variance
  # text(
  #   x = x_het_position,
  #   y = 1:n_models,
  #   labels = round(results$het, digits = 3),
  #   adj = 0
  # )
  
  #Confidence intervals, both graphical and text
  for (row in 1:n_models) {
    .AddModelConfidenceInterval(
      results = results,
      x_text_position = x_text_position,
      y_position = row,
      model = results$model[row],
      outcome_type = outcome_type,
      ci_limit_height = 0.1
    )
  }
}



#' Finds suitable limits and an increment for the x-axis.
#'
#' @param results Data frame containing the columns 'model', 'treatment_effect', 'ci_lower', 'ci_upper', 'pi_lower' and 'pi_upper'. The last two can be NA.
#' @return Vector in the form c(lower, upper, increment).
.FindModelsXLimits <- function(results) {
  #The lowest bound, confidence or prediction
  lower <- min(c(results$ci_lower, results$pi_lower), na.rm = TRUE)
  #The highest bound, confidence or prediction
  upper <- max(c(results$ci_upper, results$pi_upper), na.rm = TRUE)
  difference <- upper - lower
  #A suitable increment for the x-axis ticks
  increment <- 10 ^ floor(log10(difference))
  #Tweak the increment
  if (difference / increment < 3) {
    increment <- increment / 2
  } else if (difference / increment > 7) {
    increment <- increment * 2
  }
  #Round down according to the increment
  lower <- increment * floor(lower / increment)
  #Round up according to the increment
  upper <- increment * ceiling(upper / increment)
  #If the interval is entirely above 0 then replace the lower limit with 0
  lower <- min(0, lower)
  #If the interval is entirely below 0 then replace the upper limit with 0
  upper <- max(0, upper)
  return(c(lower = lower, upper = upper, increment = increment))
}



#' Add the treatment effect and confidence interval, both graphic and text, for a single study. Also used for pooled result and cumulative forest plots.
#'
#' @param results Data frame containing the columns 'model', 'treatment_effect', 'ci_lower', 'ci_upper', 'pi_lower' and 'pi_upper'. The last two can be NA.
#' @param x_text_position x co-ordinate for the effect size and confidence interval text.
#' @param y_position y co-ordinate for the confidence interval.
#' @param model Model.
#' @param outcome_type "binary" or "continuous".
#' @param ci_limit_height Height of the vertical lines at the end of the confidence intervals. Defaults to 0.3.
.AddModelConfidenceInterval <- function(results, x_text_position, y_position, model, outcome_type, ci_limit_height = 0.3) {

  row <- which(results$model == model)
  prediction_interval <- !is.na(results$pi_lower[row]) && !is.na(results$pi_upper[row])
  
  #-----------------------------------------
  # Graphic
  #-----------------------------------------
  
  polygon(
    x = c(
      results$treatment_effect[row],
      results$ci_lower[row],
      results$treatment_effect[row],
      results$ci_upper[row]
    ),
    y = c(
      y_position + ci_limit_height,
      y_position,
      y_position - ci_limit_height,
      y_position
    ),
    col = "black",
    border = "black"
  )
  #Prediction interval
  if (prediction_interval) {
    pi_lower <- results$pi_lower[row]
    pi_upper <- results$pi_upper[row]
    #Horizontal line
    lines(
      x = c(pi_lower, pi_upper),
      y = rep(y_position, times = 2),
    )
    #Vertical lines
    lines(
      x = rep(pi_lower, times = 2),
      y = c(y_position - ci_limit_height, y_position + ci_limit_height),
    )
    lines(
      x = rep(pi_upper, times = 2),
      y = c(y_position - ci_limit_height, y_position + ci_limit_height),
    )
  }
  
  #-----------------------------------------
  # Text
  #-----------------------------------------
  point_estimate <- results$treatment_effect[row]
  ci_lower <- results$ci_lower[row]
  ci_upper <- results$ci_upper[row]
  if (outcome_type == "binary") {
    point_estimate <- exp(point_estimate)
    ci_lower <- exp(ci_lower)
    ci_upper <- exp(ci_upper)
    if (prediction_interval) {
      pi_lower <- exp(pi_lower)
      pi_upper <- exp(pi_upper)
    }
  }
  point_estimate <- point_estimate |> sprintf(fmt = "%-.2f")
  ci_lower <- ci_lower |> sprintf(fmt = "%-.2f")
  ci_upper <- ci_upper |> sprintf(fmt = "%-.2f")
  interval <- paste0(point_estimate, "  (", ci_lower, ", ", ci_upper,  ")")
  if (prediction_interval) {
    pi_lower <- pi_lower |> sprintf(fmt = "%-.2f")
    pi_upper <- pi_upper |> sprintf(fmt = "%-.2f")
    interval <- paste0(interval, "  [", pi_lower, ", ", pi_upper, "]")
  }
  mtext(
    text = interval,
    side = 4,
    line = 1,
    font = 1,
    las = 1,
    at = y_position
  )
}

