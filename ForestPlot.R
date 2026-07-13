
library(meta)
library(metafor)


#' Creates a forest plot for pairwise MA which can be standard or cumulative. The standard one contains fixed and random effects pooled results. Colours can be applied and the rows can be sorted by risk of bias.
#'
#' @param effect_sizes Effect sizes from metafor::escalc().
#' @param outcome_type "binary" or "continuous".
#' @param culumative "none" for standard forest plot, "fixed" for cumulative fixed effects, "random" for cumulative random effects. Defaults to "none".
#' @param rob Name of column in 'effect_sizes' containing risk of bias values (1 = low risk, 2 = medium, 3 = high). If present, studies are coloured as green, amber, and red. Defaults to NULL.
#' @param x_limits Named vector of x-axis limits with names "lower" and "upper", to override the default. Defaults to NULL.
#' @param weights Optional list containing vectors of weights. The name of each list element goes in the header. Defaults to NULL.
#' @return Forest plot.
ForestPlot <- function(effect_sizes, outcome_type, cumulative = "none", rob = NULL, x_limits = NULL, weights = NULL) {

  # par(family = "Consolas")
  
  n_studies <- length(effect_sizes$Study)
  if (cumulative %in% c("fixed", "random")) {
    plot_y_min <- 0
  } else if (cumulative == "none") {
    plot_y_min <- -3
  }
  
  #Add colours if risk of bias is included
  if (length(effect_sizes[, rob]) > 0) {
    effect_sizes$colour <- sapply(
      X = effect_sizes$rob,
      FUN = function(x) {
        switch(
          as.character(x),
          "1" = "forestgreen",
          "2" = "darkorange",
          "3" = "red"
        )
      }
    )
  }
  
  x_label <- switch(
    as.character(outcome_type),
    "continuous" = "Mean difference",
    "binary" = "Odds ratio"
  )
  
  x_width <- x_limits["upper"] - x_limits["lower"]
  
  #x-position for the treatment effect and confidence interval text
  x_text_position <- x_limits["upper"] + 0.1 * x_width
  
  #Header of the study-level results
  outcome_label <- paste0(x_label, " (95% CI)")
  if (cumulative %in% c("none", "random")) {
    outcome_label <- paste0(outcome_label, " [95% PI]")
  }

  #Set the margins
  margin_factor <- 0.5
  right_margin <- nchar(outcome_label)
  right_margin <- ceiling(margin_factor * right_margin)
  
  left_margin <- switch(
    cumulative,
    "none" = max(nchar(effect_sizes$Study)) + 1,
    "fixed" = max(c(nchar(effect_sizes$Study), nchar("Fixed effect"))),
    "random" = max(c(nchar(effect_sizes$Study), nchar("Random effects")))
  )
  if (!is.null(weights)) {
    left_margin <- left_margin + 10
  }
  left_margin <- ceiling(margin_factor * left_margin)
  
  par(mar = c(4, left_margin, 1, right_margin))
  
  plot(
    x = NA,
    y = NA,
    xlim = x_limits,
    ylim = c(plot_y_min, n_studies + 2),
    yaxt = "n",
    xaxt = "n",
    ylab = "",
    xlab = x_label,
    bty = "n",
    xaxs = "i",
    yaxs = "i"
  )
  
  #Define the ticks and labels for the x-axis
  x_ticks <- .FindXTicks(lower = x_limits[1], upper = x_limits[2])
  if (outcome_type == "binary") {
    x_labels <- signif(exp(x_ticks), digits = 1)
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
    y = c(-3, n_studies + 1),
    lty = 2
  )

  #Study header
  study_header <- "Study"
  if (!is.null(weights)) {
    study_header <- paste0(study_header, " (", paste0(names(weights), collapse = ", "), ")")
  }
  mtext(
    text = study_header,
    side = 2,
    line = 1,
    font = 2,
    las = 1,
    at = n_studies + 1
  )
  
  #Round the weights
  if (!is.null(weights)) {
    weights <- lapply(
      X = weights,
      FUN = function(model) {model |> sprintf(fmt = "%4.1f")}
    )
  }

  #Reverse the rows, since the studies are plotted from bottom to top
  effect_sizes <- effect_sizes[n_studies:1, ]
  #Reverse the weights to match the studies
  if (!is.null(weights)) {
    weights <- lapply(X = weights, FUN = rev)
  }
  
  #Study labels
  study_labels <- effect_sizes$Study
  if (!is.null(weights)) {
    study_labels <- sapply(
      X = 1:length(study_labels),
      FUN = function(study_index) {
        paste0(
          study_labels[study_index],
          "  (",
          paste0(
            sapply(
              X = weights,
              FUN = function(model) {model[study_index]}
            ),
            collapse = ", "
          ),
          ")"
        )
      }
    )
  }
  mtext(
    text = study_labels,
    side = 2,
    line = 1,
    font = 1,
    las = 1,
    at = 1:n_studies
  )

  #Outcome header text
  mtext(
    text = outcome_label,
    side = 4,
    line = 1,
    font = 2,
    las = 1,
    at = n_studies + 1
  )

  #Treatment effects and confidence intervals
  line_type <- switch(
    cumulative,
    "none" = "line",
    "fixed" = "diamond",
    "random" = "diamond"
  )
  #Add the first one separately, because it is always a line
  .AddConfidenceInterval(
    effect_sizes = effect_sizes,
    x_text_position = x_text_position,
    y_position = n_studies,
    study = effect_sizes$Study[n_studies],
    outcome_type = outcome_type,
    line_type = "line",
    colour = effect_sizes[n_studies, "colour"]
  )
  #Add the rest, which might be lines or diamonds
  for (row in 1:(n_studies - 1)) {
    .AddConfidenceInterval(
      effect_sizes = effect_sizes,
      x_text_position = x_text_position,
      y_position = row,
      study = effect_sizes$Study[row],
      outcome_type = outcome_type,
      colour = effect_sizes[row, "colour"],
      line_type = line_type,
      prediction_interval = cumulative == "random"
    )
  }
  
  #Line at horizontal zero
  if (cumulative == "none") {
    lines(
      x = x_limits,
      y = rep(0, times = 2)
    )
  }
  
  #Pooled labels
  mtext(
    text = c("Fixed effect", "Random effects"),
    side = 2,
    line = 1,
    font = 1,
    las = 1,
    at = c(-1, -2)
  )
  
  outcome_measure <- switch(
    outcome_type,
    "binary" = "OR",
    "continuous" = "MD"
  )

  #Pooled treatment effects and confidence intervals
  if (cumulative == "none") {
    for (effects in c("EE", "SJ")) {
      #Must use vi and yi rather than ai, ci etc., otherwise the modified pooled results aren't updated.
      model_results <- metafor::rma(
        measure = outcome_measure,
        yi = yi,
        vi = vi,
        data = effect_sizes,
        method = effects
      )
      #Put the results in a data frame with the same format as effect_sizes, in order to use .AddConfidenceInterval()
      effect_sizes_temp <- data.frame(
        Study = "pooled",
        yi = model_results$beta,
        vi = model_results$se^2
      )
      if (effects == "SJ") {
        effect_sizes_temp$pi_lower <- predict(model_results)$pi.lb
        effect_sizes_temp$pi_upper <- predict(model_results)$pi.ub
      }
      .AddConfidenceInterval(
        effect_sizes = effect_sizes_temp,
        x_text_position = x_text_position,
        y_position = ifelse(effects == "EE", -1, -2),
        study = "pooled",
        outcome_type = outcome_type,
        colour = "black",
        line_type = "diamond",
        prediction_interval = effects == "SJ"
      )
    }
  }
}



#' Finds suitable starting limits for the x-axis.
#'
#' @param effect_sizes Output from metafor::escalc().
#' @return Vector in the form c(lower, upper).
FindStartingXLimits <- function(effect_sizes) {
  #The lowest confidence interval bound
  ci_lower <- min(effect_sizes$yi - 1.96 * sqrt(effect_sizes$vi))
  #The highest confidence interval bound
  ci_upper <- max(effect_sizes$yi + 1.96 * sqrt(effect_sizes$vi))
  
  if (!all(is.na(effect_sizes$pi_lower))) {
    #The lowest prediction interval bound
    pi_lower <- min(effect_sizes$pi_lower, na.rm = TRUE)
    #The highest prediction interval bound
    pi_upper <- max(effect_sizes$pi_upper, na.rm = TRUE)
    #Overall lowest bound
    lower <- min(c(ci_lower, pi_lower))
    #Overall highest bound
    upper <- max(c(ci_upper, pi_upper))
  } else {
    lower <- ci_lower
    upper <- ci_upper
  }
  
  #Suitable x-axis limits and ticks
  x_ticks <- .FindXTicks(lower = lower, upper = upper)
  return(c(x_ticks[1], x_ticks[length(x_ticks)]))
}



#' Finds suitable tick positions for the x-axis.
#'
#' @param lower x-axis minimum.
#' @param upper x-axis maximum.
#' @return Vector of x-axis ticks.
.FindXTicks <- function(lower, upper) {
  #If the interval is entirely above 0 then replace the lower limit with 0
  lower <- min(0, lower)
  #If the interval is entirely below 0 then replace the upper limit with 0
  upper <- max(0, upper)
  difference <- upper - lower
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
  return(seq(from = lower, to = upper, by = increment))
}



#' Add the treatment effect and confidence interval, both graphic and text, for a single study. Also used for pooled result and cumulative forest plots.
#'
#' @param effect_sizes Output from metafor::escalc(). If the function is being used to add a pooled result from a random effects MA then it should also contain the columns 'pi_lower' and 'pi_upper', containing prediction intervals.
#' @param x_text_position x co-ordinate for the effect size and confidence interval text.
#' @param y_position y co-ordinate for the confidence interval.
#' @param study Study.
#' @param outcome_type "binary" or "continuous".
#' @param colour Colour.
#' @param line_type "line" or "diamond". Defaults to "line".
#' @param prediction_interval Set to TRUE to include prediction intervals. Defaults to FALSE.
#' @param ci_limit_height Height of the vertical lines at the end of the confidence intervals. Defaults to 0.3.
.AddConfidenceInterval <- function(effect_sizes, x_text_position, y_position, study, outcome_type, line_type = "line", colour, prediction_interval = FALSE, ci_limit_height = 0.3) {

  row <- which(effect_sizes$Study == study)
  
  if (length(colour) == 0) {
    colour <- "black"
  }
  
  #-----------------------------------------
  # Graphic
  #-----------------------------------------
  if (line_type == "line") {
    #Point estimate
    points(
      x = effect_sizes$yi[row],
      y = y_position,
      pch = 18,
      col = colour
    )
    #Horizontal line
    lines(
      x = c(
        effect_sizes$yi[row] - 1.96 * sqrt(effect_sizes$vi[row]),
        effect_sizes$yi[row] + 1.96 * sqrt(effect_sizes$vi[row])
      ),
      y = rep(y_position, times = 2),
      col = colour
    )
    #Vertical lines
    lines(
      x = rep(effect_sizes$yi[row] - 1.96 * sqrt(effect_sizes$vi[row]), times = 2),
      y = c(y_position - ci_limit_height, y_position + ci_limit_height),
      col = colour
    )
    lines(
      x = rep(effect_sizes$yi[row] + 1.96 * sqrt(effect_sizes$vi[row]), times = 2),
      y = c(y_position - ci_limit_height, y_position + ci_limit_height),
      col = colour
    )
  } else if (line_type == "diamond") {
    polygon(
      x = c(
        effect_sizes$yi[row],
        effect_sizes$yi[row] - 1.96 * sqrt(effect_sizes$vi[row]),
        effect_sizes$yi[row],
        effect_sizes$yi[row] + 1.96 * sqrt(effect_sizes$vi[row])
      ),
      y = c(
        y_position + ci_limit_height,
        y_position,
        y_position - ci_limit_height,
        y_position
      ),
      col = colour,
      border = colour
    )
    #Prediction interval
    if (prediction_interval) {
      pi_lower <- effect_sizes$pi_lower[row]
      pi_upper <- effect_sizes$pi_upper[row]
      #Horizontal line
      lines(
        x = c(pi_lower, pi_upper),
        y = rep(y_position, times = 2),
        col = colour
      )
      #Vertical lines
      lines(
        x = rep(pi_lower, times = 2),
        y = c(y_position - ci_limit_height, y_position + ci_limit_height),
        col = colour
      )
      lines(
        x = rep(pi_upper, times = 2),
        y = c(y_position - ci_limit_height, y_position + ci_limit_height),
        col = colour
      )
    }
  }
  
  #-----------------------------------------
  # Text
  #-----------------------------------------
  point_estimate <- effect_sizes$yi[row]
  ci_lower <- effect_sizes$yi[row] - 1.96 * sqrt(effect_sizes$vi[row])
  ci_upper <- effect_sizes$yi[row] + 1.96 * sqrt(effect_sizes$vi[row])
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



#' Converts "fixed" and "random" into metafor language.
#' 
#' @param effects_type "fixed" or "random".
#' @return "EE" or "REML".
.SetMethod <- function(effects_type) {
  return(
    switch(
      effects_type,
      "fixed" = "EE",
      # "random" = "REML"
      "random" = "SJ"
    )
  )
}



#' Replace study-level treatment effects and variances with pooled treatment effects and variances from sequential meta-analyses, to create a dataset in the same format as the original.
#' 
#' @param effect_sizes Effect sizes from metafor::escalc().
#' @param outcome_type "binary" or "continuous".
#' @param culumative "none" for standard forest plot, "fixed" for cumulative fixed effects, "random" for cumulative random effects. Defaults to "none".
#' @param order_by_rob "none" for no ordering by RoB, "high" to order with high at the top, "low" to order with low at the top. Defaults to "none".
#' @return Data frame in the same format as 'effect_sizes' except containing output from cumulative meta-analyses.
CumulativeEffectSizes <- function(effect_sizes, outcome_type, cumulative, order_by_rob = "none") {
  n_studies <- length(effect_sizes$Study)

  #Order by rob if requested
  if (length(effect_sizes$rob) > 0) {
    effect_sizes <- switch(
      order_by_rob,
      "low" = effect_sizes[order(effect_sizes$rob), ],
      "high" = effect_sizes[order(effect_sizes$rob, decreasing = TRUE), ],
      effect_sizes
    )
  }

  effect_sizes_cumul <- effect_sizes
  effect_sizes_cumul$pi_lower <- NA
  effect_sizes_cumul$pi_upper <- NA
  method <- .SetMethod(effects_type = cumulative)
  outcome_measure <- switch(
    outcome_type,
    "binary" =  "OR",
    "continuous" = "MD"
  )
  for (row in 2:n_studies) {
    model_cumul <- metafor::rma(
      measure = outcome_measure,
      yi = yi,
      vi = vi,
      data = effect_sizes[1:row, ],
      method = method,
    )
    effect_sizes_cumul$yi[row] <- model_cumul$beta
    effect_sizes_cumul$vi[row] <- model_cumul$se^2
    effect_sizes_cumul$Study[row] <- paste0("+ ", effect_sizes_cumul$Study[row])
    if (cumulative == "random") {
      effect_sizes_cumul$pi_lower[row] <- predict(model_cumul)$pi.lb
      effect_sizes_cumul$pi_upper[row] <- predict(model_cumul)$pi.ub
    }
  }
  return(effect_sizes_cumul)
}

