#' Fits the weighted least squares model from "Neither fixed nor random weighted least squares meta‐analysis", Stanley, Statistics in Medicine 2015.
#' 
#' @param effect_sizes Effect sizes in the form returned by metafor::escalc().
#' @return List:
#'  - forest_plot_values: Named vector, with names 'trt_eff', 'ci_lower', and 'ci_upper'.
#'  - weights: Vector of weights.
WeightedLeastSquares <- function(effect_sizes) {
  model_output <- lm(yi ~ 1, weights = 1 / vi, data = effect_sizes)
  trt_eff <- summary(model_output)$coefficients["(Intercept)", "Estimate"]
  ci_lower <- confint(model_output)["(Intercept)", "2.5 %"]
  ci_upper <- confint(model_output)["(Intercept)", "97.5 %"]
  het <- summary(model_output)$sigma ^ 2
  return(
    list(
      forest_plot_values = c(trt_eff = trt_eff, ci_lower = ci_lower, ci_upper = ci_upper, het = het),
      weights = 100 * weights(model_output) / sum(weights(model_output))
    )
  )
}



#' Fits the Henmi-Copas model from meta-regression from weighted least squares model from "Confidence intervals for random effects meta-analysis and robustness to publication bias", Henmia and Copas, Statistics in Medicine 2010.
#'
#' @param ma_fixed Fixed effects model results from metafor::rma().
#' @return List:
#'  - forest_plot_values: Named vector, with names 'trt_eff', 'ci_lower', 'ci_upper'.
#'  - weights: Vector of weights.
HenmiCopas <- function(ma_fixed) {
  henmi_copas <- metafor::hc(ma_fixed)
  return(
    list(
      forest_plot_values = c(trt_eff = henmi_copas$beta, ci_lower = henmi_copas$ci.lb, ci_upper = henmi_copas$ci.ub),
      weights = rep(NA, times = ma_fixed$k)
    )
  )
}



#' Fits the inverse variance heterogeneity model from "Advances in the meta-analysis of heterogeneous clinical trials I - The inverse variance heterogeneity model" from Contemporary Clinical Trials 2015, Doi.
#' 
#' @param effect_sizes Effect sizes in the form returned by metafor::escalc().
#' @param trt_eff The fixed effect pooled treatment effect.
#' @param tau2 The random effects estimate of tau^2.
#' @return List:
#'  - forest_plot_values: Named vector, with names 'trt_eff', 'ci_lower', and 'ci_upper'.
IVHet <- function(effect_sizes, trt_eff, tau2) {
  sum_inv_variances <- sum(1 / effect_sizes$vi)
  inflated_variances <- (((1 / effect_sizes$vi) / sum_inv_variances)^2) * (effect_sizes$vi + tau2)
  trt_eff_var <- sum(inflated_variances)
  trt_eff_se <- sqrt(trt_eff_var)
  ci_lower <- trt_eff - 1.96 * trt_eff_se
  ci_upper <- trt_eff + 1.96 * trt_eff_se
  return(
    list(
      forest_plot_values = c(trt_eff = trt_eff, ci_lower = ci_lower, ci_upper = ci_upper),
      weights = rep(NA, times = length(effect_sizes$yi))
    )
  )
}



#' Fits the meta-regression from weighted least squares model from "A generalized weighting regression‐derived meta‐analysis estimator robust to small study effects and heterogeneity", Moreno, Statistics in Medicine 2012.
#' 
#' @param effect_sizes Effect sizes in the form returned by metafor::escalc().
#' @return List:
#'  - forest_plot_values: Named vector, with names 'trt_eff', 'ci_lower', and 'ci_upper'.
#'  - weights: Vector of weights.
Moreno <- function(effect_sizes) {
  model_output <- lm(yi ~ vi, weights = 1 / vi, data = effect_sizes)
  trt_eff <- summary(model_output)$coefficients["(Intercept)", "Estimate"]
  ci_lower <- confint(model_output)["(Intercept)", "2.5 %"]
  ci_upper <- confint(model_output)["(Intercept)", "97.5 %"]
  het <- summary(model_output)$sigma ^ 2
  weights_numerator <- sum(effect_sizes$vi) / effect_sizes$vi - length(effect_sizes$vi)
  weights_denominator <- sum(effect_sizes$vi) * sum(1 / effect_sizes$vi) - length(effect_sizes$vi)^2
  return(
    list(
      forest_plot_values = c(trt_eff = trt_eff, ci_lower = ci_lower, ci_upper = ci_upper, het = het),
      weights = 100 * (weights_numerator / weights_denominator)
    )
  )
}



#' Fits the penalized model from "A penalization approach to random effects meta analysis", Statistics in Medicine 2022, Wang.
#' 
#' @param effect_sizes Effect sizes in the form returned by metafor::escalc().
#' @return List:
#'  - forest_plot_values: Named vector, with names 'trt_eff', 'ci_lower', 'ci_upper', 'pi_lower', and 'pi_upper'.
#'  - weights: Vector of weights.
Penalized <- function(effect_sizes) {
  model_output <- MetaPen(
    y = effect_sizes$yi,
    s2 = effect_sizes$vi,
    re.method = "ML",
    tuning.way = "tau",
    upp = 1, #is set as the default anyway
    n.cand = 100,
    penalty = "tau2",
    lambda,
    n.lambda,
    lambda.scale = "log",
    tau2.ml,
    lam.c = 1.2,
    tol = 10^(-10)
  )
  trt_eff <- model_output$mu.opt
  ci_lower <- model_output$mu.opt - 1.96 * model_output$se.opt
  ci_upper <- model_output$mu.opt + 1.96 * model_output$se.opt
  pi_lower <- model_output$mu.opt - 1.96 * (model_output$se.opt + model_output$tau.opt)
  pi_upper <- model_output$mu.opt + 1.96 * (model_output$se.opt + model_output$tau.opt)
  het = model_output$tau2.opt
  return(
    list(
      forest_plot_values = c(
        trt_eff = trt_eff, ci_lower = ci_lower, ci_upper = ci_upper,
        pi_lower = pi_lower, pi_upper = pi_upper, het = het
      ),
      weights = rep(NA, times = length(effect_sizes$yi))
    )
  )
}



#' Creates a data frame of results from various models.
#' The results should be returned from metafor::rma(), or should be a named vector with the names 'trt_eff', 'ci_lower', 'ci_upper', and 'pi_lower', and 'pi_upper' for the penalized model.
#' 
#' @param ma_fixed Fixed effect results from metafor::rma().
#' @param wls Results from the weighted least squares model.
#' @param ivhet Results from the IVhet model.
#' @param henmi_copas Results from the Henmi-Copas model.
#' @param moreno Results from the Moreno model.
#' @param ma_random Random effects results from metafor::rma().
#' @param penalized Results from the penalized model.
#' @param ma_fixed_exclusions Fixed effect results, with exclusions, from metafor::rma(). Defaults to NULL.
#' @param ma_random_exclusions Random effects results, with exclusions, from metafor::rma(). Defaults to NULL.
#' @return Data frame with the columns 'model', 'treatment_effect', 'ci_lower', 'ci_upper', 'pi_lower', and 'pi_upper'.
CreateResults <- function(ma_fixed, wls, ivhet, henmi_copas, moreno, ma_random, penalized, ma_fixed_exclusions = NULL, ma_random_exclusions = NULL) {
  
  results_random <- data.frame(
    model = c("Penalized", "Random effects"),
    treatment_effect = c(penalized["trt_eff"], ma_random$beta),
    ci_lower = c(penalized["ci_lower"], ma_random$ci.lb),
    ci_upper = c(penalized["ci_upper"], ma_random$ci.ub),
    pi_lower = c(penalized["pi_lower"], predict(ma_random)$pi.lb),
    pi_upper = c(penalized["pi_upper"], predict(ma_random)$pi.ub),
    het = c(penalized["het"], ma_random$tau2)
  )
  
  results_fixed <- data.frame(
    model = c("Moreno", "Henmi Copas", "IVhet", "Weighted least squares", "Fixed effect"),
    treatment_effect = c(
      moreno["trt_eff"],
      henmi_copas["trt_eff"],
      ivhet["trt_eff"],
      wls["trt_eff"],
      ma_fixed$beta
    ),
    ci_lower = c(
      moreno["ci_lower"],
      henmi_copas["ci_lower"],
      ivhet["ci_lower"],
      wls["ci_lower"],
      ma_fixed$ci.lb
    ),
    ci_upper = c(
      moreno["ci_upper"],
      henmi_copas["ci_upper"],
      ivhet["ci_upper"],
      wls["ci_upper"],
      ma_fixed$ci.ub
    ),
    pi_lower = rep(NA, times = 5),
    pi_upper = rep(NA, times = 5),
    het = c(moreno["het"], NA, NA, wls["het"], 0)
  )

  if (!is.null(ma_random_exclusions)) {
    results_random <- rbind(
      data.frame(
        model = "Random effects with exclusions",
        treatment_effect = ma_random_exclusions$beta,
        ci_lower = ma_random_exclusions$ci.lb,
        ci_upper = ma_random_exclusions$ci.ub,
        pi_lower = predict(ma_random_exclusions)$pi.lb,
        pi_upper = predict(ma_random_exclusions)$pi.ub,
        het = ma_random_exclusions$tau2
      ),
      results_random
    )
  }
    
  if (!is.null(ma_fixed_exclusions)) {
    results_fixed <- rbind(
      data.frame(
        model = "Fixed effect with exclusions",
        treatment_effect = ma_fixed_exclusions$beta,
        ci_lower = ma_fixed_exclusions$ci.lb,
        ci_upper = ma_fixed_exclusions$ci.ub,
        pi_lower = NA,
        pi_upper = NA,
        het = 0
      ),
      results_fixed
    )
  }
  
  results <- rbind(results_random, results_fixed)
  return(results)
}