#' UI for the model descriptions module.
#' 
#' @param id Module ID.
model_descriptions_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Model descriptions",
    
    bslib::layout_columns(
      
      bslib::card(
        
        strong("Fixed effect"),
        p("The standard fixed effect model. It is assumed that each treatment effect is an estimate of an underlying 'true' treatment effect. The pooled treatment effect is estimated as a weighted sum of the individual treatment effects, with the weights equal to the inverse of the individual treatment effects' variances. The assumption underpinning this method is that the variation in the individual treatment effects is explained by error variance alone."),
        strong("Random effects"),
        p("The standard random effects model. It is assumed that each treatment effect is an observation from a distribution of 'true' treatment effects. The pooled treatment effect is an estimate of the mean of this distribution. As in the fixed effect model, the pooled treatment effect is estimated as a weighted sum of the individual treatment effects, except the weights are the inverses of the individual treatment effects' variances plus the random effects variance. In this app the random effects variance is estimated using the Sidik-Jonkman estimator."),
        strong("Weighted least squares"),
        p("Same as the fixed effect model, except that a multiplicative variance parameter is introduced; the variance of each study's treatment effect is assumed to be the observed variance in the study multiplied by a constant that is common to all studies. If this constant was fixed to be 1 then the model would be the fixed effect model. An equivalent way to think of the model is to regard it as a multiplicative version of the random effects model, i.e. the variance of each individual treatment effect is enlarged by a multiplicative factor rather than an additive factor."),
        span("Reference: ", em("Neither fixed nor random: weighted least squares meta-analysis"), ", Stanley et al., Statistics in Medicine (2015) 34 2116-2127."),
        strong("Inverse variance heterogeneity (IVhet)"),
        span("This is a fixed effect model that uses modified variances for the individual studies' treatment effects. Each variance \\(v\\) is inflated to \\(v + \\tau^2\\) where \\(\\tau^2\\) is the random effects variance. This inflation of variances is not applied to the weights, i.e. the weights are still \\(1 / v\\). Therefore the pooled treatment effect is the same as in the fixed effect model."),
        span("Reference: ", em("Advances in the meta-analysis of heterogeneous clinical trials I: The inverse variance heterogeneity model"), ", Doi et al., Contemporary Clinical Trials 45 (2015) 130–138."),
        strong("Henmi-Copas"),
        p("The pooled treatment effect estimate is the same as in the fixed effect model, and its variance is a modified version of the corresponding variance from the random effects model. The random effects variance is usually assumed to be a constant, despite the fact that it is estimated from the data. This model does not make the simplifying assumption that the random effects variance is constant, and estimates the sampling distribution of the pooled treatment effect accordingly."),
        span("Reference: ", em("Confidence intervals for random effects meta-analysis and robustness to publication bias"), ", Henmi et al., Statistics in Medicine 2010, 29 2969–2983."),
        strong("Moreno"),
        p("In this model the fixed effect model is modified by the inclusion of a multiplicative variance parameter, as in the weighted least squares model, and in addition the individual treatment effects' variances are included as a covariate. The inclusion of the covariate changes the interpretation of the treatment effect parameter to 'the treatment effect for a theoretical study of infinite size'."),
        span("Reference: ", em("A generalized weighting regression-derived meta-analysis estimator robust to small-study effects and heterogeneity"), ", Moreno et al., Statistics in Medicine 2012, 31 1407–1417."),
        strong("Penalized"),
        span("Parameter estimation in frequentist models is often done by maximum likelihood. This model introduces a penalty term into the log-likelihood for the random effects model, that lowers the random effects variance if there is a belief that it would be overestimated in the standard random effects model. The penalty term takes the form \\(\\lambda\\) \\(p(\\tau^2)\\) for some constant \\(\\lambda \\geq 0\\) and some function \\(p\\). When \\(\\lambda = 0\\) the model is equivalent to the random effects model and when \\(\\lambda\\) is large enough it is equivalent to the fixed effect model. A reasonable value for \\(\\lambda\\) is automatically selected and the function \\(p\\) is set to be the identity function."),
        span("Reference: ", em("A penalization approach to random-effects meta-analysis"), ", Wang et al., Statistics in Medicine 2022 February 10; 41(3): 500–516.")
      ),
      
      col_widths = 12
    )
  )
}

