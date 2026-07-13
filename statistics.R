#' UI for the statistics module.
#' 
#' @param id Module ID.
statistics_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Statistics",
    tableOutput(ns("statistics_table"))
    
  )
}




#' Server for the statistics module.
#' 
#' @param id Module ID.
#' @param outcome_type "binary" or "continuous".
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
statistics_server <- function(
    id,
    outcome_type,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
) {
  
  moduleServer(id, function(input, output, session) {
    
    Rnd <- function(number) {
      if (number >= 10) {
        rounded <- round(number, digits = 1)
      } else {
        rounded <- sprintf(fmt = "%.3f", number)
        if (rounded == "-0.000") {
          rounded <- "0.000"
        }
      }
      return(rounded)
    }
    
    treatment_effect_text <- reactive(
      switch(
        outcome_type(),
        "binary" = "Pooled treatment effect (log odds ratio)",
        "continuous" = "Pooled treatment effect"
      )
    )
    
    output$statistics_table <- renderTable({
      data.frame(
        Statistic = c(
          treatment_effect_text(),
          "Standard error",
          "95% confidence interval",
          "95% CI width",
          "p-value",
          "Tau",
          "Tau squared",
          "I squared",
          "H squared",
          "Q p-value"
        ),
        Original= c(
          ma_selected_original()$beta |> Rnd(),
          ma_selected_original()$se |> Rnd(),
          paste0(
            "(", ma_selected_original()$ci.lb |> Rnd(),
            ", ", ma_selected_original()$ci.ub |> Rnd(), ")"
          ),
          Rnd(ma_selected_original()$ci.ub - ma_selected_original()$ci.lb),
          ma_selected_original()$pval |> Rnd(),
          sqrt(ma_selected_original()$tau2) |> Rnd(),
          ma_selected_original()$tau2 |> Rnd(),
          ma_selected_original()$I2 |> Rnd(),
          ma_selected_original()$H2 |> Rnd(),
          ma_selected_original()$QEp |> Rnd()
        ),
        "With exclusions" = c(
          ma_selected_excluded()$beta |> Rnd(),
          ma_selected_excluded()$se |> Rnd(),
          paste0(
            "(", ma_selected_excluded()$ci.lb |> Rnd() ,
            ", ", ma_selected_excluded()$ci.ub |> Rnd(), ")"
          ),
          Rnd(ma_selected_excluded()$ci.ub - ma_selected_excluded()$ci.lb),
          ma_selected_excluded()$pval |> Rnd(),
          sqrt(ma_selected_excluded()$tau2) |> Rnd(),
          ma_selected_excluded()$tau2 |> Rnd(),
          ma_selected_excluded()$I2 |> Rnd(),
          ma_selected_excluded()$H2 |> Rnd(),
          ma_selected_excluded()$QEp |> Rnd()
        ),
        Modified = c(
          ma_selected_modified()$beta |> Rnd(),
          ma_selected_modified()$se |> Rnd(),
          paste0(
            "(", ma_selected_modified()$ci.lb |> Rnd() ,
            ", ", ma_selected_modified()$ci.ub |> Rnd(), ")"
          ),
          Rnd(ma_selected_modified()$ci.ub - ma_selected_modified()$ci.lb),
          ma_selected_modified()$pval |> Rnd(),
          sqrt(ma_selected_modified()$tau2) |> Rnd(),
          ma_selected_modified()$tau2 |> Rnd(),
          ma_selected_modified()$I2 |> Rnd(),
          ma_selected_modified()$H2 |> Rnd(),
          ma_selected_modified()$QEp |> Rnd()
        ),
        "Original - with exclusions" = c(
          (ma_selected_original()$beta - ma_selected_excluded()$beta) |> Rnd(),
          Rnd(ma_selected_original()$se - ma_selected_excluded()$se),
          NA,
          Rnd((ma_selected_excluded()$ci.ub - ma_selected_excluded()$ci.lb) - (ma_selected_original()$ci.ub - ma_selected_original()$ci.lb)),
          Rnd(ma_selected_original()$pval - ma_selected_excluded()$pval),
          Rnd(sqrt(ma_selected_original()$tau2) - sqrt(ma_selected_excluded()$tau2)),
          Rnd(ma_selected_original()$tau2 - ma_selected_excluded()$tau2),
          Rnd(ma_selected_original()$I2 - ma_selected_excluded()$I2),
          Rnd(ma_selected_original()$H2 - ma_selected_excluded()$H2),
          Rnd(ma_selected_original()$QEp - ma_selected_excluded()$QEp)
        ),
        "Modified - with exclusions" = c(
          (ma_selected_modified()$beta - ma_selected_excluded()$beta) |> Rnd(),
          Rnd(ma_selected_modified()$se - ma_selected_excluded()$se),
          NA,
          Rnd((ma_selected_excluded()$ci.ub - ma_selected_excluded()$ci.lb) - (ma_selected_modified()$ci.ub - ma_selected_modified()$ci.lb)),
          Rnd(ma_selected_modified()$pval - ma_selected_excluded()$pval),
          Rnd(sqrt(ma_selected_modified()$tau2) - sqrt(ma_selected_excluded()$tau2)),
          Rnd(ma_selected_modified()$tau2 - ma_selected_excluded()$tau2),
          Rnd(ma_selected_modified()$I2 - ma_selected_excluded()$I2),
          Rnd(ma_selected_modified()$H2 - ma_selected_excluded()$H2),
          Rnd(ma_selected_modified()$QEp - ma_selected_excluded()$QEp)
        ),
        check.names = FALSE
      )
    })
    
  })
}