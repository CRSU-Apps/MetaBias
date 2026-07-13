#' UI for the heterogeneity models module.
#' 
#' @param id Module ID.
heterogeneity_models_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Separate",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original forest plot"),
        plotOutput(ns("forest_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Forest plot with ", p("exclusions", style = "color:#CD00CD"))),
        plotOutput(ns("forest_plot_excluded"))
      ),
      
      bslib::card(
        bslib::layout_columns(
          
          numericInput(
            inputId = ns("x_min"),
            label = "x-axis min",
            value = -3,
            step = 0.1
          ),
          
          numericInput(
            inputId = ns("x_max"),
            label = "x-axis max",
            value = 5,
            step = 0.1
          ),
          
          col_widths = c(6, 6)
        )
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "forest plot")),
        plotOutput(ns("forest_plot_modified"))
      ),
      
      col_widths = c(6, 6, 6, 6),
      row_heights = c(5, 5)
    )
  )
}




#' Server for the heterogeneity models module.
#' 
#' @param id Module ID.
#' @param outcome_type "binary" or "continuous".
#' @param effect_sizes_original Original effect sizes.
#' @param effect_sizes_excluded excluded effect sizes.
#' @param effect_sizes_modified Modified effect sizes.
#' @param ma_fixed_original Fixed effects NMA results from the original data.
#' @param ma_fixed_excluded Fixed effects NMA results from the excluded data.
#' @param ma_fixed_modified Fixed effects NMA results from the modified data.
#' @param ma_random_original Random effects NMA results from the original data.
#' @param ma_random_excluded Random effects NMA results from the excluded data.
#' @param ma_random_modified Random effects NMA results from the modified data.
heterogeneity_models_server <- function(
    id,
    outcome_type,
    effect_sizes_original,
    effect_sizes_excluded,
    effect_sizes_modified,
    ma_fixed_original,
    ma_fixed_excluded,
    ma_fixed_modified,
    ma_random_original,
    ma_random_excluded,
    ma_random_modified
) {
  
  moduleServer(id, function(input, output, session) {
    
    prediction_interval_width <- reactive(
      predict(ma_random_original())$pi.ub - predict(ma_random_original())$pi.lb
    )
    
    #Set starting values for the x-axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "x_min",
        value = round(ma_random_original()$beta - prediction_interval_width(), digits = 1)
      )
      updateNumericInput(
        inputId = "x_max",
        value = round(ma_random_original()$beta + prediction_interval_width(), digits = 1)
      )
    })
    
    
    wls_original <- reactive(WeightedLeastSquares(effect_sizes_original()))
    wls_excluded <- reactive(WeightedLeastSquares(effect_sizes_excluded()))
    wls_modified <- reactive(WeightedLeastSquares(effect_sizes_modified()))
    
    ivhet_original <- reactive(
      IVHet(
        effect_sizes = effect_sizes_original(),
        trt_eff = ma_fixed_original()$beta,
        tau2 = ma_random_original()$tau2
      )
    )
    ivhet_excluded <- reactive(
      IVHet(
        effect_sizes = effect_sizes_excluded(),
        trt_eff = ma_fixed_excluded()$beta,
        tau2 = ma_random_excluded()$tau2
      )
    )
    ivhet_modified <- reactive(
      IVHet(
        effect_sizes = effect_sizes_modified(),
        trt_eff = ma_fixed_modified()$beta,
        tau2 = ma_random_modified()$tau2
      )
    )
    
    henmi_copas_original <- reactive(HenmiCopas(ma_fixed_original()))
    henmi_copas_excluded <- reactive(HenmiCopas(ma_fixed_excluded()))
    henmi_copas_modified <- reactive(HenmiCopas(ma_fixed_modified()))
    
    moreno_original <- reactive(Moreno(effect_sizes_original()))
    moreno_excluded <- reactive(Moreno(effect_sizes_excluded()))
    moreno_modified <- reactive(Moreno(effect_sizes_modified()))
    
    penalized_original <- reactive(Penalized(effect_sizes_original()))
    penalized_excluded <- reactive(Penalized(effect_sizes_excluded()))
    penalized_modified <- reactive(Penalized(effect_sizes_modified()))
  
    results_original <- reactive(
      CreateResults(
        penalized = penalized_original()$forest_plot_values,
        ma_random = ma_random_original(),
        moreno = moreno_original()$forest_plot_values,
        henmi_copas = henmi_copas_original()$forest_plot_values,
        ivhet = ivhet_original()$forest_plot_values,
        wls = wls_original()$forest_plot_values,
        ma_fixed = ma_fixed_original()
      )
    )
    
    results_excluded <- reactive(
      CreateResults(
        penalized = penalized_excluded()$forest_plot_values,
        ma_random = ma_random_excluded(),
        moreno = moreno_excluded()$forest_plot_values,
        henmi_copas = henmi_copas_excluded()$forest_plot_values,
        ivhet = ivhet_excluded()$forest_plot_values,
        wls = wls_excluded()$forest_plot_values,
        ma_fixed = ma_fixed_excluded()
      )
    )
    
    results_modified <- reactive(
      CreateResults(
        ma_fixed = ma_fixed_modified(),
        wls = wls_modified()$forest_plot_values,
        ivhet = ivhet_modified()$forest_plot_values,
        henmi_copas = henmi_copas_modified()$forest_plot_values,
        moreno = moreno_modified()$forest_plot_values,
        ma_random = ma_random_modified(),
        penalized = penalized_modified()$forest_plot_values,
      )
    )
    
    output$forest_plot_original <- renderPlot({
      ModelsForestPlot(
        results = results_original(),
        outcome_type = outcome_type(),
        x_axis_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })
    
    output$forest_plot_excluded <- renderPlot({
      ModelsForestPlot(
        results = results_excluded(),
        outcome_type = outcome_type(),
        x_axis_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })
    
    output$forest_plot_modified <- renderPlot({
      ModelsForestPlot(
        results = results_modified(),
        outcome_type = outcome_type(),
        x_axis_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })
    
    # model_weights_original <- reactive(
    #   data.frame(
    #     fixed = weights(ma_fixed_original()),
    #     wls = wls_original()$weights,
    #     ivhet = ivhet_original()$weights,
    #     henmi_copas = henmi_copas_original()$weights,
    #     moreno = moreno_original()$weights,
    #     random = weights(ma_random_original()),
    #     penalized = penalized_original()$weights,
    #     row.names = effect_sizes_original()$Study
    #   )
    # )
    # 
    # model_weights_excluded <- reactive(
    #   data.frame(
    #     fixed = weights(ma_fixed_excluded()),
    #     wls = wls_excluded()$weights,
    #     ivhet = ivhet_excluded()$weights,
    #     henmi_copas = henmi_copas_excluded()$weights,
    #     moreno = moreno_excluded()$weights,
    #     random = weights(ma_random_excluded()),
    #     penalized = penalized_excluded()$weights,
    #     row.names = effect_sizes_excluded()$Study
    #   )
    # )
    # 
    # model_weights_modified <- reactive(
    #   data.frame(
    #     fixed = weights(ma_fixed_modified()),
    #     wls = wls_modified()$weights,
    #     ivhet = ivhet_modified()$weights,
    #     henmi_copas = henmi_copas_modified()$weights,
    #     moreno = moreno_modified()$weights,
    #     random = weights(ma_random_modified()),
    #     penalized = penalized_modified()$weights,
    #     row.names = effect_sizes_modified()$Study
    #   )
    # )
    # 
    # return(
    #   list(
    #     original = model_weights_original,
    #     excluded = model_weights_excluded,
    #     modified = model_weights_modified
    #   )
    # )
    
  })
}