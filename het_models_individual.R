#' UI for the heterogeneity models module.
#' 
#' @param id Module ID.
het_models_individual_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Exclusions as models",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::layout_columns(

          radioButtons(
            inputId = ns("selected_data_set"),
            label = "Select dataset",
            choiceNames = list(
              span("Original and original with ", span("exclusions", style = "color:#CD00CD")),
              span(
                span("Modified", style = "color:#8B6508"), " and ",
                span("modified", style = "color:#8B6508"), " with ",
                span("exclusions", style = "color:#CD00CD")
              )
            ),
            choiceValues = list("original", "modified"),
            selected = "original",
          ),
          
          numericInput(
            inputId = ns("x_min"),
            label = "x-axis min",
            value = -3,
            step = 0.1,
            width = "50%"
          ),
          
          numericInput(
            inputId = ns("x_max"),
            label = "x-axis max",
            value = 5,
            step = 0.1,
            width = "50%"
          ),
          
          p("This tab applies the fixed effect, random effects, and other models to the original or modified datasets. In addition, the fixed and random effects models are applied to the selected (original or modified) dataset with exclusions. The results are displayed in a single forest plot. This is the only part of the app where a model can be applied to a dataset that is modified and has exclusions at the same time."),
          
          col_widths = c(12, 12, 12, 12)
        )
      ),
      
      bslib::card(
        bslib::card_header("Selected forest plot"),
        plotOutput(ns("forest_plot_selected"))
      ),
      
      col_widths = c(3, 9),
    )
  )
}




#' Server for the heterogeneity models module.
#' 
#' @param id Module ID.
#' @param outcome_type "binary" or "continuous".
#' @param inclusions_row_index Row index in 'effect_sizes_original' or '_modified' of studies to include.
#' @param effect_sizes_original Original effect sizes.
#' @param effect_sizes_modified Modified effect sizes.
#' @param ma_fixed_original Fixed effects NMA results from the original data.
#' @param ma_fixed_modified Fixed effects NMA results from the modified data.
#' @param ma_random_original Random effects NMA results from the original data.
#' @param ma_random_modified Random effects NMA results from the modified data.
#' @return Named list of data frames:
#'  - 'original': Model weights for the original data, with models as columns and studies as rows.
#'  - 'excluded': Model weights for the excluded data.
#'  - 'modified': Model weights for the modified data.
het_models_individual_server <- function(
    id,
    outcome_type,
    inclusions_row_index,
    effect_sizes_original,
    effect_sizes_modified,
    ma_fixed_original,
    ma_fixed_modified,
    ma_random_original,
    ma_random_modified
) {
  
  moduleServer(id, function(input, output, session) {
    
    effect_sizes_selected <- reactive(
      switch(
        input$selected_data_set,
        "original" = effect_sizes_original(),
        "modified" = effect_sizes_modified()
      )
    )
    
    ma_fixed_selected <- reactive(
      switch(
        input$selected_data_set,
        "original" = ma_fixed_original(),
        "modified" = ma_fixed_modified()
      )
    )
    
    ma_random_selected <- reactive(
      switch(
        input$selected_data_set,
        "original" = ma_random_original(),
        "modified" = ma_random_modified()
      )
    )
    
    prediction_interval_width <- reactive(
      predict(ma_random_selected())$pi.ub - predict(ma_random_selected())$pi.lb
    )
    
    #Set starting values for the x-axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "x_min",
        value = round(ma_random_selected()$beta - prediction_interval_width(), digits = 1)
      )
      updateNumericInput(
        inputId = "x_max",
        value = round(ma_random_selected()$beta + prediction_interval_width(), digits = 1)
      )
    })
    
    
    wls_selected <- reactive(WeightedLeastSquares(effect_sizes_original()))
    
    ivhet_selected <- reactive(
      IVHet(
        effect_sizes = effect_sizes_selected(),
        trt_eff = ma_fixed_selected()$beta,
        tau2 = ma_random_selected()$tau2
      )
    )
    
    henmi_copas_selected <- reactive(HenmiCopas(ma_fixed_selected()))
    
    moreno_selected <- reactive(Moreno(effect_sizes_selected()))
    
    penalized_selected <- reactive(Penalized(effect_sizes_selected()))
    
    effect_sizes_exclusions <- reactive(
      effect_sizes_selected()[inclusions_row_index(), ]
    )
    
    outcome_measure <- reactive(
      switch(
        outcome_type(),
        "binary" = "OR",
        "continuous" = "MD"
      )
    )
    
    ma_fixed_exclusions <- reactive(
      metafor::rma(
        measure = outcome_measure(),
        yi = yi,
        vi = vi,
        method = "EE",
        data = effect_sizes_exclusions()
      )
    )
    
    ma_random_exclusions <- reactive(
      metafor::rma(
        measure = outcome_measure(),
        yi = yi,
        vi = vi,
        # method = "REML",
        method = "SJ",
        data = effect_sizes_exclusions()
      )
    )

    results_selected <- reactive(
      CreateResults(
        ma_fixed = ma_fixed_selected(),
        wls = wls_selected()$forest_plot_values,
        ivhet = ivhet_selected()$forest_plot_values,
        henmi_copas = henmi_copas_selected()$forest_plot_values,
        moreno = moreno_selected()$forest_plot_values,
        ma_random = ma_random_selected(),
        penalized = penalized_selected()$forest_plot_values,
        ma_fixed_exclusions = ma_fixed_exclusions(),
        ma_random_exclusions = ma_random_exclusions()
      )
    )
    
    output$forest_plot_selected <- renderPlot({
      ModelsForestPlot(
        results = results_selected(),
        outcome_type = outcome_type(),
        x_axis_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })

  })
}