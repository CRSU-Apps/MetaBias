#' UI for the forest plot module.
#' 
#' @param id Module ID.
forest_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
  
    title = "Forest plot",
    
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

          tableOutput(ns("random_effects_variances")),
          
          checkboxInput(
            inputId = ns("colour"),
            label = "Add RoB colours"
          ),
          
          checkboxInput(
            inputId = ns("weights"),
            label = "Add weights"
          ),
          
          numericInput(
            inputId = ns("x_min"),
            label = "x-axis min",
            value = -26,
            step = 0.1
            ),
        
          numericInput(
            inputId = ns("x_max"),
            label = "x-axis max",
            value = 14,
            step = 0.1
          ),
          
          col_widths = c(12, 6, 6, 6, 6)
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




#' Server for the forest plot module.
#' 
#' @param id Module ID.
#' @param data_original Original dataset.
#' @param outcome_type "binary" or "continuous".
#' @param effect_sizes_original Original effect sizes.
#' @param effect_sizes_excluded Excluded effect sizes.
#' @param effect_sizes_modified Modified effect sizes.
#' @param ma_fixed_original fixed effect NMA results from the original data.
#' @param ma_fixed_excluded fixed effect NMA results from the excluded data.
#' @param ma_fixed_modified fixed effect NMA results from the modified data.
#' @param ma_random_original Random effects NMA results from the original data.
#' @param ma_random_excluded Random effects NMA results from the excluded data.
#' @param ma_random_modified Random effects NMA results from the modified data.
#' @return List of length 2:
#'  - x_min: x-axis lower limit.
#'  - x_max: x-axis upper limit.
#'  - colour: TRUE or FALSE.
#'  - weights: TRUE or FALSE.
forest_plot_server <- function(
    id,
    data_original,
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
    
    #Set starting values for the x-axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "x_min",
        # value = min(effect_sizes_original()$yi - 3 * sqrt(effect_sizes_original()$vi)) |> round(digits = 1) - 3,
        value = FindStartingXLimits(effect_sizes = effect_sizes_original())[1]
      )
      updateNumericInput(
        inputId = "x_max",
        # value = max(effect_sizes_original()$yi + 3 * sqrt(effect_sizes_original()$vi)) |> round(digits = 1) + 2,
        value = FindStartingXLimits(effect_sizes = effect_sizes_original())[2]
      )
    })

    transformation <- reactive(
      switch(
        outcome_type(),
        "binary" = exp,
        "continuous" = NULL
      )
    )
    
    rob <- reactive(if (input$colour) {"rob"} else {NULL})
    
    weights_original <- reactive(
      if (input$weights) {
        list(
          "FE weight" = weights(ma_fixed_original()),
          "RE weight" = weights(ma_random_original())
        )
      } else {
        NULL
      }
    )
    
    weights_excluded <- reactive(
      if (input$weights) {
        list(
          "FE weight" = weights(ma_fixed_excluded()),
          "RE weight" = weights(ma_random_excluded())
        )
      } else {
        NULL
      }
    )
    
    weights_modified <- reactive(
      if (input$weights) {
        list(
          "FE weight" = weights(ma_fixed_modified()),
          "RE weight" = weights(ma_random_modified())
        )
      } else {
        NULL
      }
    )
    
    output$forest_plot_original <- renderPlot({
      ForestPlot(
        effect_sizes = effect_sizes_original(),
        outcome_type = outcome_type(),
        cumulative = "none",
        rob = rob(),
        x_limits = c(lower = input$x_min, upper = input$x_max),
        weights = weights_original()
      )
    })
    
    output$forest_plot_excluded <- renderPlot({
      ForestPlot(
        effect_sizes = effect_sizes_excluded(),
        outcome_type = outcome_type(),
        cumulative = "none",
        rob = rob(),
        x_limits = c(lower = input$x_min, upper = input$x_max),
        weights = weights_excluded()
      )
    })
    
    output$forest_plot_modified <- renderPlot({
      ForestPlot(
        effect_sizes = effect_sizes_modified(),
        outcome_type = outcome_type(),
        cumulative = "none",
        rob = rob(),
        x_limits = c(lower = input$x_min, upper = input$x_max),
        weights = weights_modified()
      )
    })
    
    output$random_effects_variances <- renderTable(
      data.frame(
        Model = c("With exclusions", "Original", "Modified"),
        "Random effects variance" = c(
          ma_random_excluded()$tau2,
          ma_random_original()$tau2,
          ma_random_modified()$tau2
        ),
        check.names = FALSE
      ),
      align = "l"
    )
    
    return(
      list(
        x_min = reactive(input$x_min),
        x_max = reactive(input$x_max),
        colour = reactive(input$colour),
        weights = reactive(input$weights)
      )
    )
  })
}