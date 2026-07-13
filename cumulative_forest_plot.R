#' UI for the cumulative forest plot module.
#' 
#' @param id Module ID.
cumulative_forest_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Cumulative forest plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original cumulative forest plot"),
        plotOutput(ns("cumulative_forest_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Cumulative forest plot with ", p("exclusions", style = "color:#CD00CD"))),
        plotOutput(ns("cumulative_forest_plot_excluded"))
      ),
      
      bslib::card(
        bslib::layout_columns(
          
          tableOutput(ns("random_effects_variances")),
          
          checkboxInput(
            inputId = ns("colour"),
            label = "Add RoB colours"
          ),
          
          radioButtons(
            inputId = ns("order_by_rob"),
            label = "Order by RoB",
            choices = list("No" = "none", "High to low" = "high", "Low to high" = "low")
          ),
          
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
          
          col_widths = c(12, 6, 6, 6, 6)
        )
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "cumulative forest plot")),
        plotOutput(ns("cumulative_forest_plot_modified"))
      ),
      
      col_widths = c(6, 6, 6, 6),
      # row_heights = c(10, 1)
    )
  )
}




#' Server for the cumulative forest plot module.
#' 
#' @param id Module ID.
#' @param outcome_type "binary" or "continuous".
#' @param effects_type "fixed" or "random".
#' @param effect_sizes_original Original effect sizes.
#' @param effect_sizes_excluded excluded effect sizes.
#' @param effect_sizes_modified Modified effect sizes.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
#' @return List of length 4:
#'  - x_min: x-axis lower limit.
#'  - x_max: x-axis upper limit.
#'  - colour: Name of column in 'effect_sizes_...' containing risk of bias values (1 = low risk, 2 = medium, 3 = high).
#'  - order_by_rob: "none" for no ordering by RoB, "high" to order with high at the top, "low" to order with low at the top.
cumulative_forest_plot_server <- function(
    id,
    outcome_type,
    effects_type,
    effect_sizes_original,
    effect_sizes_excluded,
    effect_sizes_modified,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
    ) {
  
  moduleServer(id, function(input, output, session) {

    cumulative_effect_sizes_original <- reactive(
      CumulativeEffectSizes(
        effect_sizes = effect_sizes_original(),
        outcome_type = outcome_type(),
        cumulative = effects_type(),
        order_by_rob = input$order_by_rob
      )
    )
    
    cumulative_effect_sizes_excluded <- reactive(
      CumulativeEffectSizes(
        effect_sizes = effect_sizes_excluded(),
        outcome_type = outcome_type(),
        cumulative = effects_type(),
        order_by_rob = input$order_by_rob
      )
    )
    
    cumulative_effect_sizes_modified <- reactive(
      CumulativeEffectSizes(
        effect_sizes = effect_sizes_modified(),
        outcome_type = outcome_type(),
        cumulative = effects_type(),
        order_by_rob = input$order_by_rob
      )
    )
    
    #Set starting values for the x-axis limits based on the data
    observe({
      starting_x_limits <- FindStartingXLimits(cumulative_effect_sizes_original())
      updateNumericInput(
        inputId = "x_min",
        value = starting_x_limits[1]
      )
      updateNumericInput(
        inputId = "x_max",
        value = starting_x_limits[2]
      )
    })
    
    rob <- reactive(if (input$colour) {"rob"} else {NULL})
    
    output$cumulative_forest_plot_original <- renderPlot({
      ForestPlot(
        effect_sizes = cumulative_effect_sizes_original(),
        outcome_type = outcome_type(),
        cumulative = effects_type(),
        rob = rob(),
        x_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })
    
    output$cumulative_forest_plot_excluded <- renderPlot({
      ForestPlot(
        effect_sizes = cumulative_effect_sizes_excluded(),
        outcome_type = outcome_type(),
        cumulative = effects_type(),
        rob = rob(),
        x_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })
    
    output$cumulative_forest_plot_modified <- renderPlot({
      ForestPlot(
        effect_sizes = cumulative_effect_sizes_modified(),
        outcome_type = outcome_type(),
        cumulative = effects_type(),
        rob = rob(),
        x_limits = c(lower = input$x_min, upper = input$x_max)
      )
    })
    
    output$random_effects_variances <- renderTable(
      data.frame(
        Model = c("With exclusions", "Original", "Modified"),
        "Random effects variance" = c(
          ma_selected_excluded()$tau2,
          ma_selected_original()$tau2,
          ma_selected_modified()$tau2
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
        order_by_rob = reactive(input$order_by_rob)
      )
    )
  })
}