#' UI for the Baujat plot module.
#' 
#' @param id Module ID.
baujat_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Baujat plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original Baujat plot"),
        plotOutput(ns("baujat_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Baujat plot with ", p("exclusions", style = "color:#CD00CD"))),
        plotOutput(ns("baujat_plot_excluded"))
      ),
      
      bslib::layout_columns(
      
        numericInput(
          inputId = ns("x_max"),
          label = "x-axis max",
          min = 1,
          step = 0.1,
          value = 4
        ),
        
        numericInput(
          inputId = ns("y_max"),
          label = "y-axis max",
          min = 1,
          step = 0.1,
          value = 4
        ),
        
        p("NOTE: Under the fixed effect model the x-axis is the ''contribution to overall heterogeneity''. This is the contribution towards the Q-statistic. Since the Q-statistic is defined with fixed effect weights, it is not appropriate to use the same label for the random effects model. Hence the term ''squared Pearson residual'' is used. This is equivalent to the contribution to the Q-statistic under the fixed effect model, and is also a correct description under the random effects model, in which the fixed effect weights are replaced with random effects weights."),
        
        col_widths = c(6, 6, 12)
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "Baujat plot")),
        plotOutput(ns("baujat_plot_modified"))
      ),
      
      col_widths = c(6, 6, 6, 6),
    )
  )
}




#' Server for the Baujat plot module.
#' 
#' @param id Module ID.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
#' @return List of length 2:
#'  - x_min: x-axis lower limit.
#'  - x_max: x-axis upper limit.
baujat_plot_server <- function(
    id,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
    ) {
  
  moduleServer(id, function(input, output, session) {
    
    #Create the Baujat plot to get default axis limits
    baujat_object_original <- reactive(
      metafor::baujat(x = ma_selected_original())
    )
    
    #Set starting values for the x-axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "baujat_plot_x_max",
        value = max(baujat_object_original()$x) |> round(digits = 1) + 1,
      )
      updateNumericInput(
        inputId = "baujat_plot_y_max",
        value = max(baujat_object_original()$y) |> round(digits = 1) + 1,
      )
    })
    
    output$baujat_plot_original <- renderPlot({
      metafor::baujat(
        x = ma_selected_original(),
        xlim = c(0, input$x_max),
        ylim = c(0, input$y_max)
      )
    })
    
    output$baujat_plot_excluded <- renderPlot({
      metafor::baujat(
        x = ma_selected_excluded(),
        xlim = c(0, input$x_max),
        ylim = c(0, input$y_max)
      )
    })
    
    output$baujat_plot_modified <- renderPlot({
      metafor::baujat(
        x = ma_selected_modified(),
        xlim = c(0, input$x_max),
        ylim = c(0, input$y_max)
      )
    })
    
    return(
      list(
        x_max = reactive(input$x_max),
        y_max = reactive(input$y_max)
      )
    )
  })
}