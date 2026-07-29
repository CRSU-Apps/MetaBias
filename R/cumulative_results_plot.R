#' UI for the cumulative results plot module.
#' 
#' @param id Module ID.
cumulative_results_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Cumulative results plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original cumulative results plot"),
        uiOutput(ns("cumulative_results_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Cumulative results plot with ", p("exclusions", style = "color:#CD00CD"))),
        uiOutput(ns("cumulative_results_plot_excluded"))
      ),
      
      bslib::layout_columns(
        
        numericInput(
          inputId = ns("x_min"),
          label = "x-axis min",
          step = 0.1,
          value = 4
        ),
        
        numericInput(
          inputId = ns("x_max"),
          label = "x-axis max",
          step = 0.1,
          value = 4
        ),
        
        numericInput(
          inputId = ns("y_max"),
          label = "y-axis max",
          step = 0.1,
          value = 4
        ),
        
        col_widths = c(6, 6, -6, 6),
        row_heights = c(2, 10)
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "cumulative results plot")),
        uiOutput(ns("cumulative_results_plot_modified"))
      ),
      
      col_widths = c(6, 6, 6, 6),
    )
  )
}




#' Server for the cumulative results plot module.
#' 
#' @param id Module ID.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
#' @return List of length 3:
#'  - x_min: x-axis lower limit.
#'  - x_max: x-axis upper limit.
#'  - y_max: y-axis upper limit.
cumulative_results_plot_server <- function(
    id,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
) {
  
  moduleServer(id, function(input, output, session) {
    
    cumul_ma_original <- reactive(
      metafor::cumul(x = ma_selected_original())
    )
    
    #Set starting values for the axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "x_min",
        value = Enlarge(number = min(cumul_ma_original()$estimate), min_max = "min") |> round(digits = 1)
      )
      updateNumericInput(
        inputId = "x_max",
        value = Enlarge(number = max(cumul_ma_original()$estimate), min_max = "max") |> round(digits = 1)
      )
      updateNumericInput(
        inputId = "y_max",
        value = Enlarge(number = max(cumul_ma_original()$tau2), min_max = "max") |> round(digits = 1)
      )
    })
    
    output$cumulative_results_plot_original <- renderUI({
      if (ma_selected_original()$method == "SJ") {
        renderPlot({
          plot(
            metafor::cumul(x = ma_selected_original()),
            xlim = c(input$x_min, input$x_max),
            ylim = c(0, input$y_max)
          )
        })
      } else {
        renderText("The cumulative results plot is only for random effects models.")
      }
    })
    
    output$cumulative_results_plot_excluded <- renderUI({
      if (ma_selected_excluded()$method == "SJ") {
        renderPlot({
          plot(
            metafor::cumul(x = ma_selected_excluded()),
            xlim = c(input$x_min, input$x_max),
            ylim = c(0, input$y_max)
          )
        })
      } else {
        renderText("The cumulative results plot is only for random effects models.")
      }
    })
    
    output$cumulative_results_plot_modified <- renderUI({
      if (ma_selected_modified()$method == "SJ") {
        renderPlot({
          plot(
            metafor::cumul(x = ma_selected_modified()),
            xlim = c(input$x_min, input$x_max),
            ylim = c(0, input$y_max)
          )
        })
      } else {
        renderText("The cumulative results plot is only for random effects models.")
      }
    })
    
    return(
      list(
        x_min = reactive(input$x_min),
        x_max = reactive(input$x_max),
        y_max = reactive(input$y_max)
      )
    )
  })
}