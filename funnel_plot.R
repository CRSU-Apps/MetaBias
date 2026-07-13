#' UI for the funnel plot module.
#' 
#' @param id Module ID.
funnel_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Funnel plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original funnel plot"),
        plotOutput(ns("funnel_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Funnel plot with ", p("exclusions", style = "color:#CD00CD"))),
        plotOutput(ns("funnel_plot_excluded"))
      ),
      
      bslib::layout_columns(
      
        numericInput(
          inputId = ns("x_min"),
          label = "x-axis min",
          value = -2,
          step = 0.1
        ),
      
        numericInput(
          inputId = ns("x_max"),
          label = "x-axis max",
          value = 3,
          step = 0.1
        ),
        
        radioButtons(
          inputId = ns("centre"),
          label = "Centre",
          choices = c("Treatment effect" = 1, "Zero" = 0) #dummy values
        ),
        
        col_widths = c(6, 6, 12),
        row_heights = c(2, 10)
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "funnel plot")),
        plotOutput(ns("funnel_plot_modified"))
      ),
      
      col_widths = c(6, 6, 6, 6)
    )
  )
}




#' Server for the funnel plot module.
#' 
#' @param id Module ID.
#' @param effect_sizes_original Original effect sizes.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
#' @return List of length 3:
#'  - x_min: x-axis lower limit.
#'  - x_max: x-axis upper limit.
#'  - centre: 1 for centring on the treatment effect, 0 for centring at zero.
funnel_plot_server <- function(
    id,
    effect_sizes_original,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
    ) {
  
  moduleServer(id, function(input, output, session) {
    
    #Set starting values for the x-axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "x_min",
        value = min(effect_sizes_original()$yi) |> round(digits = 1) - 1,
      )
      updateNumericInput(
        inputId = "x_max",
        value = max(effect_sizes_original()$yi) |> round(digits = 1) + 1,
      )
    })
    
    output$funnel_plot_excluded <- renderPlot({
      if (input$centre == 0) {
        metafor::funnel(
          x = ma_selected_excluded(),
          xlim = c(input$x_min, input$x_max),
          refline = 0
        )
      } else {
        metafor::funnel(
          x = ma_selected_excluded(),
          xlim = c(input$x_min, input$x_max),
        )
      }
    })
    
    output$funnel_plot_original <- renderPlot({
      if (input$centre == 0) {
        metafor::funnel(
          x = ma_selected_original(),
          xlim = c(input$x_min, input$x_max),
          refline = 0
        )
      } else {
        metafor::funnel(
          x = ma_selected_original(),
          xlim = c(input$x_min, input$x_max),
        )
      }
    })
    
    output$funnel_plot_modified <- renderPlot({
      if (input$centre == 0) {
        metafor::funnel(
          x = ma_selected_modified(),
          xlim = c(input$x_min, input$x_max),
          refline = 0
        )
      } else {
        metafor::funnel(
          x = ma_selected_original(),
          xlim = c(input$x_min, input$x_max),
        )
      }
    })
    
    return(
      list(
        x_min = reactive(input$x_min),
        x_max = reactive(input$x_max),
        centre = reactive(input$centre)
      )
    )
  })
}