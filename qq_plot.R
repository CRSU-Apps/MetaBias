#' UI for the QQ plot module.
#' 
#' @param id Module ID.
qq_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "QQ plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original QQ plot"),
        plotOutput(ns("qq_plot_random_effects_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("QQ plot with ", p("exclusions", style = "color:#CD00CD"))),
        plotOutput(ns("qq_plot_random_effects_excluded"))
      ),
      
      numericInput(
        inputId = ns("axes_min"),
        label = "Axes min",
        value = -2.5,
        step = 0.1
      ),
      
      numericInput(
        inputId = ns("axes_max"),
        label = "Axes max",
        value = 2.5,
        step = 0.1
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "QQ plot")),
        plotOutput(ns("qq_plot_random_effects_modified"))
      ),
      
      col_widths = c(6, 6, 3, 3, 6),
    )
  )
}




#' Server for the QQ plot module.
#' 
#' @param id Module ID.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
#' @return List of length 2:
#'  - axes_min: x-axis and y-axis lower limit.
#'  - axes_max: x-axis and y-axis upper limit.
qq_plot_server <- function(
    id,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
    ) {
  
  moduleServer(id, function(input, output, session) {

    title <- reactive(
      switch(
        ma_selected_original()$method,
        "SJ" = "Random effects",
        "EE" = "Fixed effects"
      )
    )
      
    output$qq_plot_random_effects_original <- renderPlot({
      qqnorm(
        ma_selected_original(),
        main = title(),
        xlim = c(input$qq_plot_axes_min, input$qq_plot_axes_max),
        ylim = c(input$qq_plot_axes_min, input$qq_plot_axes_max)
      )
    })
    
    output$qq_plot_random_effects_excluded <- renderPlot({
      qqnorm(
        ma_selected_excluded(),
        main = title(),
        xlim = c(input$qq_plot_axes_min, input$qq_plot_axes_max),
        ylim = c(input$qq_plot_axes_min, input$qq_plot_axes_max)
      )
    })
    
    output$qq_plot_random_effects_modified <- renderPlot({
      qqnorm(
        ma_selected_modified(),
        main = title(),
        xlim = c(input$qq_plot_axes_min, input$qq_plot_axes_max),
        ylim = c(input$qq_plot_axes_min, input$qq_plot_axes_max)
      )
    })
    
    return(
      list(
        axes_min = reactive(input$axes_min),
        axes_max = reactive(input$axes_max)
      )
    )
    
  })
}