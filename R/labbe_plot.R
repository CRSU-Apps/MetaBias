#' UI for the l'Abbe plot module.
#' 
#' @param id Module ID.
labbe_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "l'Abbe plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original l'Abbe plot"),
        uiOutput(ns("labbe_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("l'Abbe plot with ", p("exclusions", style = "color:#CD00CD"))),
        uiOutput(ns("labbe_plot_excluded"))
      ),
      
      bslib::card(
        bslib::layout_columns(
          
          numericInput(
            inputId = ns("axes_min"),
            label = "Axes min",
            value = -26,
            step = 0.1
          ),
          
          numericInput(
            inputId = ns("axes_max"),
            label = "Axes max",
            value = 14,
            step = 0.1
          ),
          
          checkboxInput(
            inputId = ns("ci"),
            label = "Confidence intervals",
            value = TRUE
          ),
          
          checkboxInput(
            inputId = ns("pi"),
            label = "Prediction intervals",
            value = TRUE
          ),
          
          col_widths = c(6, 6, 6, 6),
          row_heights = c(2, 10)
        )
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "l'Abbe plot")),
        "There is no modified l'Abbe plot, because the plot shows arm-level data, which cannot be modified in this app."
      ),
      
      col_widths = c(6, 6, 6, 6),
      row_heights = c(5, 5)
    )
  )
}



#' Server for the l'Abbe plot module.
#' 
#' @param id Module ID.
#' @param effects_type "fixed" or "random".
#' @param outcome_measure "OR" or "RR" (binary), or "MD" (continuous).
#' @param outcome_type "binary" or "continuous".
#' @param data_original Original dataset.
#' @param data_excluded Dataset with exclusions.
#' @param data_modified Modified_dataset.
#' @return list of length 4:
#'  - "axes_min": axes lower limit.
#'  - "axes_max": axes upper limit.
#'  - "ci": Inclusion of confidence intervals.
#'  - "pi": Inclusion of prediction intervals.
labbe_plot_server <- function(
    id,
    effects_type,
    outcome_measure,
    outcome_type,
    data_original,
    data_excluded,
    data_modified
) {
  
  moduleServer(id, function(input, output, session) {

    #Find starting values for the axis limits
    starting_limits <- reactive({
      if (is.element(outcome_type(), c("binary"))) {
        group_measure <- switch(
          outcome_measure(),
          "OR" = "PLO",
          "RR" = "PLN"
        )
        group1 <- metafor::escalc(
          measure = group_measure,
          xi = R.2,
          ni = N.2,
          data = data_original()
        )
        group2 <- metafor::escalc(
          measure = group_measure,
          xi = R.1,
          ni = N.1,
          data = data_original()
        )
      } else if (outcome_type() == "continuous") {
        group1 <- metafor::escalc(
          measure = "MN",
          mi = Mean.2,
          ni = N.2,
          sdi = SD.2,
          data = data_original()
        )
        group2 <- metafor::escalc(
          measure = "MN",
          mi = Mean.1,
          ni = N.1,
          sdi = SD.1,
          data = data_original()
        )
      }
      return(c(min(c(group1$yi, group2$yi)), max(c(group1$yi, group2$yi))))
    })
    
    #Set starting values for the axis limits based on the data
    observe({
      updateNumericInput(
        inputId = "axes_min",
        value = Enlarge(starting_limits()[1], min_max = "min") |> round(digits = 1)
      )
      updateNumericInput(
        inputId = "axes_max",
        value = Enlarge(starting_limits()[2], min_max = "max") |> round(digits = 1)
      )
    })
    
    effects <- reactive(
      switch(
        effects_type(),
        "fixed" = "EE",
        "random" = "SJ"
      )
    )
    
    #The model needs to be run on the data, not on the effect sizes, so that it contains arm-level information.
    ma_selected_original <- reactive(
      if (is.element(outcome_measure(), c("OR", "RR"))) {
        metafor::rma(
          measure = outcome_measure(),
          ai = R.2,
          n1i = N.2,
          ci = R.1,
          n2i = N.1,
          method = effects(),
          data = data_original()
        )
      } else if (outcome_measure() == "MD") {  
        #Enter dummy data for continuous, to avoid an error message
        metafor::rma(
          measure = "RR",
          ai = Mean.2,
          n1i = N.2,
          ci = Mean.1,
          n2i = N.1,
          method = effects(),
          data = data_original()
        )
      }
    )
    
    ma_selected_excluded <- reactive(
      if (is.element(outcome_measure(), c("OR", "RR"))) {
        metafor::rma(
          measure = outcome_measure(),
          ai = R.2,
          n1i = N.2,
          ci = R.1,
          n2i = N.1,
          method = effects(),
          data = data_excluded()
        )
      } else if (outcome_measure() == "MD") {  
        #Enter dummy data for continuous, to avoid an error message
        metafor::rma(
          measure = "RR",
          ai = Mean.2,
          n1i = N.2,
          ci = Mean.1,
          n2i = N.1,
          method = effects(),
          data = data_excluded()
        )
      }
    )
    
    output$labbe_plot_original <- renderUI(
      if (is.element(outcome_measure(), c("OR", "RR"))) {
        renderPlot({
          metafor::labbe(
            x = ma_selected_original(),
            lim = c(input$axes_min, input$axes_max),
            ci = input$ci,
            pi = input$pi && effects_type() == "random",
            legend = TRUE
          )
        })
      } else if (outcome_measure() == "MD") {
        renderText("l'Abbe plot not currently implemented for continuous outcomes.")
      }
    )
    
    output$labbe_plot_excluded <- renderUI(
      if (is.element(outcome_measure(), c("OR", "RR"))) {
        renderPlot({
          metafor::labbe(
            x = ma_selected_excluded(),
            lim = c(input$axes_min, input$axes_max),
            ci = input$ci,
            pi = input$pi && effects_type() == "random",
            legend = TRUE
          )
        })
      } else if (outcome_measure() == "MD") {
        renderText("l'Abbe plot not currently implemented for continuous outcomes.")
      }
    )
    
    
    return(
      list(
        axes_min = reactive(input$axes_min),
        axes_max = reactive(input$axes_max),
        ci = reactive(input$ci),
        pi = reactive(input$pi)
      )
    )
  })
}