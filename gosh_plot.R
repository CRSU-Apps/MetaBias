#' UI for the GOSH plot module.
#' 
#' @param id Module ID.
gosh_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "GOSH plot",
    
    bslib::layout_columns(

      bslib::card(
        bslib::card_header("Original GOSH plot"),
        uiOutput(ns("gosh_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("GOSH plot with ", p("exclusions", style = "color:#CD00CD"))),
        uiOutput(ns("gosh_plot_excluded"))
      ),
      
      bslib::layout_columns(
        actionButton(
          inputId = ns("run_gosh_original"),
          label = "Run original GOSH plot"
        ),
        
        actionButton(
          inputId = ns("run_gosh_excluded"),
          label = "Run excluded GOSH plot"
        ),
      
        p(span("WARNING:", style = "color:red"), "Running the GOSH plot with more than 10 studies in a random effects model can take a very long time! The fixed effect model runs much faster but will also become slow when the number of studies approaches 20."),
        
        actionButton(
          inputId = ns("run_gosh_modified"),
          label = "Run modified GOSH plot"
        ),
        
        col_widths = c(6, 6, 6, 6),
        row_heights = c(1, 1)
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "GOSH plot")),
        uiOutput(ns("gosh_plot_modified"))
      ),

      col_widths = c(6, 6, 6, 6),
    )
  )
}




#' Server for the GOSH plot module.
#' 
#' @param id Module ID.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
#' @return List of length 3:
#'  - gosh_original: GOSH object for the original dataset.
#'  - gosh_excluded: GOSH object for the dataset with exclusions.
#'  - gosh_modified: GOSH object for the modified dataset.
gosh_plot_server <- function(
    id,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
    ) {
  
  moduleServer(id, function(input, output, session) {
    
    #Original GOSH object, not updated automatically
    gosh_original <- reactive({
      withProgress(
        expr = metafor::gosh(x = ma_selected_original()),
        message = "Running GOSH plot",
        value = 0.5
      )
    }) |> bindEvent(input$run_gosh_original)
    
    #Excluded GOSH object, not updated automatically
    gosh_excluded <- reactive({
      withProgress(
        expr = metafor::gosh(x = ma_selected_excluded()),
        message = "Running GOSH plot",
        value = 0.5
      )
    }) |> bindEvent(input$run_gosh_excluded)
    
    #Modified GOSH object, not updated automatically
    gosh_modified <- reactive({
      withProgress(
        expr = metafor::gosh(x = ma_selected_modified()),
        message = "Running GOSH plot",
        value = 0.5
      )
    }) |> bindEvent(input$run_gosh_modified)
    
    output$gosh_plot_original <- renderUI({
      if (CheckExists(gosh_original())) {
        renderPlot(
          plot(gosh_original())
        )
      } else {
        renderText(
          "Please run the GOSH plot"
        )
      }
    })
    
    output$gosh_plot_excluded <- renderUI({
      if (CheckExists(gosh_excluded())) {
        renderPlot(
          plot(gosh_excluded())
        )
      } else {
        renderText(
          "Please run the GOSH plot"
        )
      }
    })
    
    output$gosh_plot_modified <- renderUI({
      if (CheckExists(gosh_modified())) {
        renderPlot(
          plot(gosh_modified())
        )
      } else {
        renderText(
          "Please run the GOSH plot"
        )
      }
    })
    
    return(
      list(
        gosh_original = reactive(gosh_original()),
        gosh_excluded = reactive(gosh_excluded()),
        gosh_modified = reactive(gosh_modified())
      )
    )
  })
}