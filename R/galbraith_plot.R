#' UI for the Galbraith plot module.
#' 
#' @param id Module ID.
galbraith_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Galbraith plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original Galbraith plot"),
        plotOutput(ns("galbraith_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Galbraith plot with ", p("exclusions", style = "color:#CD00CD"))),
        plotOutput(ns("galbraith_plot_excluded"))
      ),
      
      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "Galbraith plot")),
        plotOutput(ns("galbraith_plot_modified"))
      ),
      
      col_widths = c(6, 6, -6, 6)
    )
  )
}




#' Server for the Galbraith plot module.
#' 
#' @param id Module ID.
#' @param ma_selected_original Random or fixed effects NMA results from the original data.
#' @param ma_selected_excluded Random or fixed effects NMA results from the excluded data.
#' @param ma_selected_modified Random or fixed effects NMA results from the modified data.
galbraith_plot_server <- function(
    id,
    ma_selected_original,
    ma_selected_excluded,
    ma_selected_modified
) {
  
  moduleServer(id, function(input, output, session) {

    output$galbraith_plot_original<- renderPlot({
      metafor::radial(ma_selected_original())
    })
  
    output$galbraith_plot_excluded <- renderPlot({
      metafor::radial(ma_selected_excluded())
    })
    
    output$galbraith_plot_modified <- renderPlot({
      metafor::radial(ma_selected_modified())
    })
    
  })
}