#' UI for the Langan plot module.
#' 
#' @param id Module ID.
langan_plot_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Langan plot",
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Original Langan plot (fixed effect only)"),
        plotOutput(ns("langan_plot_original"))
      ),
      
      bslib::card(
        bslib::card_header(p("Langan plot with ", p("exclusions", style = "color:#CD00CD"), "(fixed effect only)")),
        plotOutput(ns("langan_plot_excluded"))
      ),
      
      img(src = "Langan legend.png", width = "50%"),

      bslib::card(
        bslib::card_header(p(p("Modified", style = "color:#8B6508"), "Langan plot (fixed effect only)")),
        plotOutput(ns("langan_plot_modified"))
      ),
    
      col_widths = c(6, 6, 6, 6)
    )
  )
}




#' Server for the Langan plot module.
#' 
#' @param id Module ID.
#' @param effect_sizes_original Original effect sizes.
#' @param effect_sizes_excluded excluded effect sizes.
#' @param effect_sizes_modified Modified effect sizes.
langan_plot_server <- function(
    id,
    effect_sizes_original,
    effect_sizes_excluded,
    effect_sizes_modified
) {
  
  moduleServer(id, function(input, output, session) {
    
    output$langan_plot_original <- renderPlot(
      LanganPlot(
        SS = effect_sizes_original()$yi,
        seSS = sqrt(effect_sizes_original()$vi),
        method = "fixed", #Random not used as it takes too long to run
        sig.level = 0.05,
        contour = TRUE,
        isquared = NULL,
        tausquared = NULL,
        contour.points = 200,
        summ = TRUE,
        summ.pos = 0,
        pred.interval = FALSE,
        plot.zero = FALSE,
        plot.summ = TRUE,
        ylim = NULL,
        xlim = NULL,
        legend = FALSE,
        expxticks = NULL,
        xticks  = NULL,
        yticks = NULL,
        zero = 0,
        xlab = NULL,
        ylab = NULL,
        rand.load = 10,
        xpoints = NULL,
        ypoints = NULL,
        points = TRUE
      )
    )
    
    output$langan_plot_excluded <- renderPlot(
      LanganPlot(
        SS = effect_sizes_excluded()$yi,
        seSS = sqrt(effect_sizes_excluded()$vi),
        method = "fixed",
        sig.level = 0.05,
        contour = TRUE,
        isquared = NULL,
        tausquared = NULL,
        contour.points = 200,
        summ = TRUE,
        summ.pos = 0,
        pred.interval = FALSE,
        plot.zero = FALSE,
        plot.summ = TRUE,
        ylim = NULL,
        xlim = NULL,
        legend = FALSE,
        expxticks = NULL,
        xticks  = NULL,
        yticks = NULL,
        zero = 0,
        xlab = NULL,
        ylab = NULL,
        rand.load = 10,
        xpoints = NULL,
        ypoints = NULL,
        points = TRUE
      )
    )
    
    output$langan_plot_modified <- renderPlot(
      LanganPlot(
        SS = effect_sizes_modified()$yi,
        seSS = sqrt(effect_sizes_modified()$vi),
        method = "fixed",
        sig.level = 0.05,
        contour = TRUE,
        isquared = NULL,
        tausquared = NULL,
        contour.points = 200,
        summ = TRUE,
        summ.pos = 0,
        pred.interval = FALSE,
        plot.zero = FALSE,
        plot.summ = TRUE,
        ylim = NULL,
        xlim = NULL,
        legend = FALSE,
        expxticks = NULL,
        xticks  = NULL,
        yticks = NULL,
        zero = 0,
        xlab = NULL,
        ylab = NULL,
        rand.load = 10,
        xpoints = NULL,
        ypoints = NULL,
        points = TRUE
      )
    )
    
  })
}