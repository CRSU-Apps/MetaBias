#' UI for the multiple plots module.
#' 
#' @param id Module ID.
#' @param title The title of the tab.
#' @param prefix Prefix for the card title of all the plots.
multiplots_ui <- function(id, title) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = title,
    
    bslib::layout_columns(
      
      bslib::card(
        bslib::card_header("Forest plot"),
        plotOutput(ns("forest_plot"))
      ),
      
      bslib::card(
        bslib::card_header("Cumulative forest plot"),
        plotOutput(ns("cumulative_plot"))
      ),
      
      bslib::card(
        bslib::card_header("Funnel plot"),
        plotOutput(ns("funnel_plot"))
      ),
      
      bslib::card(
        bslib::card_header("Baujat plot"),
        plotOutput(ns("baujat_plot"))
      ),
        
      bslib::card(
        bslib::card_header("GOSH plot"),
        uiOutput(ns("gosh_plot"))
      ),
      
      bslib::card(
        bslib::card_header("QQ plot"),
        plotOutput(ns("qq_plot"))
      ),
      
      bslib::card(
        bslib::card_header("Langan plot"),
        plotOutput(ns("langan_plot"))
      ),
      
      bslib::card(
        bslib::card_header("l'Abbe plot"),
        uiOutput(ns("labbe_plot"))
      ),
      
      bslib::card(
        bslib::card_header("Galbraith plot"),
        plotOutput(ns("galbraith_plot"))
      ),
      
      bslib::card(
        bslib::card_header("Cumulative results plot"),
        uiOutput(ns("cumulative_results_plot"))
      ),
      
      col_widths = rep(6, times = 9),
      row_heights = rep(1, times = 5),
      # max_height = "800px"
    )
  )
}




#' Server for the multiple plots module.
#' 
#' @param id Module ID.
#' @param data Original or modified dataset with studies excluded.
#' @param outcome_measure "OR" or "RR" (binary), or "MD" (continuous).
#' @param effect_sizes_selected Effect sizes from the original, excluded or modified data.
#' @param ma_random Random effects NMA results from the original, excluded or modified data.
#' @param ma_fixed Fixed effects NMA results from the original, excluded or modified data.
#' @param ma_selected Random or fixed effects NMA results from the original, excluded or modified data.
#' @param forest_plot_output List containing x-axis values, colour, and weights for the forest plot: "x_min", "x_max", and "colour".
#' @param cumulative_output List containing x-axis values, colour, and RoB ordering for the cumulative forest plot: "x_min", "x_max", "colour" and "order_by_rob". "colour" is the name of the RoB column in 'effect_sizes_selected', or NULL. "order_by_rob" is "none" for no ordering by RoB, "high" to order with high at the top, "low" to order with low at the top.
#' @param funnel_plot_output List containing x-axis values and centring for the funnel plot: "x_min", "x_max", and "centre". "centre" takes the value 1 for centring at the treatment effect and 0 for centring at zero.
#' @param baujat_plot_axes List containing x- and y-axis values for the Baujat plot: "x_max" and "y_max".
#' @param gosh GOSH object.
#' @param qq_plot_axes List containing x- and y-axis values for the QQ plot: "axes_min" and "axes_max".
#' @param labbe_plot_output l'Abbe plot axes and CI & PI inclusion. Set to NULL to not draw a l'Abbe plot.
#' @param cumulative_results_plot_axes Cumulative results plot axes.
#' @param study_variance Vector of labels for the studies for the original or modified data, containing study name, variance, random effects weight and fixed effect weight.
multiplots_server <- function(
    id,
    data,
    outcome_measure,
    effect_sizes_selected,
    ma_random,
    ma_fixed,
    ma_selected,
    forest_plot_output,
    cumulative_output,
    funnel_plot_output,
    baujat_plot_axes,
    gosh,
    qq_plot_axes,
    labbe_plot_output,
    cumulative_results_plot_axes,
    study_variance
    ) {
  
  moduleServer(id, function(input, output, session) {
    
    transformation <- reactive(
      switch(
        outcome_measure(),
        "OR" = exp,
        "RR" = exp,
        "MD" = NULL
      )
    )
    
    rob <- reactive(if (forest_plot_output$colour()) {"rob"} else {NULL})
    
    weights <- reactive(
      if (forest_plot_output$weights()) {
        list(
          #Using weights() doesn't work because it can't select the appropriate weights function with a reactive
          "FE weight" = metafor::weights.rma.uni(ma_fixed()),
          "RE weight" = metafor::weights.rma.uni(ma_random())
        )
      } else {
        NULL
      }
    )
    
    output$forest_plot <- renderPlot({
      ForestPlot(
        effect_sizes = effect_sizes_selected(),
        outcome_measure = outcome_measure(),
        cumulative = "none",
        rob = rob(),
        x_limits = c(lower = forest_plot_output$x_min(), upper = forest_plot_output$x_max()),
        weights = weights()
      )
    })
    
    cumulative_effect_sizes <- reactive(
      CumulativeEffectSizes(
        effect_sizes = effect_sizes_selected(),
        outcome_measure = outcome_measure(),
        cumulative = effects_type(),
        order_by_rob = cumulative_output$order_by_rob()
      )
    )
    
    output$cumulative_plot <- renderPlot({
      ForestPlot(
        effect_sizes = cumulative_effect_sizes(),
        outcome_measure = outcome_measure(),
        cumulative = effects_type(),
        rob = cumulative_output$colour(),
        x_limits = c(lower = cumulative_output$x_min(), upper = cumulative_output$x_max())
      )
    })
    
    output$funnel_plot <- renderPlot({
      if (funnel_plot_output$centre() == 1) {
        metafor::funnel(
          x = ma_selected(),
          xlim = c(funnel_plot_output$x_min(), funnel_plot_output$x_max())
        )
      } else if (funnel_plot_output$centre() == 0) {
        metafor::funnel(
          x = ma_selected(),
          xlim = c(funnel_plot_output$x_min(), funnel_plot_output$x_max()),
          refline = 0
        )
      }
    })
    
    output$baujat_plot <- renderPlot({
      metafor::baujat(
        x = ma_selected(),
        xlim = c(0, baujat_plot_axes$x_max()),
        ylim = c(0, baujat_plot_axes$y_max())
      )
    })
    
    output$gosh_plot <- renderUI({
      if (CheckExists(gosh())) {
        renderPlot(
          plot(gosh())
        )
      } else {
        renderText(
          "Please run the GOSH plot on the 'GOSH plot' tab. Be aware that if there are more than 10 studies in a random effects model can take a very long time! The fixed effect model runs much faster but will also become slow when the number of studies approaches 20."
        )
      }
    })
    
    effects_type <- reactive(
      switch(
        ma_selected()$method,
        "SJ" = "random",
        "EE" = "fixed"
      )
    )
    
    qq_title <- reactive(
      switch(
        effects_type(),
        "random" = "Random effects",
        "fixed" = "Fixed effects"
      )
    )
    
    output$qq_plot <- renderPlot({
      qqnorm(
        ma_selected(),
        main = qq_title(),
        xlim = c(qq_plot_axes$axes_min(), qq_plot_axes$axes_max()),
        ylim = c(qq_plot_axes$axes_min(), qq_plot_axes$axes_max())
      )
    })
    
    output$langan_plot <- renderPlot({
      LanganPlot(
        SS = effect_sizes_selected()$yi,
        seSS = sqrt(effect_sizes_selected()$vi),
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
    })

    ma_selected_arm_level <- reactive(
      if (is.element(outcome_measure(), c("OR", "RR"))) {
        metafor::rma(
          measure = outcome_measure(),
          ai = R.2,
          n1i = N.2,
          ci = R.1,
          n2i = N.1,
          method = ma_selected()$method,
          data = data()
        )
      } else if (outcome_measure() == "MD") {
        #Enter dummy data for continuous, to avoid an error message
        metafor::rma(
          measure = "RR",
          ai = Mean.2,
          n1i = N.2,
          ci = Mean.1,
          n2i = N.1,
          method = ma_selected()$method,
          data = data()
        )
      }
    )
    
    output$labbe_plot <- renderUI({
      if (is.null(labbe_plot_output)) {
        renderText(
          "There is no modified l'Abbe plot, because the plot shows arm-level data, which cannot be modified in this app."
        )
      } else {
        if (is.element(outcome_measure(), c("OR", "RR"))) {
          renderPlot(
            metafor::labbe(
              x = ma_selected_arm_level(),
              lim = c(labbe_plot_output$axes_min(), labbe_plot_output$axes_max()),
              ci = labbe_plot_output$ci(),
              pi = labbe_plot_output$pi() && effects_type() == "random",
              legend = TRUE
            )
          )
        } else if (outcome_measure() == "MD") {
          renderText("l'Abbe plot not currently implemented for continuous outcomes.") 
        }
      }
    })
    
    output$galbraith_plot <- renderPlot({
      metafor::radial(ma_selected())
    })
    
    output$cumulative_results_plot <- renderUI({
      if (ma_selected()$method == "SJ") {
        renderPlot({
          plot(
            metafor::cumul(x = ma_selected()),
            xlim = c(cumulative_results_plot_axes$x_min(), cumulative_results_plot_axes$x_max()),
            ylim = c(0, cumulative_results_plot_axes$y_max())
          )
        })
      } else {
        renderText("The cumulative results plot is only for random effects models.")
      }
    })
  })
}