library(bslib)
library(DT)
library(mathjaxr)
library(metafor)
library(shiny)



function(input, output, session) {

  data_original <- reactive(load_data_server(id = "load_data"))
  data_modified <- reactive(data_original())
  
  outcome_type <- reactive(
    if ("R.1" %in% names(data_original())) {
      return("binary")
    } else if ("Mean.1" %in% names(data_original())) {
      return("continuous")
    }
  )

  observe({
    if (outcome_type() == "binary")
      updateRadioButtons(
        inputId = "select_outcome_measure",
        choices = c("Odds ratio" = "OR", "Risk ratio" = "RR"),
        selected = "OR"
      )
    else if (outcome_type() == "continuous") {
      updateRadioButtons(
        inputId = "select_outcome_measure",
        choices = c("Mean difference" = "MD"),
        selected = "MD"
      )
    }
  })
  
  outcome_measure <- reactive(input$select_outcome_measure)
  
  #Effect sizes for the original data
  effect_sizes_original <- reactive(
    if (outcome_type() == "binary") {
      metafor::escalc(
        measure = outcome_measure(),
        ai = R.2,
        n1i = N.2,
        ci = R.1,
        n2i = N.1,
        data = data_original()
      )
    } else if (outcome_type() == "continuous") {
      metafor::escalc(
        measure = "MD",
        m1i = Mean.2,
        n1i = N.2,
        sd1i = SD.2,
        m2i = Mean.1,
        n2i = N.1,
        sd2i = SD.1,
        data = data_original()
      )
    }
  )

  #Exclude by name UI
  output$exclude_by_name <- renderUI(
    checkboxGroupInput(
      inputId = "exclude_by_name",
      label = " ",
      choices = data_original()$Study
    )
  )
  
  #Number of studies
  n_studies <- reactive(length(data_original()$Study))
  
  #Effect size UI
  output$effect_sizes <- renderUI(
    lapply(
      X = 1:n_studies(),
      FUN = function(study_index) {
       sliderInput(
         inputId = paste0("effect_size", study_index),
         label = data_original()$Study[study_index],
         min = input$effect_size_min,
         max = input$effect_size_max,
         value = effect_sizes_original()$yi[study_index],
         step = 0.1
       )
      }
    )
  )
  
  #Study variances UI
  output$variances <- renderUI(
    lapply(
      X = 1:n_studies(),
      FUN = function(study_index) {
        sliderInput(
          inputId = paste0("variance", study_index),
          label = data_original()$Study[study_index],
          min = 0.01,
          max = input$variance_max,
          value = effect_sizes_original()$vi[study_index],
          step = 0.01
        )
      }
    )
  )
  
  #Set starting maximum for the study variances based on the data
  observe({
    updateNumericInput(
      inputId = "variance_max",
      value = max(c(0.01, 2 * round(effect_sizes_original()$vi, digits = 2)))
    )
  })
  
  #Determine which rows should be dropped based on exclusions
  inclusions_row_index <- reactive({
    total_n <- data_original()$N.1 + data_original()$N.2
    
    include_by_name_condition <- !is.element(data_original()$Study, input$exclude_by_name)
    include_by_absolute_n_condition <- total_n >= input$exclude_by_absolute_n
    include_by_relative_n_condition <- total_n >= max(total_n) * input$exclude_by_relative_n / 100
    include_by_rob_condition <- !is.element(data_original()$rob, input$exclude_by_rob)
    
    include_condition <- include_by_name_condition
    if (is.element("absolute_n", input$selected_exclusion_type)) {
      include_condition <- include_condition & include_by_absolute_n_condition
    }
    if (is.element("relative_n", input$selected_exclusion_type)) {
      include_condition <- include_condition & include_by_relative_n_condition
    }
    if (is.element("rob", input$selected_exclusion_type)) {
      include_condition <- include_condition & include_by_rob_condition
    }
    
    return(include_condition)
  })
  
  #Excluded data
  data_excluded <- reactive(
    data_original()[inclusions_row_index(), ] 
  )
  
  #Excluded effect sizes
  effect_sizes_excluded <- reactive(
    effect_sizes_original()[inclusions_row_index(), ]
  )

  #Modified effect sizes
  #The inputs don't exist for a moment when the app opens, and error messages are returned. Stop this from happening by using DelayNull().
  effect_sizes_modified <- reactive({
    eff_sizes <- effect_sizes_original()
    for (study_index in 1:n_studies()) {
      eff_sizes$yi[study_index] <- DelayNull(
        input[[paste0("effect_size", study_index)]],
        effect_sizes_original()$yi[study_index]
      )
      eff_sizes$vi[study_index] <- DelayNull(
        input[[paste0("variance", study_index)]],
        effect_sizes_original()$vi[study_index]
      )
    }
    return(eff_sizes)
  })
  
  #Original random effects MA
  ma_random_original <- reactive(
    metafor::rma(
      measure = outcome_measure(),
      yi = yi,
      vi = vi,
      # method = "REML",
      method = "SJ",
      data = effect_sizes_original(),
    )
  )

  #Original fixed effects MA
  ma_fixed_original <- reactive(
    metafor::rma(
      measure = outcome_measure(),
      yi = yi,
      vi = vi,
      method = "EE",
      data = effect_sizes_original()
    )
  )

  #Excluded random effects MA
  ma_random_excluded <- reactive(
    metafor::rma(
      measure = outcome_measure(),
      yi = yi,
      vi = vi,
      # method = "REML",
      method = "SJ",
      data = effect_sizes_excluded()
    )
  )
  
  #Excluded fixed effects MA
  ma_fixed_excluded <- reactive(
    metafor::rma(
      measure = outcome_measure(),
      yi = yi,
      vi = vi,
      method = "EE",
      data = effect_sizes_excluded()
    )
  )
  
  #Modified random effects MA
  ma_random_modified <- reactive(
    metafor::rma(
      measure = outcome_measure(),
      yi = yi,
      vi = vi,
      # method = "REML",
      method = "SJ",
      data = effect_sizes_modified()
    )
  )
  
  #Modified fixed effects MA
  ma_fixed_modified <- reactive(
    metafor::rma(
      measure = outcome_measure(),
      yi = yi,
      vi = vi,
      method = "EE",
      data = effect_sizes_modified()
    )
  )
  
  ma_selected_original <- reactive(
    switch(
      input$effects_type,
      "random" = ma_random_original(),
      "fixed" = ma_fixed_original(),
      NULL
    )
  )
  
  ma_selected_excluded <- reactive(
    switch(
      input$effects_type,
      "random" = ma_random_excluded(),
      "fixed" = ma_fixed_excluded(),
      NULL
    )
  )
  
  ma_selected_modified <- reactive(
    switch(
      input$effects_type,
      "random" = ma_random_modified(),
      "fixed" = ma_fixed_modified(),
      NULL
    )
  )
  
  observe({
    if (is.element("absolute_n", input$selected_exclusion_type)) {
      shinyjs::enable("exclude_by_absolute_n")
    } else {
      shinyjs::disable("exclude_by_absolute_n")
    }
    if (is.element("relative_n", input$selected_exclusion_type)) {
      shinyjs::enable("exclude_by_relative_n")
    } else {
      shinyjs::disable("exclude_by_relative_n")
    }
    if (is.element("rob", input$selected_exclusion_type)) {
      shinyjs::enable("exclude_by_rob")
    } else {
      shinyjs::disable("exclude_by_rob")
    }
  })

  statistics_server(
    id = "statistics",
    outcome_measure = outcome_measure,
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )
  
  #x-axis limits, colour and weights selection are returned
  forest_plot_output <- forest_plot_server(
    id = "forest_plot",
    data_original = data_original,
    outcome_measure = outcome_measure,
    effect_sizes_original = effect_sizes_original,
    effect_sizes_excluded = effect_sizes_excluded,
    effect_sizes_modified = effect_sizes_modified,
    ma_fixed_original = ma_fixed_original,
    ma_fixed_excluded = ma_fixed_excluded,
    ma_fixed_modified = ma_fixed_modified,
    ma_random_original = ma_random_original,
    ma_random_excluded = ma_random_excluded,
    ma_random_modified = ma_random_modified
  )

  #x-axis limits and RoB information are returned
  cumulative_output <- cumulative_forest_plot_server(
    id = "cumulative_forest_plot",
    outcome_measure = outcome_measure,
    effects_type = reactive(input$effects_type),
    effect_sizes_original = effect_sizes_original,
    effect_sizes_excluded = effect_sizes_excluded,
    effect_sizes_modified = effect_sizes_modified,
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )
  
  #x-axis limits and centring are returned
  funnel_plot_output <- funnel_plot_server(
    id = "funnel_plot",
    effect_sizes_original = effect_sizes_original,
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )

  #x-axis and y-axis max are returned
  baujat_plot_axes <- baujat_plot_server(
    id = "baujat_plot",
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )

  #GOSH objects are returned
  gosh <- gosh_plot_server(
    id = "gosh_plot",
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )
  
  #x-axis limits are returned
  qq_plot_axes <- qq_plot_server(
    id = "qq_plot",
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )
  
  langan_plot_server(
    id = "langan_plot",
    effect_sizes_original = effect_sizes_original,
    effect_sizes_excluded = effect_sizes_excluded,
    effect_sizes_modified = effect_sizes_modified
  )
  
  #Axis limits and inclusion of CIs and PIs are returned
  labbe_plot_output <- labbe_plot_server(
    id = "labbe_plot",
    effects_type = reactive(input$effects_type),
    outcome_measure = outcome_measure,
    outcome_type = outcome_type,
    data_original = data_original,
    data_excluded = data_excluded,
    data_modified = data_modified
  )
  
  galbraith_plot_server(
    id = "galbraith_plot",
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )
  
  #Axis limits are returned
  cumulative_results_plot_axes <- cumulative_results_plot_server(
    id = "cumulative_results_plot",
    ma_selected_original = ma_selected_original,
    ma_selected_excluded = ma_selected_excluded,
    ma_selected_modified = ma_selected_modified
  )
  
  multiplots_server(
    id = "original_plots",
    data = data_original,
    outcome_measure = outcome_measure,
    effect_sizes_selected = effect_sizes_original,
    ma_random = ma_random_original,
    ma_fixed = ma_fixed_original,
    ma_selected = ma_selected_original,
    forest_plot_output = forest_plot_output,
    cumulative_output = cumulative_output,
    funnel_plot_output = funnel_plot_output,
    baujat_plot_axes = baujat_plot_axes,
    gosh = gosh$gosh_original,
    qq_plot_axes = qq_plot_axes,
    labbe_plot_output = labbe_plot_output,
    cumulative_results_plot_axes = cumulative_results_plot_axes,
    study_variance = study_variance_original
  )
  
  multiplots_server(
    id = "excluded_plots",
    data = data_excluded,
    outcome_measure = outcome_measure,
    effect_sizes_selected = effect_sizes_excluded,
    ma_random = ma_random_excluded,
    ma_fixed = ma_fixed_excluded,
    ma_selected = ma_selected_excluded,
    forest_plot_output = forest_plot_output,
    cumulative_output = cumulative_output,
    funnel_plot_output = funnel_plot_output,
    baujat_plot_axes = baujat_plot_axes,
    gosh = gosh$gosh_excluded,
    qq_plot_axes = qq_plot_axes,
    labbe_plot_output = labbe_plot_output,
    cumulative_results_plot_axes = cumulative_results_plot_axes,
    study_variance = study_variance_excluded
  )
  
  multiplots_server(
    id = "modified_plots",
    data = data_modified,
    outcome_measure = outcome_measure,
    effect_sizes_selected = effect_sizes_modified,
    ma_random = ma_random_modified,
    ma_fixed = ma_fixed_modified,
    ma_selected = ma_selected_modified,
    forest_plot_output = forest_plot_output,
    cumulative_output = cumulative_output,
    funnel_plot_output = funnel_plot_output,
    baujat_plot_axes = baujat_plot_axes,
    gosh = gosh$gosh_modified,
    qq_plot_axes = qq_plot_axes,
    labbe_plot_output = NULL,
    cumulative_results_plot_axes = cumulative_results_plot_axes,
    study_variance = study_variance_modified
  )

  heterogeneity_models_server(
    id = "heterogeneity_models",
    outcome_measure = outcome_measure,
    effect_sizes_original = effect_sizes_original,
    effect_sizes_excluded = effect_sizes_excluded,
    effect_sizes_modified = effect_sizes_modified,
    ma_fixed_original = ma_fixed_original,
    ma_fixed_excluded = ma_fixed_excluded,
    ma_fixed_modified = ma_fixed_modified,
    ma_random_original = ma_random_original,
    ma_random_excluded = ma_random_excluded,
    ma_random_modified = ma_random_modified
  )

  het_models_individual_server(
    id = "het_models_individual",
    outcome_measure = outcome_measure,
    inclusions_row_index = inclusions_row_index,
    effect_sizes_original = effect_sizes_original,
    effect_sizes_modified = effect_sizes_modified,
    ma_fixed_original = ma_fixed_original,
    ma_fixed_modified = ma_fixed_modified,
    ma_random_original = ma_random_original,
    ma_random_modified = ma_random_modified
  )
  
  #' Returns the first argument if it is not null, otherwise returns the second argument.
  #' This is the same as the purrr function %||%
  DelayNull <- function(a, b) {
    if (is.null(a)) {b} else {a}
  }
  
}
