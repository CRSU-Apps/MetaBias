bslib::page_fillable(

  shinyjs::useShinyjs(),

  withMathJax(),
    
  bslib::layout_columns(
    
    bslib::accordion(
      
      img(src = "MetaBias logo.png", width = "70%"),
      
      radioButtons(
        inputId = "effects_type",
        label = "Effects",
        choices = c("Random" = "random", "Fixed" = "fixed"),
        selected = "random"
      ),
      
      # uiOutput(outputId = "select_outcome_measure"),
      radioButtons(
        inputId = "select_outcome_measure",
        label = "Outcome measure",
        choices = c("Odds ratio" = "OR", "Risk ratio" = "RR")
      ),

      h4("Exclude", style = "color:#CD00CD"),
      
      bslib::accordion_panel(
        title = "Exclude by name",
        uiOutput(outputId = "exclude_by_name")
      ),
      
      bslib::accordion_panel(
        title = "Exclude by property",
        
        checkboxGroupInput(
          inputId = "selected_exclusion_type",
          label = "Select exclusion type(s)",
          choices = list(
            "Minimum sample size" = "absolute_n",
            "Relative sample size (%)" = "relative_n",
            "Risk of bias" = "rob"
          )
        ),
        
        bslib::layout_columns(
          numericInput(
            inputId = "exclude_by_absolute_n",
            label = "Minimum total sample size",
            value = 0,
            step = 1
          )
          
        ),
        
        bslib::layout_columns(
          sliderInput(
            inputId = "exclude_by_relative_n",
            label = "Relative total sample size (%)",
            min = 0,
            max = 100,
            value = 0,
            step = 1
          )
          
        ),
        
        bslib::layout_columns(
          checkboxGroupInput(
            inputId = "exclude_by_rob",
            label = "Risk of bias",
            choices = list("High" = 3, "Medium" = 2, "Low" = 1)
          )
          
        )
        
      ),
      
      br(),
      
      h4("Modify", style = "color:#8B6508"),
      
      bslib::accordion_panel(
        title = "Effect sizes",
        
        bslib::layout_columns(
          numericInput(
            inputId = "effect_size_min",
            label = "Min",
            value = -5,
            step = 0.1
          ),
          
          numericInput(
            inputId = "effect_size_max",
            label = "Max",
            value = 5,
            step = 0.1
          ),
          
          col_widths = c(5, 5)
        ),
        
        uiOutput(outputId = "effect_sizes")
      ),
      
      bslib::accordion_panel(
        title = "Variances",
        
        bslib::layout_columns(
          numericInput(
            inputId = "variance_max",
            label = "Max",
            value = 5,
            step = 0.01
          )
          
        ),
        
        uiOutput(outputId = "variances")
      ),
      
      open = FALSE
    ),

    bslib::navset_tab(
      
      home_page_ui(id = "home_page"),
      load_data_ui(id = "load_data"),
      statistics_ui(id = "statistics"),
      forest_plot_ui(id = "forest_plot"),
      cumulative_forest_plot_ui(id = "cumulative_forest_plot"),
      funnel_plot_ui(id = "funnel_plot"),
      baujat_plot_ui(id = "baujat_plot"),
      gosh_plot_ui(id = "gosh_plot"),
      qq_plot_ui(id = "qq_plot"),
      langan_plot_ui(id = "langan_plot"),
      labbe_plot_ui(id = "labbe_plot"),
      galbraith_plot_ui(id = "galbraith_plot"),
      cumulative_results_plot_ui(id = "cumulative_results_plot"),
      multiplots_ui(id = "original_plots", title = "All original plots"),
      multiplots_ui(id = "excluded_plots", title = p("All plots with", span("exclusions", style = "color:#CD00CD"))),
      multiplots_ui(id = "modified_plots", title = p("All", span("modified", style = "color:#8B6508"), "plots")),
      
      bslib::nav_panel(
      
        title = "Other models",
        
        bslib::navset_tab(
        
          model_descriptions_ui(id = "model_descriptions"),
          heterogeneity_models_ui(id = "heterogeneity_models"),
          het_models_individual_ui(id = "het_models_individual")
          
        )
      )
    ),
    
    col_widths = c(2, 10)
  )
)
    

                 
