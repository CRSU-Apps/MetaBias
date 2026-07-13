#' UI for the load data module.
#' 
#' @param id Module ID.
load_data_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Load data",
    
    br(),
    
    h3("Load data"),
    
    p("The example dataset shown below is loaded by default. It comes from a Cochrane systematic review on the effect of pre-operative statins on adverse events following cardiac surgery. The outcome is the occurence of atrial fibrillation. The studies come from two iterations of the review, one from 2015 and the other from 2024. Studies that had high risk of bias (rob = 3) were included in the 2015 review but dropped from the 2024 version."),
    
    p("2015 version: ", a("https://www.cochranelibrary.com/cdsr/doi/10.1002/14651858.CD008493.pub3/full", href = "https://www.cochranelibrary.com/cdsr/doi/10.1002/14651858.CD008493.pub3/full", target = "_blank")),
    
    p("2024 version: ", a("https://www.cochranelibrary.com/cdsr/doi/10.1002/14651858.CD008493.pub5/full", href = "https://www.cochranelibrary.com/cdsr/doi/10.1002/14651858.CD008493.pub5/full", target = "_blank")),
    
    p("To upload your own dataset, use the button below. It must be a CSV file containing the columns 'Study', 'R.1', 'N.1', 'R.2', and 'N.2' for a binary outcome, with the two R variables replaced with 'Mean.1', 'SD.1', 'Mean.2', and 'SD.2' for a continuous outcome. An optional variable 'rob' is allowed, which may take only the values 1, 2, or 3 corresponding to low, medium, and high risk of bias respectively."),
    
    fileInput(
      inputId = ns("load_data"),
      label = "Load data"
    ),
      
    DT::DTOutput(ns("loaded_data"))
    
  )
}




#' Server for the load data module.
#' 
#' @param id Module ID.
load_data_server <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    #Loaded data, or default data when no data have been loaded
    loaded_data <- reactive(
      if (is.null(input$load_data$datapath)) {
        return(read.csv("antunes_combined.csv"))
      } else {
        return(read.csv(input$load_data$datapath))
      }
    )
    
    output$loaded_data <- DT::renderDT(loaded_data())
    
    return(loaded_data())
    
  })
}