#' UI for the home page module.
#' 
#' @param id Module ID.
home_page_ui <- function(id) {
  
  ns <- NS(id)
  
  bslib::nav_panel(
    
    title = "Home page",
    
    br(),
    
    h1("Home page"),
    
    br(),
    
    h3("Overview"),
    
    p("This app facilitates exploration of the effects of biased studies on pairwise meta-analyses. A number of plots that display the results and/or identify influential or poorly fitting studies are presented. The funnel, Baujat, GOSH, and QQ-plots are from the R package", em("metafor."), "A description of them can be found here:", a("https://www.metafor-project.org/doku.php/plots", href = "https://www.metafor-project.org/doku.php/plots", target = "_blank"), ". The Langan plot is described here ", a("https://pubmed.ncbi.nlm.nih.gov/22342263/", href = "https://pubmed.ncbi.nlm.nih.gov/22342263/"), (".")),
    
    p("Most of the tabs contain three copies of a plot or other output. One is created from the original dataset. The other two are from versions of the dataset that can be changed interactively by the user, using the panel on the left. In the ''Modified'' plots, the effect sizes and their variances can be modified individually. In the ''plots with exclusions'', studies can be removed directly (''exclude by name'') or via a condition (''exclude by property'') set by the user. The conditions that are currently available are (1) total sample size smaller than a given value; (2) total sample size smaller than a given percentage of the total sample size of the largest study; (3) risk of bias; (4) any combination of these."),
    
    p("The final tab, ''Other models'', allow several alternative models to the standard fixed and random effects models to be fit to the original and altered datasets. These are described within the subtab ''Model descriptions''."),
    
    br(),
    
    h3("Authors"),
    
    p("Tom Morris (tm428@leicester.ac.uk)"),
    
    br(),
    
    h3("Contact"),
    
    p("apps@crsu.org.uk"),
    
    br(),
    
    h3("Funding"),
    
    p("This project is funded by the National Institute for Health and Care Research (NIHR) under its Research for Patient Benefit (RfPB) Programme (Grant Reference Number NIHR206879). The views expressed are those of the author(s) and not necessarily those of the NIHR or the Department of Health and Social Care."),
    
    img(src = "NIHR_Acknowledgement_Funded by_Logo_RGB.png", width = "80%"),
    
    br(),
    
    h3("R packages used"),
    
    p("bslib, DT, mathjaxr, metafor, shiny")
    
  )
}

