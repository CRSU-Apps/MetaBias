#' Check if a reactive exists.
#' @param reactive A reactive.
#' 
#' @return TRUE or FALSE.
CheckExists <- function(reactive) {
  tryCatch({
    reactive
    TRUE
  },
  shiny.silent.error = function(e) {
    FALSE
  }
  )
}


#' Increase or decrease a number by 10%. Used to enlarge axes.
#' 
#' @param number The number to be changed.
#' @param min_max "min" or "max". If 'number' is the lower/upper limit of an axis then set to "min"/"max" respectively.
Enlarge <- function(number, min_max) {
  if ((number >= 0 && min_max == "max") || (number < 0 && min_max == "min")) {
    return(number * 1.1)
  } else {
    return(number * 0.9)
  }
}