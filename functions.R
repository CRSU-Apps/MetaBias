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