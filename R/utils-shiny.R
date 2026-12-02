#' Shiny utilities
#'
#' The function `get_session()` wraps [shiny::getDefaultReactiveDomain()].
#'
#' @return Either `NULL` or a shiny session object.
#'
#' @export
get_session <- function() {
  shiny::getDefaultReactiveDomain()
}

# Evaluates `expr` inside the Shiny session `session`, so that `get_session()`
# finds the session there, or evaluates it as it is where `session` is `NULL`.
with_session <- function(session, expr) {

  if (is.null(session)) {
    return(expr)
  }

  shiny::withReactiveDomain(session, expr)
}
