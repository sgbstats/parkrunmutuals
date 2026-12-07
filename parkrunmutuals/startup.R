prepare_shiny_assets <- function(app) {
  response <- app$httpHandler(list(
    REQUEST_METHOD = "GET",
    PATH_INFO = "/",
    QUERY_STRING = ""
  ))
  if (is.null(response) || response$status != 200L) {
    stop("Failed to initialize Shiny asset paths", call. = FALSE)
  }
  invisible(app)
}
