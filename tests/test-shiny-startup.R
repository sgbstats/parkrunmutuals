source("parkrunmutuals/startup.R")

app <- shiny::shinyApp(
  shiny::fluidPage(shiny::h1("Test")),
  function(input, output, session) {}
)
stopifnot(!any(grepl("^shiny-javascript-", names(shiny::resourcePaths()))))
prepare_shiny_assets(app)
paths <- names(shiny::resourcePaths())
stopifnot(
  any(grepl("^jquery-", paths)),
  any(grepl("^shiny-javascript-", paths))
)
cat("Shiny startup asset test passed\n")
