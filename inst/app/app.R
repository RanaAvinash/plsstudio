library(shiny)
ui <- bslib::page_fillable(
  title = "pathlab",
  bslib::card(bslib::card_header("pathlab"),
              p("The analysis engine is in place. The interface arrives in step 2."))
)
server <- function(input, output, session) {}
shinyApp(ui, server)
