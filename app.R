library(shiny)

ui <- fluidPage(
  tags$head(
    tags$meta(
      `http-equiv` = "refresh",
      content = "0; url=https://hansel-imanuel.shinyapps.io/UAS_EVD/"
    ),
    tags$script("window.location.replace('https://hansel-imanuel.shinyapps.io/UAS_EVD/');")
  ),
  p("Mengalihkan ke dashboard terbaru... ",
    a(href = "https://hansel-imanuel.shinyapps.io/UAS_EVD/", "klik di sini jika tidak otomatis."))
)

server <- function(input, output, session) {}

shinyApp(ui, server)
