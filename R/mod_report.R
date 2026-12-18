# Print layout: preview and export of the report. It ignores the filter; only the styling
# comes from the rest of the app.

mod_report_ui <- function(id) {
  ns <- NS(id)
  div(
    class = "layout-body",
    div(class = "paper-area", div(
      class = "paper", plotOutput(ns("preview"), width = "100%", height = "100%")
    )),
    div(
      class = "layout-side",
      radioButtons(ns("page"), "Page", REPORT_PAGES),
      textInput(ns("title"), "Title of page 1", "Where Portland Needs Trees Most"),
      note(
        "The maps use the colors and classes set under Map style. The report describes the",
        "neighborhood chosen in the toolbar and covers every tree, whatever the filter."
      ),
      downloadButton(
        ns("pdf"), sprintf("Export PDF (%d pages)", length(REPORT_PAGES)),
        class = "btn-primary btn-sm"
      ),
      downloadButton(ns("png"), "Export this page as PNG", class = "btn-sm")
    )
  )
}

mod_report_server <- function(id, db, state, style) {
  moduleServer(id, function(input, output, session) {
    page <- reactive(as.integer(input$page))
    hood <- reactive(state$hood() %||% db$most_in_need)
    options <- reactive(list(
      hood = hood(), title = trimws(input$title),
      shading = style$shading(), tree_style = style$tree_style()
    ))
    settled_options <- debounce(options, 400) # don't redraw on every keystroke

    output$preview <- renderPlot(
      draw_report_page(page(), db, settled_options()),
      width = 1100, height = 850, res = 96
    )
    output$pdf <- downloadHandler(
      function() sprintf("trees_%s.pdf", file_slug(db$hoods$name[hood()])),
      function(file) write_report_pdf(file, db, options())
    )
    output$png <- downloadHandler(
      function() sprintf("trees_%s_%d.png", file_slug(db$hoods$name[hood()]), page()),
      function(file) write_report_png(file, page(), db, options())
    )
  })
}
