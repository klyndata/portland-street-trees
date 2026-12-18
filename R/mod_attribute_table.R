# Attribute table dock, and the CSV export of the same rows.

mod_attribute_table_ui <- function(id) DT::DTOutput(NS(id, "table"))

mod_attribute_table_count <- function(id) textOutput(NS(id, "count"), inline = TRUE)

mod_attribute_table_export <- function(id, label) downloadLink(NS(id, "csv"), label)

mod_attribute_table_server <- function(id, db, state, scope) {
  moduleServer(id, function(input, output, session) {
    output$count <- renderText(sprintf("(%s street trees)", fmt(length(scope()))))

    output$table <- DT::renderDT(DT::datatable(
      db$trees[scope(), TABLE_COLUMNS],
      colnames = names(TABLE_COLUMNS), rownames = FALSE, selection = "single",
      class = "compact stripe",
      options = list(
        pageLength = 50, dom = "ftip", scrollX = TRUE, scrollY = "150px", deferRender = TRUE
      )
    ), server = TRUE)

    observeEvent(input$table_rows_selected, {
      tree <- scope()[input$table_rows_selected]
      identify_item(state, "tree", tree)
      state$camera$send(list(tree = tree))
    })

    output$csv <- downloadHandler("street_trees.csv", function(file) {
      rows <- db$trees[scope(), c(unname(TABLE_COLUMNS), "lng", "lat", "hood")]
      rows$neighborhood <- db$hoods$name[rows$hood]
      rows$hood <- NULL
      utils::write.csv(rows, file, row.names = FALSE, na = "")
    })
  })
}
