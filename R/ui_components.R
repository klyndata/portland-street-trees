# HTML building blocks. Buttons carry data attributes that www/js/shell.js acts on:
#   data-action / data-target   runs a browser-side action, such as toggling a panel
#   data-input / data-value     sends an event to a Shiny input
#   data-double-input           the input a double-click sends the same value to

action_attrs <- function(action, target) list(`data-action` = action, `data-target` = target)
input_attrs <- function(input_id, value = "") list(`data-input` = input_id, `data-value` = value)

icon_button <- function(icon, title, attrs, class = NULL) {
  tags$button(
    type = "button", class = paste(c("tool", class), collapse = " "),
    title = title, `aria-label` = title, !!!attrs, bsicons::bs_icon(icon)
  )
}

text_button <- function(label, attrs, class = NULL) {
  tags$button(type = "button", class = class, !!!attrs, label)
}

menu <- function(label, ...) {
  tags$details(class = "menu", tags$summary(label), div(class = "menu-items", ...))
}

note <- function(...) p(class = "note", ...)

legend_list <- function(colors, labels, counts = NULL, swatch = c("dot", "box")) {
  swatch <- match.arg(swatch)
  rows <- lapply(seq_along(colors), function(i) {
    tags$li(
      span(class = swatch, style = paste0("background:", colors[i])),
      span(labels[i]),
      if (!is.null(counts)) span(class = "num", fmt(counts[i]))
    )
  })
  tags$ul(class = "legend", rows)
}

# Two-column table from a named list.
facts_table <- function(facts) {
  rows <- Map(function(name, value) tags$tr(tags$th(scope = "row", name), tags$td(value)),
    names(facts), facts,
    USE.NAMES = FALSE
  )
  tags$table(class = "facts", tags$tbody(rows))
}

css_percent <- function(property, value, max) {
  sprintf("%s:%.2f%%", property, 100 * value / max)
}

# Horizontal bars. `reference` adds a tick per bar with the citywide percentage; `input_id`
# makes the labels buttons that send themselves to that input, except "Unknown".
bar_table <- function(labels, values, text, reference = NULL, title = NULL, input_id = NULL) {
  max_value <- max(values, reference, 1e-9, na.rm = TRUE)
  rows <- lapply(seq_along(values), function(i) {
    tooltip <- tick <- NULL
    if (!is.null(reference)) {
      tooltip <- sprintf("%s: %s (Portland %s)", labels[i], text[i], fmt_percent(reference[i]))
      tick <- div(class = "tick", style = css_percent("left", reference[i], max_value))
    }
    label <- if (is.null(input_id) || labels[i] == "Unknown") {
      labels[i]
    } else {
      text_button(labels[i], input_attrs(input_id, labels[i]), class = "link")
    }
    tags$tr(
      title = tooltip,
      tags$th(scope = "row", label),
      tags$td(div(
        class = "track",
        div(class = "bar", style = css_percent("width", values[i], max_value)), tick
      )),
      tags$td(class = "value", text[i])
    )
  })
  tags$table(
    class = "bars", if (!is.null(title)) tags$caption(title), tags$tbody(rows)
  )
}
