# Widgets: each one is a standalone HTML/JavaScript file in widgets/.
#
#   widget("tutoring.html", data = d)
#
# In a knitted page this places the widget in the page. Run in RStudio (with the
# working directory set to the repo root, as it is when you run a chunk from a page),
# the same line opens the widget in the Viewer pane.
#
# `data` (optional) is a data frame or list from the page's own R code. It is
# written into the page as JSON, and the widget reads it from
# window.widgetData["<file name without .html>"], so the widget always shows the
# numbers the page computed.

widget <- function(file, data = NULL) {
  out <- htmltools::includeHTML(file.path("widgets", file))
  if (!is.null(data)) {
    key  <- tools::file_path_sans_ext(basename(file))
    json <- jsonlite::toJSON(data, dataframe = "rows", auto_unbox = TRUE, digits = NA)
    out  <- htmltools::tagList(
      htmltools::tags$script(htmltools::HTML(paste0(
        "window.widgetData = window.widgetData || {}; window.widgetData[\"", key, "\"] = ", json, ";"
      ))),
      out
    )
  }
  htmltools::browsable(out)
}
