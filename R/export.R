# Author: Golapri Rose
# File: export.R
# Description: Helpers for saving plots and tables, and for writing a table
#   as HTML in the report. export_plot_png() comes from my
#   substack-visualizations repository.

# Save ggplot to PNG with consistent DPI/background.
export_plot_png <- function(p, path, width, height, dpi = 300) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(filename = path, plot = p, width = width, height = height,
                  dpi = dpi, bg = "white")
  invisible(path)
}

# Save a table to CSV so the numbers can be read without running R.
export_table_csv <- function(table, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(table, path, row.names = FALSE, na = "",
                   fileEncoding = "UTF-8")
  invisible(path)
}

# Write a data frame as an HTML table with a caption, optional row groups
# and footnotes. Row groups come from `group_col`: each new value starts a
# group with its own header row.
#
# Args:
#   table: data.frame of display text
#   caption: table title
#   group_col: optional name of the column that holds the row groups
#   footnotes: character vector, one footnote per element
#   id: HTML id of the table, for links
#   class: extra CSS classes, for example "plain" for a table without
#     indented row labels
#   label_first_column: show the name of the first column in the header?
#
# Returns: character string of HTML, marked for knitr to print as is
write_html_table <- function(table, caption, group_col = NULL,
                             footnotes = character(), id = NULL,
                             class = NULL, label_first_column = FALSE) {
  escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  groups <- if (is.null(group_col)) NULL else table[[group_col]]
  body <- table[, setdiff(names(table), group_col), drop = FALSE]
  n_cols <- ncol(body)
  first <- if (label_first_column) escape(names(body)[1]) else ""
  header <- paste0(
    "<th scope=\"col\">", c(first, escape(names(body)[-1])), "</th>",
    collapse = ""
  )
  rows <- character()
  for (i in seq_len(nrow(body))) {
    if (!is.null(groups) && (i == 1L || groups[i] != groups[i - 1L])) {
      rows <- c(rows, paste0(
        "<tr class=\"group\"><th scope=\"rowgroup\" colspan=\"", n_cols,
        "\">", escape(groups[i]), "</th></tr>"
      ))
    }
    cells <- escape(as.character(unlist(body[i, ])))
    rows <- c(rows, paste0(
      "<tr><th scope=\"row\">", cells[1], "</th>",
      paste0("<td>", cells[-1], "</td>", collapse = ""), "</tr>"
    ))
  }
  # The title and the notes sit outside the scrolling area, so on a narrow
  # screen they wrap while only the grid scrolls sideways.
  if (is.null(id)) {
    id <- paste0("table-", as.integer(stats::runif(1, 1e5, 1e6)))
  }
  title_id <- paste0(id, "-title")
  notes <- if (length(footnotes) > 0L) {
    paste0("<div class=\"table-notes\">",
           paste0("<p>", footnotes, "</p>", collapse = ""), "</div>")
  }
  html <- paste0(
    "<div class=\"table-block\">",
    "<div class=\"table-title\" id=\"", title_id, "\">", caption, "</div>",
    "<div class=\"table-wrap\" role=\"region\" tabindex=\"0\"",
    " aria-labelledby=\"", title_id, "\">",
    # Quarto would otherwise renumber the caption and restyle the table.
    "<table data-quarto-disable-processing=\"true\"",
    " class=\"", paste(c("tlf", class), collapse = " "), "\"",
    " id=\"", id, "\" aria-labelledby=\"", title_id, "\">",
    "<thead><tr>", header, "</tr></thead>",
    "<tbody>", paste(rows, collapse = "\n"), "</tbody>",
    "</table></div>", notes, "</div>"
  )
  knitr::asis_output(html)
}
