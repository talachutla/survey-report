# HTML report builder (base R; no pandoc/rmarkdown required)

html_table <- function(df) {
  header <- paste0("<tr>", paste0("<th>", names(df), "</th>", collapse = ""), "</tr>")
  rows <- apply(df, 1, function(r) {
    paste0("<tr>", paste0("<td>", trimws(r), "</td>", collapse = ""), "</tr>")
  })
  paste0("<table>", header, paste(rows, collapse = ""), "</table>")
}

html_image <- function(path) {
  sprintf('<img src="%s" alt="%s">', basename(path), basename(path))
}

build_report <- function(title, sections, path, extra_css = "") {
  css <- "body{font-family:sans-serif;max-width:900px;margin:2em auto;padding:0 1em}
table{border-collapse:collapse;margin:1em 0}th,td{border:1px solid #ccc;padding:4px 10px;text-align:right}
th{background:#f0f0f0}img{max-width:100%;margin:1em 0}"
  css <- paste(css, extra_css)
  body <- vapply(names(sections), function(n) {
    paste0("<h2>", n, "</h2>\n", paste(sections[[n]], collapse = "\n"))
  }, character(1))
  html <- paste0("<!DOCTYPE html><html><head><meta charset='utf-8'><title>", title,
                 "</title><style>", css, "</style></head><body><h1>", title, "</h1>",
                 "<p><em>Generated ", format(Sys.time(), "%Y-%m-%d %H:%M"), "</em></p>",
                 paste(body, collapse = "\n"), "</body></html>")
  writeLines(html, path)
  invisible(path)
}
