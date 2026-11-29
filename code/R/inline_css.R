# Post-render step (run by Quarto after every render, see _quarto.yml). It changes no text, figure, table or number.
# Quarto's embed-resources writes the theme as <link href="data:text/css,...">, which the content security policy of the Research
# Hub embed blocks; each such link is rewritten as an inline <style> block with the same CSS (the same rule as the house checker,
# check_report_html.py --fix, written in R so the folder needs nothing outside itself).
files <- strsplit(Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES", "HF_JKN_Analysis.html"), "\n", fixed = TRUE)[[1]]
files <- files[grepl("\\.html$", files) & file.exists(files)]
decode <- function(payload) {
  if (grepl(";base64,", payload, fixed = TRUE)) {
    rawToChar(jsonlite::base64_dec(sub("^.*?;base64,", "", payload)))
  } else if (grepl(",", payload, fixed = TRUE)) {
    utils::URLdecode(sub("^[^,]*,", "", payload))
  } else NA_character_
}
for (f in files) {
  html <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  pat <- '<link\\b[^>]*?href="data:text/css([^"]*)"[^>]*?>'
  m <- gregexpr(pat, html, perl = TRUE, ignore.case = TRUE)[[1]]
  if (m[1] == -1) next
  links <- regmatches(html, list(m))[[1]]
  out <- vapply(links, function(l) {
    payload <- sub('^.*?href="data:text/css([^"]*)".*$', "\\1", l, perl = TRUE)
    css <- decode(payload)
    if (is.na(css)) l else paste0("<style>\n", css, "\n</style>")
  }, "")
  regmatches(html, list(m)) <- list(unname(out))
  writeLines(html, f, sep = "", useBytes = TRUE)
  message("inline_css: ", length(links), " stylesheet link(s) inlined in ", f)
}
