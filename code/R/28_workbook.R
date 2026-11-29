# Step 28. The companion workbook: every table behind an exhibit (outputs/tables/*.csv) in one workbook, one sheet for each table, with an index sheet.
# Reads outputs/tables/*.csv; writes outputs/HF_JKN_tables.xlsx.
write_workbook <- function() {
  files <- list.files(TBL, "\\.csv$", full.names = TRUE)
  names_ <- sub("\\.csv$", "", basename(files))
  sheets <- lapply(files, function(f) tryCatch(read.csv(f, check.names = FALSE), error = function(e) data.frame()))
  names(sheets) <- make.unique(substr(names_, 1, 27), sep = "_")
  sheets <- c(list(INDEX = data.frame(Sheet = names(sheets), CompanionCSV = basename(files))), sheets)
  writexl::write_xlsx(sheets, file.path(OUT_DIR, "HF_JKN_tables.xlsx"))
  invisible(normalizePath(OUT_DIR))
}
