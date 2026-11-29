# Step 25. Helpers for the text of the paper: number formatting, the single register of every number quoted in the prose (N), the table helper and the
# run information printed under the title. Reads nothing; writes outputs/_numbers.csv at the end of the render (write_numbers()).

N <- structure(new.env(), class = "numreg")         # every number quoted in the text, by key
# reading a key that is not registered yet stops the render (an inline number must never print as empty)
`$.numreg` <- function(x, name) {
  if (!exists(name, envir = x, inherits = FALSE)) stop("number not registered before use: ", name, call. = FALSE)
  get(name, envir = x, inherits = FALSE)
}
num <- function(key, value, text) { assign(key, list(value = value, text = text), envir = N); text }
# number formatting: fixed decimals with a thousands separator, no negative zero
fx <- function(x, d = 1) {
  s <- formatC(x, format = "f", digits = d, big.mark = ","); sub("^-(0\\.?0*)$", "\\1", s)
}
pcx <- function(x, d = 1) paste0(fx(x, d), "%")            # x already in per cent
bilx <- function(x, d = 1) paste0("IDR ", fx(x, d), " billion")
rpx <- function(x) paste0("Rp", fx(x, 0))

# a table for the paper (text tables): knitr pipe table with right-aligned numeric columns
tab <- function(x, align = NULL, ...) {
  x <- as.data.frame(x, check.names = FALSE)
  if (is.null(align)) align <- ifelse(vapply(x, is.numeric, logical(1)), "r", "l")
  knitr::kable(x, format = "pipe", align = align, ...)
}

# write the register of numbers (called in the last chunk): outputs/_numbers.csv
write_numbers <- function() {
  k <- sort(ls(N))
  d <- data.frame(number = k, value = vapply(k, function(i) { v <- get(i, envir = N)$value; paste(if (is.numeric(v)) format(v, digits = 10) else as.character(v), collapse = ";") }, ""),
                  text = vapply(k, function(i) paste(get(i, envir = N)$text, collapse = ";"), ""))
  utils::write.csv(d, file.path(OUT_DIR, "_numbers.csv"), row.names = FALSE)
  invisible(d)
}

# Run information printed under the title: who did the analysis, when this render ran (Western Indonesian Time), the R version
# and the attached packages with their versions.
RUN_STARTED <- Sys.time()
run_info <- function() {
  pk <- sessionInfo()$otherPkgs
  pk <- if (length(pk)) paste(vapply(pk[order(names(pk))], function(x) paste(x$Package, x$Version), ""), collapse = ", ") else "none"
  paste0("**Author and analysis:** ARC Research Center, Non-Communicable Diseases. **Run:** ", format(RUN_STARTED, "%d %B %Y, %H:%M", tz = "Asia/Jakarta"),
         " Western Indonesian Time, ", R.version.string, ". **Packages:** ", pk, ".")
}

## ---- Disclosure control (rule of 10): a count under 10 never reaches the text (R/sdc.R) ----
source(file.path("R", "sdc.R"))
