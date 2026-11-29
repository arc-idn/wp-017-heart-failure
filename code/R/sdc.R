# Disclosure control of the paper (rule of 10). Sourced by the text helpers right after the number register (num) is
# defined, so it applies to every number the text quotes. A count of people, claims, episodes or deaths under 10
# never reaches the paper:
#   - num(): a registered count of 1 to 9 prints as "fewer than 10", unless its key is listed in SDC_KEEP (numbers
#     that are not counts of people: medians of days, degrees of freedom, numbers of checks, provinces or years);
#   - sdc_cell(): writes a count cell under 10 as "<10" for a table built by hand;
#   - sdc_fold(): folds the categories of a bar chart that hold fewer than 10 into the smallest category that holds
#     10 or more, so that no bar or label shows a small count;
#   - paper/disclosure/gate.py runs after every render (post-render in paper/_quarto.yml): it suppresses the small
#     cells of every table together with the cells that would reveal them by subtraction, and it stops the render if a
#     count under 10 is still written in the text or in a figure label.
SDC_MIN <- 10
# registered small integers of this paper that are not counts of people (checked 29 Nov 2026)
SDC_KEEP <- c("los_med", "ses_df")

sdc_small <- function(v) is.numeric(v) && length(v) == 1 && !is.na(v) && v >= 1 && v < SDC_MIN && v == round(v)

sdc_text <- function(key, value, text) {
  if (key %in% SDC_KEEP || !sdc_small(value)) return(text)
  if (grepl("^\\s*([1-9]|one|two|three|four|five|six|seven|eight|nine|single)\\s*$", text, ignore.case = TRUE)) "fewer than 10" else text
}

sdc_cell <- function(v) ifelse(!is.na(v) & v >= 1 & v < SDC_MIN, "<10", formatC(v, format = "d", big.mark = ","))

sdc_fold <- function(d, n, label, pct = NULL) {
  small <- !is.na(d[[n]]) & d[[n]] > 0 & d[[n]] < SDC_MIN
  if (!any(small)) return(d)
  big <- which(!small & d[[n]] >= SDC_MIN)
  if (!length(big)) stop("every category holds fewer than 10: show the total only", call. = FALSE)
  k <- big[which.min(d[[n]][big])]
  lab <- as.character(d[[label]])
  d[[n]][k] <- d[[n]][k] + sum(d[[n]][small])
  if (!is.null(pct) && pct %in% names(d)) d[[pct]][k] <- d[[pct]][k] + sum(d[[pct]][small])
  if (!lab[k] %in% c("Other", "Others")) lab[k] <- paste(lab[k], "and other")
  d[[label]] <- lab
  d[!small, , drop = FALSE]
}

if (exists("num", mode = "function")) {
  .num_register <- num
  num <- function(key, value, text) .num_register(key, value, sdc_text(key, value, text))
}
