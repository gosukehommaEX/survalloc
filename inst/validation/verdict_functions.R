# =============================================================================
# verdict_functions.R
#
# Functions shared by the scripts of inst/reproduce and inst/validation. They
# are loaded by the scripts with source().
#
# Verdicts
#   PASS       the value of the package agrees within the tolerance
#   EXPLAINED  it does not agree, and the reason is registered in explained.csv
#   FAIL       it does not agree and no reason is registered
#   INFO       shown for information, no agreement is expected
# =============================================================================

# One row per compared value
verdict_row <- function(item, expected, computed, tolerance, info = FALSE) {
  difference <- computed - expected
  verdict <- ifelse(abs(difference) <= tolerance, "PASS", "FAIL")
  if (info) verdict[] <- "INFO"
  data.frame(item = item, expected = expected, computed = computed,
             difference = difference, tolerance = tolerance, verdict = verdict)
}

# Replace FAIL by EXPLAINED for the registered items, write the rows and print
# the summary. A missing value is always a FAIL. The script stops with an error
# if any FAIL is left.
write_verdicts <- function(rows, script, out_file) {
  rows$verdict[is.na(rows$verdict)] <- "FAIL"
  registry <- read.csv("inst/validation/explained.csv",
                       colClasses = "character")
  registry <- registry[registry$script == script, ]
  rows$reason <- ""
  known <- match(rows$item, registry$item)
  explained <- rows$verdict == "FAIL" & !is.na(known) & !is.na(rows$computed)
  rows$verdict[explained] <- "EXPLAINED"
  rows$reason[explained] <- registry$reason[known[explained]]
  # A registered item that agrees shows that the registry is out of date
  unused <- setdiff(registry$item, rows$item[rows$verdict == "EXPLAINED"])
  if (length(unused) > 0) {
    warning("Registered in explained.csv but not needed: ",
            paste(unused, collapse = "; "), call. = FALSE)
  }
  dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
  write.csv(rows, out_file, row.names = FALSE)
  count <- table(factor(rows$verdict, c("PASS", "EXPLAINED", "FAIL", "INFO")))
  cat("\n", script, ": ", paste(names(count), count, collapse = ", "),
      " (", nrow(rows), " values)\n", sep = "")
  shown <- rows[rows$verdict %in% c("EXPLAINED", "FAIL"), ]
  if (nrow(shown) > 0) print(utils::head(shown[1:6], 20), row.names = FALSE)
  cat("Written: ", out_file, "\n", sep = "")
  if (count[["FAIL"]] > 0) {
    stop(script, ": ", count[["FAIL"]], " FAIL (see ", out_file, ")",
         call. = FALSE)
  }
  invisible(rows)
}
