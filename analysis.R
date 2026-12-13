# Read one equipment export. Keep the original row before sorting.
read_lab <- function(path) {
  fail <- function(message) stop(message, call. = FALSE)
  widths <- count.fields(path, sep = ",", quote = "\"", comment.char = "",
                         blank.lines.skip = FALSE)
  if (length(widths) < 2L || widths[1] < 2L)
    fail("Include a date column, a product and at least one data row.")
  bad <- which(is.na(widths) | widths != widths[1])
  if (length(bad)) fail(sprintf("Check the number of cells in CSV row %d.", bad[1]))
  d <- read.csv(path, colClasses = "character", check.names = FALSE,
                na.strings = character(), fileEncoding = "UTF-8-BOM")
  names(d) <- trimws(names(d))
  if (any(!nzchar(names(d))) || anyDuplicated(names(d)))
    fail("Use a different, non-empty name for every column.")
  raw_date <- trimws(d[[1]])
  dates <- as.Date(raw_date, format = "%Y-%m-%d")
  bad <- which(is.na(dates) | raw_date != format(dates, "%Y-%m-%d"))
  if (length(bad)) fail(sprintf("Check CSV row %d. Use YYYY-MM-DD.", bad[1] + 1L))
  products <- d[-1]
  for (name in names(products)) {
    raw <- trimws(products[[name]])
    x <- suppressWarnings(as.numeric(raw))
    bad <- which(nzchar(raw) & (!is.finite(x) | x < 0 | x != floor(x)))
    if (length(bad))
      fail(sprintf("Check %s at CSV row %d. Use a whole number of 0 or more, or a blank.",
                   name, bad[1] + 1L))
    x[!nzchar(raw)] <- NA_real_
    products[[name]] <- x
  }
  list(date = dates, row = seq_along(dates) + 1L, products = products)
}

example_lab <- function() {
  x <- c(28, 19, 0, 42, 24, 61, 84, 97, 78, NA, 38, 14, 0, 55, 30,
         16, 155, 40, 8, 25, 0, 39, 12, 19, 43, 34, 0, 28, 15, 36)
  list(date = as.Date("2026-04-01") + seq_along(x) - 1L,
       row = seq_along(x) + 1L, products = data.frame(Demo = x))
}

screen_lab <- function(lab, product, dates, limit, size, single, across) {
  d <- data.frame(row = lab$row, date = lab$date, value = lab$products[[product]])
  d <- d[!is.na(d$value), , drop = FALSE]
  d <- d[order(d$date, d$row), , drop = FALSE]
  inside <- d$date >= dates[1] & d$date <= dates[2]
  if (!across) d <- d[inside, , drop = FALSE]
  d$flag <- if (nrow(d)) flag_points(d$value, limit, size, single) else logical()
  if (across) d <- d[inside, , drop = FALSE]
  d
}

density_issue <- function(x) {
  if (length(x) < 2L) return("Density needs at least two retained positive results.")
  if (length(unique(x)) < 2L) return("All positive results are equal. There is no spread to show.")
  NULL
}

ad_result <- function(x) {
  if (length(x) < 8L) return("Needs at least 8 positive results.")
  if (length(unique(x)) < 2L) return("All positive results are equal.")
  p <- tryCatch(ad_pvalue(x), error = function(e) NA_real_)
  if (!is.finite(p)) return("Test unavailable. Check the positive results.")
  format.pval(p, digits = 4, eps = 1e-16)
}

row_table <- function(d) {
  data.frame("CSV row" = d$row, "Date" = format(d$date), "Residue (micrograms/part)" = d$value,
             "Screening" = ifelse(d$flag, "Investigate", "Within rules"),
             "Report" = ifelse(d$excluded, "Excluded", "Kept"), check.names = FALSE)
}

