# Read data/raw/<key>.csv (series_ref, period YYYY.MM, value) into tidy form.
read_raw <- function(key, dir = "data/raw") {
  f <- file.path(dir, paste0(key, ".csv"))
  if (!file.exists(f)) return(NULL)
  d <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = c("character", "character", "numeric"))
  y <- as.integer(substr(d$period, 1, 4)); m <- as.integer(substr(d$period, 6, 7))
  # quarterly/monthly series use YYYY.MM; dated series (Kiwi-GDP updates) use YYYY-MM-DD
  d$date <- if (all(nchar(d$period) == 10)) as.Date(d$period) else as.Date(sprintf("%d-%02d-01", y, m))
  d$key <- key
  d[order(d$series_ref, d$date), c("key", "series_ref", "date", "value")]
}
read_all_raw <- function(keys = c("gdp", "esm", "wts", "bfd", "rts", "vbw", "ect", "ei", "lms", "kg"), dir = "data/raw") {
  out <- lapply(keys, read_raw, dir = dir); names(out) <- keys
  out[!vapply(out, is.null, logical(1))]
}
quarter_label <- function(d) paste0(format(d, "%Y"), "Q", (as.integer(format(d, "%m")) - 1) %/% 3 + 1)
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
