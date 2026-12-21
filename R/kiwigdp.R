# Kiwi-GDP add-on (see README). The RBNZ's dynamic factor nowcast reports, each
# week, how much each group of data moved its estimate. Its surveys (ANZ Business
# Outlook, PMI, PSI, QSBO, Truckometer) and retail & consumption groups carry most of
# its edge over KiwiNow and largely offset each other. We add their running total for
# the target quarter, at full weight, to the KiwiNow blend. Other groups duplicate
# data KiwiNow already reads, so they are left out.
KG_GROUPS <- c("Surveys", "Retail and Consumption")

#' Running Kiwi-GDP survey + retail contribution for `tq` in data D (already cut
#' back to the as-of date). NA when the file has no updates for that quarter.
kg_adjustment <- function(D, tq) {
  k <- D$kg
  if (is.null(k) || !nrow(k)) return(NA_real_)
  q <- sub("\\|.*$", "", k$series_ref); g <- sub("^[^|]*\\|", "", k$series_ref)
  if (!any(q == tq)) return(NA_real_)
  sum(k$value[q == tq & g %in% KG_GROUPS])
}

#' Latest Kiwi-GDP headline nowcast for `tq` (shown for reference only).
kg_headline <- function(D, tq) {
  k <- D$kg; if (is.null(k)) return(NA_real_)
  x <- k[k$series_ref == paste0(tq, "|nowcast"), ]
  if (!nrow(x)) NA_real_ else x$value[which.max(x$date)]
}
