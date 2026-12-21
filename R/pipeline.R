# Daily pipeline: nowcast each live quarter, attribute changes to the releases
# that landed since the last run, keep state in data/, rebuild the site.

PATHS <- list(history = "data/nowcast_history.csv", impacts = "data/release_impacts.csv",
              errors = "data/final_errors.csv", backtest = "data/backtest_summary.csv",
              weights = "data/blend_weights.csv", state = "data/state/last.rds", site = "site")
RELEASE_NAMES <- c(gdp = "GDP (Stats NZ)", esm = "Economic survey of manufacturing",
                   wts = "Wholesale trade survey", bfd = "Business financial data",
                   rts = "Retail trade survey", vbw = "Value of building work put in place",
                   ect = "Electronic card transactions", ei = "Employment indicators (filled jobs)",
                   lms = "Labour market statistics", rbnz = "RBNZ Monetary Policy Statement",
                   kg = "Kiwi-GDP surveys & retail (RBNZ)")
NZ_TZ <- "Pacific/Auckland"
log_msg <- function(fmt, ...) message(format(Sys.time(), "%H:%M:%S"), " | ", sprintf(fmt, ...))
kiwinow_today <- function() as.Date(format(Sys.time(), tz = NZ_TZ, "%Y-%m-%d"))
pretty_quarter <- function(q) {
  m <- c("March", "June", "September", "December")[as.integer(substr(q, 6, 6))]
  paste(m, substr(q, 1, 4))
}

#' Quarters being nowcast: from the first unpublished quarter to the current one.
live_targets <- function(last_pub, run_date) {
  cur <- quarter_label(run_date); out <- character(0); q <- shift_quarter(last_pub, 1)
  while (q <= cur) { out <- c(out, q); q <- shift_quarter(q, 1) }
  out
}

#' Blend weights by days to release (inverse backtest MSE, data/blend_weights.csv).
blend_weights <- function(dtr) {
  if (file.exists(PATHS$weights)) {
    w <- utils::read.csv(PATHS$weights)
    at <- function(c) if (c %in% names(w)) stats::approx(w$days_to_release, w[[c]], xout = dtr, rule = 2)$y else 0
    v <- c(labour = at("w_labour"), production = at("w_production"), rbnz = at("w_rbnz"))
    if (sum(v) > 0) return(v / sum(v))
  }
  c(labour = 0.5, production = 0.5, rbnz = 0)
}
uncertainty_band <- function(dtr) {
  if (file.exists(PATHS$backtest)) {
    s <- utils::read.csv(PATHS$backtest)
    s <- s[s$model == (if ("blend_kg" %in% s$model) "blend_kg" else "blend"), ]
    if (nrow(s) >= 2) return(1.28 * stats::approx(s$days_to_release, s$rmse, xout = dtr, rule = 2)$y)
  }
  1.0
}

nowcast_quarter <- function(D, tq, asof) {
  dtr <- as.numeric(gdp_release_date(tq) - asof)
  p <- tryCatch(production_read(D, tq), error = function(e) NULL)
  l <- tryCatch(labour_read(D, tq), error = function(e) NULL)
  r <- if (!is.null(D$rbnz)) tryCatch(rbnz_read(D, tq), error = function(e) NULL) else NULL
  est <- c(labour = l$estimate %||% NA_real_, production = p$estimate %||% NA_real_, rbnz = r$estimate %||% NA_real_)
  if (all(is.na(est))) return(NULL)
  w <- blend_weights(dtr); w[is.na(est)] <- 0; w <- w / sum(w)
  if (w[["rbnz"]] > MPS_WEIGHT_CAP && sum(w[c("labour", "production")]) > 0) {
    ex <- w[["rbnz"]] - MPS_WEIGHT_CAP; w[["rbnz"]] <- MPS_WEIGHT_CAP
    o <- c("labour", "production"); w[o] <- w[o] + ex * w[o] / sum(w[o])
  }
  core <- sum(w * ifelse(is.na(est), 0, est))
  kg <- kg_adjustment(D, tq)
  list(target_quarter = tq, asof = asof, days_to_release = dtr,
       blend = core + ifelse(is.na(kg), 0, kg), core = core, kg_adj = kg, kg_headline = kg_headline(D, tq),
       reads = est, weights = w,
       band = uncertainty_band(dtr), production = p)
}

history_row <- function(nc, run_date, reconstructed = FALSE) {
  cmp <- nc$production$components
  data.frame(run_date = format(run_date), target_quarter = nc$target_quarter,
             blend = round(nc$blend, 4), labour_read = round(nc$reads[["labour"]], 4),
             production_read = round(nc$reads[["production"]], 4), rbnz_read = round(nc$reads[["rbnz"]], 4),
             w_labour = round(nc$weights[["labour"]], 4), w_production = round(nc$weights[["production"]], 4),
             w_rbnz = round(nc$weights[["rbnz"]], 4), days_to_release = nc$days_to_release,
             band = round(nc$band, 4), reconstructed = reconstructed,
             core_blend = round(nc$core, 4), kg_adj = round(nc$kg_adj, 4), kg_headline = round(nc$kg_headline, 4))
}

upsert_csv <- function(path, rows, key_cols) {
  if (is.null(rows) || nrow(rows) == 0) return(invisible())
  if (file.exists(path)) {
    old <- utils::read.csv(path, colClasses = "character")
    new <- as.data.frame(lapply(rows, as.character))
    for (c in setdiff(names(new), names(old))) old[[c]] <- NA_character_
    for (c in setdiff(names(old), names(new))) new[[c]] <- NA_character_
    new <- new[, names(old)]
    ko <- do.call(paste, c(old[key_cols], sep = "\r")); kn <- do.call(paste, c(new[key_cols], sep = "\r"))
    rows <- rbind(old[!ko %in% kn, ], new)
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(rows, path, row.names = FALSE)
}

#' Sources whose data changed between two snapshots.
detect_releases <- function(cur, prev) {
  if (is.null(prev)) return(character(0))
  ch <- character(0)
  for (k in names(cur)) {
    a <- cur[[k]]; b <- prev[[k]]
    if (is.null(b) || !identical(a[, c("series_ref", "date", "value")], b[, c("series_ref", "date", "value")])) ch <- c(ch, k)
  }
  ch
}

run_nowcast <- function(run_date = kiwinow_today(), force = nzchar(Sys.getenv("KIWINOW_FORCE"))) {
  D <- read_all_raw()
  if (file.exists(MPS_PATH)) D$rbnz <- load_rbnz()
  prev <- if (file.exists(PATHS$state)) readRDS(PATHS$state) else NULL
  changed <- detect_releases(D, prev)
  gdp <- get_s(D, "gdp", "SNEQ.SG01RSC00B01"); last_pub <- quarter_label(max(gdp$date))
  targets <- live_targets(last_pub, run_date)
  log_msg("Run %s | last published %s | targets %s | changed: %s", run_date, last_pub,
          paste(targets, collapse = ","), if (length(changed)) paste(changed, collapse = ",") else "none")
  have <- if (file.exists(PATHS$history)) unique(utils::read.csv(PATHS$history)$target_quarter) else character(0)
  if (!is.null(prev) && length(changed) == 0 && all(targets %in% have) && !force) {
    log_msg("No new data; rebuilding site only"); build_site(run_date, D); return(invisible())
  }
  # a new GDP print: score the quarter it covers
  if (!is.null(prev) && "gdp" %in% changed) record_final_error(D, prev)
  for (tq in targets) {
    final <- nowcast_quarter(D, tq, run_date); if (is.null(final)) next
    upsert_csv(PATHS$history, history_row(final, run_date), c("run_date", "target_quarter"))
    if (!is.null(prev) && length(changed) > 0) {
      cur <- prev; base <- nowcast_quarter(cur, tq, run_date); before <- base$blend %||% NA_real_
      for (k in changed) {
        cur[[k]] <- D[[k]]; nc <- nowcast_quarter(cur, tq, run_date); after <- nc$blend %||% NA_real_
        imp <- data.frame(run_date = format(run_date), publication_date = format(run_date),
                          release = RELEASE_NAMES[[k]] %||% k, source_key = k, target_quarter = tq,
                          old_estimate = round(before, 4), new_estimate = round(after, 4),
                          impact_pp = round(after - before, 4), reconstructed = FALSE)
        if (abs(imp$impact_pp) >= 5e-4 || k == "gdp") upsert_csv(PATHS$impacts, imp, c("run_date", "source_key", "target_quarter"))
        before <- after
      }
    }
    log_msg("%s: %.2f%% (labour %.2f, production %.2f, Kiwi-GDP add-on %+.2f)", tq, final$blend,
            final$reads[["labour"]], final$reads[["production"]], final$kg_adj)
  }
  dir.create(dirname(PATHS$state), showWarnings = FALSE, recursive = TRUE)
  saveRDS(D, PATHS$state)
  build_site(run_date, D)
}

#' When GDP for quarter Q is first published, store the last nowcast for Q
#' against the first print.
record_final_error <- function(D, prev) {
  g <- q_growth(get_s(D, "gdp", "SNEQ.SG01RSC00B01"))
  gp <- q_growth(get_s(prev, "gdp", "SNEQ.SG01RSC00B01"))
  newq <- setdiff(g$quarter, gp$quarter)
  if (!length(newq) || !file.exists(PATHS$history)) return(invisible())
  h <- utils::read.csv(PATHS$history)
  for (q in newq) {
    hh <- h[h$target_quarter == q, ]; if (!nrow(hh)) next
    last <- hh[order(hh$run_date), ][nrow(hh), ]; out <- g$g[g$quarter == q]
    upsert_csv(PATHS$errors, data.frame(target_quarter = q, outcome_first_print = round(out, 4),
      final_blend = last$blend, err_blend = round(last$blend - out, 4),
      err_labour = round(last$labour_read - out, 4), err_production = round(last$production_read - out, 4),
      last_run_before_release = last$run_date), "target_quarter")
  }
}
