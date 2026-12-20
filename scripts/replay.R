#!/usr/bin/env Rscript
# Pseudo-real-time replay of past weekdays (rows flagged reconstructed):
# today's data cut back by publication date, as in the backtest.
# Usage: Rscript scripts/replay.R 2026-10-01 2026-12-21
setwd(Sys.getenv("KIWINOW_ROOT", "."))
for (f in c("R/data.R", "R/model.R", "R/pipeline.R", "R/site.R", list.files("R", "\\.R$", full.names = TRUE))) source(f)
a <- commandArgs(trailingOnly = TRUE); from <- as.Date(a[1]); to <- as.Date(a[2])
full <- read_all_raw(); if (file.exists("data/manual/rbnz_mps_gdp.csv")) full$rbnz <- load_rbnz()
days <- seq(from, to, by = "day"); days <- days[!format(days, "%u") %in% c("6", "7")]
prev <- NULL
for (i in seq_along(days)) {
  d <- days[i]; D <- truncate_asof(full, d)
  ch <- detect_releases(D, prev)
  if (!is.null(prev) && !length(ch) && i < length(days)) next
  lp <- quarter_label(max(get_s(D, "gdp", "SNEQ.SG01RSC00B01")$date))
  if (!is.null(prev) && "gdp" %in% ch) record_final_error(D, prev)
  for (tq in live_targets(lp, d)) {
    nc <- nowcast_quarter(D, tq, d); if (is.null(nc)) next
    upsert_csv(PATHS$history, history_row(nc, d, reconstructed = TRUE), c("run_date", "target_quarter"))
    if (!is.null(prev) && length(ch)) {
      cur <- prev; before <- nowcast_quarter(cur, tq, d)$blend %||% NA_real_
      for (k in ch) {
        cur[[k]] <- D[[k]]; after <- nowcast_quarter(cur, tq, d)$blend %||% NA_real_
        imp <- data.frame(run_date = format(d), publication_date = format(d), release = RELEASE_NAMES[[k]] %||% k,
                          source_key = k, target_quarter = tq, old_estimate = round(before, 4),
                          new_estimate = round(after, 4), impact_pp = round(after - before, 4), reconstructed = TRUE)
        if (is.finite(imp$impact_pp) && (abs(imp$impact_pp) >= 5e-4 || k == "gdp"))
          upsert_csv(PATHS$impacts, imp, c("run_date", "source_key", "target_quarter"))
        before <- after
      }
    }
    log_msg("%s %s: %.2f", d, tq, nc$blend)
  }
  prev <- D
}
dir.create(dirname(PATHS$state), showWarnings = FALSE, recursive = TRUE)
saveRDS(prev, PATHS$state)
build_site(to, prev)
