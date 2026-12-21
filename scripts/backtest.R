#!/usr/bin/env Rscript
# Pseudo-real-time backtest (see AusNow D8 for the vintage caveat: today's data,
# cut back by publication date; no revisions undone).
setwd(Sys.getenv("KIWINOW_ROOT", "."))
for (f in c("R/data.R", "R/model.R", list.files("R", "\\.R$", full.names = TRUE))) source(f)

args <- commandArgs(trailingOnly = TRUE)
D <- read_all_raw()
if (file.exists(MPS_PATH)) D$rbnz <- load_rbnz()
DAYS <- c(150, 120, 90, 60, 45, 30, 20, 10, 5, 1)
gdp <- get_s(D, "gdp", "SNEQ.SG01RSC00B01"); act <- q_growth(gdp)
targets <- act$quarter[act$quarter >= "2016Q1"]
if ("--recent" %in% args) targets <- targets[targets >= "2021Q4"]

runs <- list()
for (tq in targets) {
  rel <- gdp_release_date(tq); a <- act$g[act$quarter == tq]
  for (d in DAYS) {
    dat <- truncate_asof(D, rel - d)
    p <- tryCatch(production_read(dat, tq), error = function(e) NULL)
    l <- tryCatch(labour_read(dat, tq), error = function(e) NULL)
    r <- if (!is.null(dat$rbnz)) tryCatch(rbnz_read(dat, tq), error = function(e) NULL) else NULL
    pub <- q_growth(get_s(dat, "gdp", "SNEQ.SG01RSC00B01")); pub <- pub[in_est_sample(pub$quarter), ]
    runs[[paste(tq, d)]] <- data.frame(target_quarter = tq, days_to_release = d, actual = a,
      production = p$estimate %||% NA_real_, labour = l$estimate %||% NA_real_, rbnz = r$estimate %||% NA_real_,
      ar1 = utils::tail(ar1_forecast(pub$g, max(1, quarter_diff(tq, utils::tail(pub$quarter, 1)))), 1),
      hist_mean = mean(utils::tail(pub$g, 40)), kg_adj = kg_adjustment(dat, tq))
  }
  message(tq, " done")
}
runs <- do.call(rbind, runs)
dir.create("data", showWarnings = FALSE)
utils::write.csv(runs, "data/backtest_runs.csv", row.names = FALSE)
# ---- weights: inverse MSE by days to release on 2022Q1+ targets, smoothed ----
x <- runs[runs$target_quarter >= "2022Q1", ]
reads <- c("labour", "production", "rbnz")
w <- do.call(rbind, lapply(split(x, x$days_to_release), function(d) {
  inv <- vapply(reads, function(c) { m <- mean((d[[c]] - d$actual)^2, na.rm = TRUE); if (is.finite(m) && m > 0) 1 / m else 0 }, 0)
  data.frame(days_to_release = d$days_to_release[1], t(inv / sum(inv)))
}))
w <- w[order(w$days_to_release), ]
for (c in reads) { sm <- as.numeric(stats::filter(w[[c]], rep(1 / 3, 3), sides = 2)); w[[c]] <- ifelse(is.na(sm), w[[c]], sm) }
w[reads] <- w[reads] / rowSums(w[reads])
# cap the RBNZ read at MPS_WEIGHT_CAP; the excess goes to the other reads pro rata
ex <- pmax(w$rbnz - MPS_WEIGHT_CAP, 0); oth <- setdiff(reads, "rbnz")
w$rbnz <- w$rbnz - ex
for (c in oth) w[[c]] <- w[[c]] + ex * w[[c]] / rowSums(w[oth])
names(w)[match(reads, names(w))] <- paste0("w_", reads)
utils::write.csv(w, "data/blend_weights.csv", row.names = FALSE)
wl <- function(c) stats::approx(w$days_to_release, w[[c]], xout = runs$days_to_release, rule = 2)$y
num <- 0; den <- 0
for (c in reads) { wc <- wl(paste0("w_", c)); ok <- !is.na(runs[[c]]); num <- num + ifelse(ok, wc * runs[[c]], 0); den <- den + ifelse(ok, wc, 0) }
runs$blend <- num / den
# Kiwi-GDP add-on: survey + retail contributions to date, added at full weight.
# Only quarters covered by the Kiwi-GDP file (2025Q1 on) get a non-zero add-on.
runs$blend_kg <- runs$blend + ifelse(is.na(runs$kg_adj), 0, runs$kg_adj)
utils::write.csv(runs, "data/backtest_runs.csv", row.names = FALSE)
x <- runs[runs$target_quarter >= "2022Q1", ]
models <- c("blend_kg", "blend", reads, "ar1", "hist_mean")
summ <- do.call(rbind, lapply(split(x, x$days_to_release), function(d) do.call(rbind, lapply(models, function(m)
  data.frame(days_to_release = d$days_to_release[1], model = m,
             rmse = sqrt(mean((d[[m]] - d$actual)^2, na.rm = TRUE)), n = sum(!is.na(d[[m]])))))))
summ <- summ[is.finite(summ$rmse), ]
utils::write.csv(summ, "data/backtest_summary.csv", row.names = FALSE)
tab <- stats::reshape(summ[, c("days_to_release", "model", "rmse")], idvar = "days_to_release", timevar = "model", direction = "wide")
names(tab) <- sub("rmse.", "", names(tab), fixed = TRUE)
print(round(tab[order(-tab$days_to_release), ], 3), row.names = FALSE)
print(w, row.names = FALSE)
