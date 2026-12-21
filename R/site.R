# Static site: bake state CSVs into site/index.html from site/template.html
# (template shared in design with AusNow; production read sits in the slot the
# template calls "expenditure", the RBNZ read in the "rba" slot).

IND_GROUPS <- list(
  "Primary" = c("AA1", "AA2", "AA3", "BB1"), "Manufacturing" = paste0("CC", 1:9),
  "Utilities" = "DD1", "Construction" = "EE1", "Trade & hospitality" = c("FF1", "GH1", "GH2"),
  "Transport & media" = c("II1", "JJ1"), "Finance & property" = c("KK1", "LL1", "LL2"),
  "Business services" = c("MN1", "MN2"), "Public services" = c("OO1", "OO2", "PP1", "QQ1"),
  "Other & taxes" = c("RS1", "RS2", "UZ9"))

upcoming_releases <- function(run_date, D, n = 6) {
  gdp <- get_s(D, "gdp", "SNEQ.SG01RSC00B01"); lp <- quarter_label(max(gdp$date))
  out <- list()
  for (k in names(SOURCES)) {
    sp <- SOURCES[[k]]
    for (i in 0:6) {
      if (sp$freq == "Q") {
        q <- shift_quarter(lp, 1 + (i %/% 3)); if (i %% 3) next
        d <- if (!is.null(sp$gdp_offset)) gdp_release_date(q) + sp$gdp_offset else quarter_end(q) + sp$lag
        ref <- pretty_quarter(q)
      } else {
        m <- as.Date(format(run_date, "%Y-%m-01")); m <- seq(m, by = "-1 month", length.out = 2)[2]
        m <- seq(m, by = "month", length.out = i + 1)[i + 1]
        d <- as.Date(format(m + 32, "%Y-%m-01")) - 1 + sp$lag; ref <- format(m, "%B %Y")
      }
      if (d > run_date) { out[[length(out) + 1]] <- data.frame(date = d, title = paste0(RELEASE_NAMES[[k]], " (", ref, ")")); break }
    }
  }
  u <- do.call(rbind, out); u <- u[order(u$date), ]; utils::head(u, n)
}

build_site <- function(run_date, D) {
  hist <- if (file.exists(PATHS$history)) utils::read.csv(PATHS$history) else NULL
  imps <- if (file.exists(PATHS$impacts)) utils::read.csv(PATHS$impacts) else NULL
  errs <- if (file.exists(PATHS$errors)) utils::read.csv(PATHS$errors) else NULL
  bt <- if (file.exists(PATHS$backtest)) utils::read.csv(PATHS$backtest) else NULL
  wts <- if (file.exists(PATHS$weights)) utils::read.csv(PATHS$weights) else NULL
  gg <- q_growth(get_s(D, "gdp", "SNEQ.SG01RSC00B01")); lp <- utils::tail(gg$quarter, 1)
  targets <- live_targets(lp, run_date)
  cards <- list()
  for (tq in targets) {
    h <- hist[hist$target_quarter == tq, ]; if (is.null(h) || !nrow(h)) next
    h <- h[order(h$run_date), ]; last <- h[nrow(h), ]; prev <- if (nrow(h) > 1) h[nrow(h) - 1, ] else NULL
    cards[[tq]] <- list(quarter = tq, quarter_pretty = pretty_quarter(tq),
      status = if (tq == quarter_label(run_date)) "current" else "awaiting", model_only = FALSE,
      blend = last$blend, labour = last$labour_read, expenditure = last$production_read,
      rba = if ("kg_adj" %in% names(last)) suppressWarnings(as.numeric(last$kg_adj)) else NA_real_,
      mps = last$rbnz_read,
      kg_headline = if ("kg_headline" %in% names(last)) suppressWarnings(as.numeric(last$kg_headline)) else NA_real_,
      w_labour = last$w_labour, w_rba = last$w_rbnz, w_production = 0, band = last$band,
      change = if (!is.null(prev)) round(last$blend - prev$blend, 3) else NA_real_,
      days_to_release = last$days_to_release, release_date = format(gdp_release_date(tq)), run_date = last$run_date)
  }
  evol <- list()
  if (!is.null(hist)) for (tq in unique(hist$target_quarter)) {
    h <- hist[hist$target_quarter == tq, ]; h <- h[order(h$run_date), ]
    oc <- if (!is.null(errs) && tq %in% errs$target_quarter) errs$outcome_first_print[errs$target_quarter == tq][1] else NULL
    evol[[tq]] <- list(quarter = tq, quarter_pretty = pretty_quarter(tq), dates = I(h$run_date), blend = I(h$blend),
      labour = I(h$labour_read), expenditure = I(h$production_read), rba = I(h$rbnz_read), band = I(h$band),
      outcome = oc, reconstructed = I(as.logical(h$reconstructed) %in% TRUE), release_date = format(gdp_release_date(tq)))
  }
  impacts <- if (!is.null(imps) && nrow(imps)) {
    imps$kind <- "new_data"; imps$component <- imps$source_key
    utils::head(imps[order(imps$run_date, decreasing = TRUE), ], 200)
  } else NULL
  contrib <- NULL
  if (length(cards)) {
    tq <- names(cards)[1]; p <- tryCatch(production_read(D, tq), error = function(e) NULL)
    if (!is.null(p)) {
      v <- vapply(IND_GROUPS, function(g) sum(p$components$contribution[p$components$industry %in% g]), 0)
      contrib <- list(quarter = pretty_quarter(tq), labels = I(names(v)), values = I(unname(round(v, 3))))
    }
  }
  up <- tryCatch(upcoming_releases(run_date, D), error = function(e) NULL)
  upcoming <- if (!is.null(up)) lapply(seq_len(nrow(up)), function(i) list(title = up$title[i], date = format(up$date[i]), estimated = TRUE)) else list()
  backtest <- if (!is.null(bt)) {
    bt$model[bt$model == "production"] <- "expenditure"; bt$model[bt$model == "rbnz"] <- "rba"
    list(days = I(sort(unique(bt$days_to_release), decreasing = TRUE)),
         series = unname(lapply(split(bt, bt$model), function(s) { s <- s[order(-s$days_to_release), ]; list(model = s$model[1], rmse = I(s$rmse)) })))
  } else NULL
  weights <- if (!is.null(wts)) list(days = I(wts$days_to_release), w = I(wts$w_labour),
    w_exp = I(wts$w_production), w_rba = I(wts$w_rbnz)) else NULL
  archived <- if (!is.null(errs) && nrow(errs)) {
    e <- errs[order(errs$target_quarter, decreasing = TRUE), ]
    lapply(seq_len(nrow(e)), function(i) list(quarter = e$target_quarter[i], quarter_pretty = pretty_quarter(e$target_quarter[i]),
      outcome = e$outcome_first_print[i], final_blend = e$final_blend[i], err_blend = e$err_blend[i]))
  } else list()
  payload <- list(generated = format(as.POSIXct(Sys.time(), tz = NZ_TZ), "%Y-%m-%d %H:%M %Z"), run_date = format(run_date),
    last_published = list(quarter = lp, quarter_pretty = pretty_quarter(lp), growth = round(utils::tail(gg$g, 1), 2)),
    cards = unname(cards), evolution = unname(evol), impacts = impacts, contributions = contrib,
    upcoming = upcoming, nab = NULL, stale = kg_stale(run_date), backtest = backtest, weights = weights, archived = archived)
  tpl <- paste(readLines(file.path(PATHS$site, "template.html"), warn = FALSE), collapse = "\n")
  json <- jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null", digits = 4, null = "null")
  parts <- strsplit(tpl, "/*__KIWINOW_DATA__*/null", fixed = TRUE)[[1]]
  out <- paste0(parts[1], json, parts[2])
  slug <- Sys.getenv("GITHUB_REPOSITORY", "andrewlilley/kiwinow")
  out <- gsub("__REPO__", slug, out, fixed = TRUE)
  writeLines(out, file.path(PATHS$site, "index.html"))
  log_msg("Site rebuilt (%.0f kB)", nchar(out) / 1024)
}

#' Kiwi-GDP is uploaded by hand each Friday. If the newest update in data/raw/kg.csv
#' is more than KG_STALE_DAYS old, say so on the site. The add-on keeps its last
#' value: it is a running total, and a two-week-old one cost about 0.03 pp of RMSE
#' in the backtest against 0.11 for dropping it.
KG_STALE_DAYS <- 10
kg_stale <- function(asof, path = "data/raw/kg.csv") {
  if (!file.exists(path)) return(list(list(label = "Kiwi-GDP file (missing)", latest = "never")))
  d <- tryCatch(max(as.Date(utils::read.csv(path)$period)), error = function(e) NA)
  if (is.na(d) || as.numeric(as.Date(asof) - d) > KG_STALE_DAYS)
    return(list(list(label = "Kiwi-GDP surveys & retail", latest = format(d, "%-d %b %Y"))))
  list()
}
