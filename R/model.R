# KiwiNow model: production (GDP(P)) read, labour read, RBNZ read, blend.
# Ported in spirit from AusNow (github.com/andrewlilley/ausnow): bridges per
# industry on its partial, estimated on 2015Q1+ excluding 2020-21, partials
# AR-filled until released, pseudo-real-time availability by release lags.

EST_START_Q <- "2015Q1"
EST_EXCLUDE_Q <- paste0(rep(2020:2021, each = 4), "Q", 1:4)
in_est_sample <- function(q) q >= EST_START_Q & !q %in% EST_EXCLUDE_Q
MIN_BRIDGE_OBS <- 16

# ---- calendar -----------------------------------------------------------------
quarter_end <- function(q) {
  y <- as.integer(substr(q, 1, 4)); k <- as.integer(substr(q, 6, 6))
  as.Date(sprintf("%d-%02d-01", y + (k == 4), if (k == 4) 1 else 3 * k + 1)) - 1
}
shift_quarter <- function(q, n) {
  y <- as.integer(substr(q, 1, 4)); k <- as.integer(substr(q, 6, 6)) - 1 + n
  paste0(y + k %/% 4, "Q", k %% 4 + 1)
}
quarter_diff <- function(q2, q1) {
  (as.integer(substr(q2, 1, 4)) - as.integer(substr(q1, 1, 4))) * 4L +
    as.integer(substr(q2, 6, 6)) - as.integer(substr(q1, 6, 6))
}
#' Stats NZ publishes quarterly GDP about 11 weeks after the quarter, on a
#' Thursday. Approximation: the Thursday on or before quarter end + 80 days.
gdp_release_date <- function(q) {
  d <- quarter_end(q) + 80
  d - ((as.integer(format(d, "%u")) - 4) %% 7)
}

# Availability of each source, in days: relative to the GDP release for the
# same quarter (gdp_offset), or after the end of the reference period (lag).
SOURCES <- list(
  gdp = list(freq = "Q", gdp_offset = 0),
  esm = list(freq = "Q", gdp_offset = -10), wts = list(freq = "Q", gdp_offset = -10),
  bfd = list(freq = "Q", gdp_offset = -10), vbw = list(freq = "Q", gdp_offset = -15),
  rts = list(freq = "Q", gdp_offset = -22), lms = list(freq = "Q", lag = 36),
  ect = list(freq = "M", lag = 10), ei = list(freq = "M", lag = 29),
  kg = list(freq = "D"),  # Kiwi-GDP weekly updates: dated by publication
  rbnz = list(freq = "D") # MPS projections: dated by statement
)

#' Data as published by `asof` (pseudo-real-time; no revisions undone).
truncate_asof <- function(D, asof) {
  out <- list()
  for (k in names(D)) {
    df <- D[[k]]; sp <- SOURCES[[k]]
    ud <- unique(df$date)
    if (identical(sp$freq, "D")) {
      av <- ud
    } else if (!is.null(sp$gdp_offset)) {
      av <- as.Date(vapply(ud, function(d) as.character(gdp_release_date(quarter_label(d)) + sp$gdp_offset), ""))
    } else if (sp$freq == "Q") {
      av <- as.Date(vapply(ud, function(d) as.character(quarter_end(quarter_label(d)) + sp$lag), ""))
    } else {
      eom <- as.Date(format(as.Date(format(ud, "%Y-%m-01")) + 32, "%Y-%m-01")) - 1
      av <- eom + sp$lag
    }
    out[[k]] <- df[av[match(df$date, ud)] <= asof, , drop = FALSE]
  }
  out
}

# ---- series helpers -------------------------------------------------------------
get_s <- function(D, key, ref) {
  x <- D[[key]]
  if (is.null(x)) return(NULL)
  x <- x[x$series_ref == ref & !is.na(x$value), c("date", "value")]
  if (nrow(x) == 0) NULL else x[order(x$date), ]
}
q_growth <- function(df) {
  if (is.null(df) || nrow(df) < 2) return(data.frame(quarter = character(), g = numeric()))
  data.frame(quarter = quarter_label(df$date[-1]), g = 100 * (df$value[-1] / df$value[-nrow(df)] - 1))
}
ar1_forecast <- function(x, h = 1) {
  x <- x[!is.na(x)]
  if (length(x) < 8) return(rep(if (length(x)) mean(x) else 0, h))
  fit <- tryCatch(stats::ar(x, order.max = 1, aic = FALSE, method = "yule-walker"), error = function(e) NULL)
  if (is.null(fit) || length(fit$ar) != 1) return(rep(mean(x), h))
  out <- numeric(h); prev <- utils::tail(x, 1)
  for (i in seq_len(h)) { prev <- fit$x.mean + fit$ar * (prev - fit$x.mean); out[i] <- prev }
  out
}
#' Quarterly growth of a quarterly level, AR-filled through target_q.
qg_fill <- function(df, target_q) {
  qg <- q_growth(df)
  if (nrow(qg) == 0) return(qg)
  lq <- qg$quarter[nrow(qg)]
  while (lq < target_q) {
    lq <- shift_quarter(lq, 1)
    qg <- rbind(qg, data.frame(quarter = lq, g = ar1_forecast(qg$g[in_est_sample(qg$quarter)], 1)))
  }
  qg
}
#' Monthly level -> quarterly-average growth, months AR-filled (log growth)
#' through target_q; partial quarters shrunk toward the no-data fill.
mq_fill <- function(df, target_q) {
  if (is.null(df) || nrow(df) < 24) return(NULL)
  fill <- function(d) {
    end <- as.Date(format(quarter_end(target_q), "%Y-%m-01"))
    g <- diff(log(d$value)); g <- g[in_est_sample(quarter_label(d$date[-1]))]
    g <- utils::tail(g, 60)
    phi <- 0; mu <- mean(g)
    f <- tryCatch(stats::ar(g, order.max = 1, aic = FALSE, method = "yule-walker"), error = function(e) NULL)
    if (!is.null(f) && length(f$ar) == 1) { phi <- f$ar; mu <- f$x.mean }
    gp <- utils::tail(diff(log(d$value)), 1); v <- utils::tail(d$value, 1); dd <- max(d$date)
    while (dd < end) {
      dd <- as.Date(format(dd + 35, "%Y-%m-01")); gp <- mu + phi * (gp - mu); v <- v * exp(gp)
      d <- rbind(d, data.frame(date = dd, value = v))
    }
    d$quarter <- quarter_label(d$date)
    a <- stats::aggregate(value ~ quarter, d, mean); a <- a[order(a$quarter), ]
    data.frame(quarter = a$quarter[-1], g = 100 * (a$value[-1] / a$value[-nrow(a)] - 1))
  }
  qg <- fill(df)
  m_obs <- sum(quarter_label(df$date) == target_q)
  if (m_obs %in% 1:2) {
    qg0 <- fill(df[quarter_label(df$date) != target_q, ])
    i <- qg$quarter == target_q; i0 <- qg0$quarter == target_q
    qg$g[i] <- qg0$g[i0] + (m_obs / 3) * (qg$g[i] - qg0$g[i0])
  }
  qg
}
sum_levels <- function(...) {
  l <- Filter(Negate(is.null), list(...))
  if (length(l) == 0) return(NULL)
  l <- lapply(seq_along(l), function(i) stats::setNames(l[[i]], c("date", paste0("v", i))))
  d <- Reduce(function(a, b) merge(a, b, by = "date"), l)
  data.frame(date = d$date, value = rowSums(d[, -1, drop = FALSE]))
}

# ---- bridges ---------------------------------------------------------------------
bridge_predict <- function(f, y, xs, target_q, last_pub) {
  est <- f[f$quarter <= last_pub & !is.na(f[[y]]) & in_est_sample(f$quarter), , drop = FALSE]
  row_t <- f[f$quarter == target_q, , drop = FALSE]
  xs <- xs[vapply(xs, function(v) v %in% names(f) &&
                    sum(!is.na(est[[v]])) >= MIN_BRIDGE_OBS &&
                    nrow(row_t) == 1 && !is.na(row_t[[v]][1]), logical(1))]
  if (length(xs) > 0) {
    dat <- est[stats::complete.cases(est[, c(y, xs)]), c(y, xs), drop = FALSE]
    if (nrow(dat) >= MIN_BRIDGE_OBS) {
      fit <- stats::lm(stats::as.formula(paste(y, "~", paste(xs, collapse = "+"))), dat)
      p <- stats::predict(fit, newdata = row_t)
      if (is.finite(p)) return(list(pred = as.numeric(p), method = paste(xs, collapse = "+")))
    }
  }
  h <- est[[y]]
  list(pred = utils::tail(ar1_forecast(h, max(1, quarter_diff(target_q, last_pub))), 1), method = "ar1")
}

# Industry -> partials. Each partial is a function(D) returning a quarterly
# level data.frame(date, value) or a monthly one (monthly = TRUE).
G <- function(code) paste0("SNEQ.SG01RSC04B01", code)
esm <- function(c) function(D) get_s(D, "esm", paste0("MFGQ.SF", c, "1KS"))
esm_sum <- function(...) { cs <- c(...); function(D) do.call(sum_levels, lapply(cs, function(c) esm(c)(D))) }
bfd <- function(c) function(D) get_s(D, "bfd", paste0("BDCQ.SF1", c, "CS"))
rts <- function(c) function(D) get_s(D, "rts", paste0("RTTQ.SF", c, "1KS"))
ser <- function(key, ref) function(D) get_s(D, key, ref)
mon <- function(f) { attr(f, "monthly") <- TRUE; f }

INDUSTRIES <- list(
  AA1 = list(), AA2 = list(bfd("AA2")), AA3 = list(bfd("AA3")), BB1 = list(bfd("BB1")),
  CC1 = list(esm_sum("A", "B", "C", "D")), CC2 = list(esm("E")), CC3 = list(esm("F")), CC4 = list(esm("G")),
  CC5 = list(esm_sum("H", "I")), CC6 = list(esm("J")), CC7 = list(esm("K")), CC8 = list(esm("L")), CC9 = list(esm("M")),
  DD1 = list(), EE1 = list(ser("vbw", "BASQ.SATZ0002C2S")), FF1 = list(ser("wts", "WTSQ.SFZ1CS")),
  GH1 = list(ser("rts", "RTTQ.SF91KS"), mon(ser("ect", "ECTM.S19S1"))),
  GH2 = list(function(D) sum_levels(rts("U")(D), rts("V")(D)), mon(ser("ect", "ECTM.S1GS3"))),
  II1 = list(bfd("II1")), JJ1 = list(bfd("JJ1")), KK1 = list(), LL1 = list(bfd("LL1")), LL2 = list(),
  MN1 = list(bfd("MN1")), MN2 = list(bfd("MN2")), OO1 = list(), OO2 = list(), PP1 = list(), QQ1 = list(),
  RS1 = list(bfd("RS1")), RS2 = list(bfd("RS2")),
  UZ9 = list(mon(ser("ect", "ECTM.S19S9")))  # unallocated (taxes on products) on total card spending
)

#' Production read: bottom-up GDP(P) growth for target_q.
production_read <- function(D, target_q) {
  gdp <- get_s(D, "gdp", "SNEQ.SG01RSC00B01")
  if (is.null(gdp) || nrow(gdp) < 20) return(NULL)
  last_pub <- quarter_label(max(gdp$date))
  gq <- stats::setNames(gdp$value, quarter_label(gdp$date))
  total <- 0; comps <- list(); hist <- NULL
  for (k in names(INDUSTRIES)) {
    lv <- get_s(D, "gdp", G(k)); if (is.null(lv)) next
    y <- paste0("y_", k); f <- stats::setNames(q_growth(lv), c("quarter", y)); xs <- character(0)
    for (j in seq_along(INDUSTRIES[[k]])) {
      pf <- INDUSTRIES[[k]][[j]]; pdf <- pf(D); if (is.null(pdf)) next
      x <- if (isTRUE(attr(pf, "monthly"))) mq_fill(pdf, target_q) else qg_fill(pdf, target_q)
      if (is.null(x) || nrow(x) == 0) next
      nm <- paste0("x", j, "_", k); xs <- c(xs, nm)
      f <- merge(f, stats::setNames(x, c("quarter", nm)), by = "quarter", all = TRUE)
    }
    if (!target_q %in% f$quarter) f <- rbind(f, stats::setNames(data.frame(target_q, matrix(NA, 1, ncol(f) - 1)), names(f)))
    bp <- bridge_predict(f, y, xs, target_q, last_pub)
    lq <- stats::setNames(lv$value, quarter_label(lv$date)); qs <- utils::tail(intersect(names(lq), names(gq)), 4)
    w <- mean(lq[qs] / gq[qs])
    total <- total + w * bp$pred
    comps[[k]] <- data.frame(industry = k, growth = bp$pred, weight = w, contribution = w * bp$pred, method = bp$method)
    hc <- stats::setNames(data.frame(f$quarter, w * f[[y]]), c("quarter", k))
    hist <- if (is.null(hist)) hc else merge(hist, hc, by = "quarter", all = TRUE)
  }
  gg <- stats::setNames(q_growth(gdp), c("quarter", "g"))
  h <- merge(hist, gg, by = "quarter")
  h <- h[h$quarter <= last_pub & in_est_sample(h$quarter), ]
  h <- utils::tail(h[stats::complete.cases(h), ], 12)
  bias <- if (nrow(h) >= 4) mean(h$g - rowSums(h[, setdiff(names(h), c("quarter", "g")), drop = FALSE])) else 0
  list(estimate = total + bias, bias = bias, components = do.call(rbind, comps), last_published = last_pub)
}

#' Labour read: GDP growth ~ a + b x filled-jobs growth (b floored, as AusNow).
HOURS_BETA_MIN <- 0.16
labour_read <- function(D, target_q) {
  gdp <- get_s(D, "gdp", "SNEQ.SG01RSC00B01"); jobs <- get_s(D, "ei", "MEIM.S1ZS")
  if (is.null(gdp) || is.null(jobs)) return(NULL)
  jq <- mq_fill(jobs, target_q); if (is.null(jq)) return(NULL)
  j <- merge(stats::setNames(q_growth(gdp), c("quarter", "g")), stats::setNames(jq, c("quarter", "h")), by = "quarter")
  ht <- jq$g[jq$quarter == target_q]
  if (length(ht) != 1) return(NULL)
  # total card spending joins the regression once a month of the quarter is published
  card <- get_s(D, "ect", "ECTM.S19S9")
  if (!is.null(card) && any(quarter_label(card$date) == target_q)) {
    cq <- stats::setNames(mq_fill(card, target_q), c("quarter", "c"))
    jc <- merge(j, cq, by = "quarter"); jc <- jc[in_est_sample(jc$quarter), ]
    fit <- stats::lm(g ~ h + c, jc); ct <- cq$c[cq$quarter == target_q]
    b <- stats::coef(fit)[["h"]]; est <- sum(stats::coef(fit) * c(1, ht, ct))
    if (!is.finite(b) || b < HOURS_BETA_MIN) {   # same floor on the jobs slope as below
      b <- HOURS_BETA_MIN; f2 <- stats::lm(I(g - b * h) ~ c, jc)
      est <- stats::coef(f2)[[1]] + b * ht + stats::coef(f2)[[2]] * ct
    }
    if (is.finite(est)) return(list(estimate = est, beta = b, jobs_growth = ht, card_growth = ct))
  }
  j <- j[in_est_sample(j$quarter), ]
  fit <- stats::lm(g ~ h, j); a <- stats::coef(fit)[[1]]; b <- stats::coef(fit)[[2]]
  if (!is.finite(b) || b < HOURS_BETA_MIN) { b <- HOURS_BETA_MIN; a <- mean(j$g - b * j$h) }
  list(estimate = a + b * ht, beta = b, jobs_growth = ht)
}
