# jamovi glue: reads the spreadsheet, runs the shared engine, fills results.
# .vi_init() lays out everything that depends only on the options;
# .vi_run() reads the data, computes and fills in values.

# ---- small helpers ---------------------------------------------------------

.vi_maxv <- function(type) if (type == "cvr") 3 else 4
.vi_ci_title <- function(opts) paste0(format(opts$ciWidth), "% CI")

.cvr_engine <- function(p, alpha) {
  m <- p$m; N <- ncol(m); K <- nrow(m)
  ne <- rowSums(m == 3)
  value <- (ne - N / 2) / (N / 2)
  crit <- cvr_critical(N, alpha)
  dec <- ifelse(value <= 0, "Eliminate",
                ifelse(!is.na(crit$ne_critical) & ne >= crit$ne_critical, "Retain", "Revise"))
  items <- data.frame(Item = p$labels, Essential = ne, N = N, CVR = value,
                      Decision = dec, stringsAsFactors = FALSE)
  kept <- items$CVR[items$Decision == "Retain"]
  res <- list(type = "cvr", items = items, ratings = m, N = N, K = K, alpha = alpha, critical = crit,
              summary = list(mean_cvr = mean(value),
                             lawshe_cvi = if (length(kept)) mean(kept) else NA_real_,
                             retained = sum(dec == "Retain"), revise = sum(dec == "Revise"),
                             eliminate = sum(dec == "Eliminate")),
              rater_prop = colMeans(m == 3))
  class(res) <- "validity_index"
  res
}

.vi_engine <- function(type, opts, m, labels) {
  p <- list(m = m, labels = labels, raters = colnames(m))
  if (type == "cvr") return(.cvr_engine(p, opts$alpha))
  cut <- switch(opts$cutoff, auto = "auto", c078 = 0.78, c080 = 0.80,
                c083 = if (type == "fvi") "auto" else 0.83, c100 = 1)
  suppressMessages(suppressWarnings(.agree_index(p, type, cut)))
}

.vi_welcome <- function(type) {
  scale <- switch(type,
    cvi = "1 = not relevant, 2 = somewhat relevant, 3 = quite relevant, 4 = highly relevant",
    fvi = "1 = not clear, 2 = somewhat clear, 3 = quite clear, 4 = highly clear and understandable",
    cvr = "1 = not necessary, 2 = useful but not essential, 3 = essential")
  who <- if (type == "fvi") "rater" else "expert"
  paste0("<p><b>How to use</b></p><ol>",
         "<li>Arrange the spreadsheet with <b>one row per item</b> and <b>one column per ", who, "</b>.</li>",
         "<li>Move the ", who, " columns into the <b>", if (type == "fvi") "Raters" else "Experts",
         "</b> box and, optionally, the column with item names into <b>Item Labels</b>.</li>",
         "<li>Ratings: ", scale, ".</li></ol>",
         "<p>Example data: open the main menu \u2630 \u2192 Open \u2192 Data Library \u2192 <i>cvijamovi</i>.</p>")
}

.vi_html <- function(txt) {
  txt <- gsub(">=", "\u2265", txt, fixed = TRUE)
  txt <- gsub("<=", "\u2264", txt, fixed = TRUE)
  txt <- gsub("&", "&amp;", txt, fixed = TRUE)
  txt <- gsub("<", "&lt;", txt, fixed = TRUE)
  gsub(">", "&gt;", txt, fixed = TRUE)
}

# ---- .init(): structure that depends only on the options -------------------

.vi_init <- function(self, type) {
  opts <- self$options; R <- self$results
  ciTitle <- .vi_ci_title(opts)
  maxv <- .vi_maxv(type)
  L <- .labels(type)

  # CI column headings follow the chosen confidence level
  for (tn in c("scale", "items", "agreement", if (type != "cvr") "subscales"))
    for (cn in c("lower", "upper")) R[[tn]]$getColumn(cn)$setSuperTitle(ciTitle)
  for (cn in c("aikLower", "aikUpper")) R$items$getColumn(cn)$setSuperTitle(paste(ciTitle, "for V"))

  # fixed rows of the scale-level table
  sc <- R$scale
  if (type == "cvr") {
    sc$addRow("crit", list(measure = "Critical CVR"))
    sc$addRow("mean", list(measure = "Mean CVR (all items)"))
    sc$addRow("law", list(measure = "Lawshe's CVI (retained items)"))
    sc$setNote("exact", paste0("Critical value from the exact one-tailed binomial test, \u03b1 = ", opts$alpha,
                               " (Ayre & Scally, 2014)."))
  } else {
    sc$addRow("ave", list(measure = L$AVE, benchmark = "\u2265 0.90"))
    sc$addRow("ua", list(measure = L$UA, benchmark = "\u2265 0.80"))
    sc$addRow("cut", list(measure = paste(L$I, "cut-off used")))
  }
  sc$addRow("ret", list(measure = "Items retained"))
  if (opts$ci) sc$setNote("boot", "CI for the scale average: percentile bootstrap over items (2,000 resamples, fixed seed).")

  # item-level table notes
  R$items$setNote("rule", if (type == "cvr")
    "Retain: CVR reaches the critical value. Revise: 0 < CVR < critical value. Eliminate: CVR \u2264 0." else
    paste0("Retain: index at or above the cut-off. Revise: 0.70 to below the cut-off. Eliminate: < 0.70 (Zamanzadeh et al., 2015).",
           if (type == "cvi") " \u03ba* = modified kappa (Polit et al., 2007): > 0.74 excellent, 0.60\u20130.74 good, 0.40\u20130.59 fair." else ""))
  if (opts$ci) R$items$setNote("ci", paste0(ciTitle, ": Wilson score interval",
    if (type == "cvr") " for the proportion rating 'essential', converted to the CVR scale" else "", " (Wilson, 1927)."))
  if (opts$aiken) R$items$setNote("aik", paste0("Aiken's V = \u03a3(rating \u2212 1) / [N(c \u2212 1)] on the ", maxv,
    "-point scale (Aiken, 1985); score CI (Penfield & Giacobbi, 2004); p = exact probability of a V this high if raters chose categories at random."))

  # fixed rows of the agreement table
  if (opts$gwet) {
    ag <- R$agreement
    ag$addRow("pa", list(measure = paste0("Percent agreement (", if (type == "cvr") "essential vs not" else "3\u20134 vs 1\u20132", ")")))
    ag$addRow("ac1", list(measure = "Gwet's AC1 (dichotomised)"))
    ag$addRow("ac2", list(measure = paste0("Gwet's AC2 (", maxv, "-point scale, quadratic weights)")))
    ag$setNote("gw", "Chance-corrected agreement among all raters across items (Gwet, 2008). Interpretation: Landis & Koch (1977) benchmarks. AC1 is robust to the high prevalence of positive ratings typical of expert panels.")
  }

  # fixed rows of the planning table
  if (opts$plan) {
    pl <- R$planning
    pl$addRow("p", list(measure = "Expected proportion of raters agreeing"))
    pl$addRow("hw", list(measure = paste0("Desired half-width of the ", ciTitle)))
    pl$addRow("nw", list(measure = "Raters needed (Wilson score interval)"))
    pl$addRow("nn", list(measure = "Raters needed (normal approximation)"))
    pl$addRow("cur", list(measure = paste0("Half-width with your current panel (N = ", length(opts$raters), ")")))
    if (type == "cvr") pl$addRow("cvr5", list(measure = paste0("Minimum panel for any item to reach significance (\u03b1 = ",
                                                               format(self$options$alpha), ")")))
    pl$setNote("pl", "Panel size needed to estimate an item-level proportion with the chosen precision. Conventional panels of 6\u201310 experts give wide intervals; this is why item decisions should combine the index with the panel's qualitative comments.")
  }
}

# ---- reading and validating the data ---------------------------------------

.vi_read <- function(self, type) {
  opts <- self$options; data <- self$data
  maxv <- .vi_maxv(type)
  getm <- function(vars) {
    mm <- do.call(cbind, lapply(vars, function(v) suppressWarnings(as.numeric(as.character(data[[v]])))))
    colnames(mm) <- vars
    mm
  }
  m <- getm(opts$raters)
  labels <- if (!is.null(opts$label)) as.character(data[[opts$label]]) else paste("Item", seq_len(nrow(m)))
  bad_lab <- is.na(labels) | labels == ""
  labels[bad_lab] <- paste("Item", which(bad_lab))

  keep <- rowSums(!is.na(m)) > 0                     # ignore completely empty rows
  m <- m[keep, , drop = FALSE]
  labels <- labels[keep]
  rownames(m) <- labels
  if (nrow(m) == 0) jmvcore::reject("The selected columns contain no ratings.", code = "")
  .vi_check(m, labels, maxv, "")

  m2 <- NULL
  if (length(opts$round2) > 0) {
    m2 <- getm(opts$round2)[keep, , drop = FALSE]
    rownames(m2) <- labels
    .vi_check(m2, labels, maxv, "Round 2: ")
  }
  sub <- NULL
  if (!is.null(opts$subscale)) {
    sub <- as.character(data[[opts$subscale]])[keep]
    sub[is.na(sub) | sub == ""] <- "(none)"
  }
  list(m = m, labels = labels, m2 = m2, sub = sub)
}

.vi_check <- function(mm, labels, maxv, what) {
  if (anyNA(mm)) {
    w <- which(is.na(mm), arr.ind = TRUE)
    where <- paste0(labels[w[, 1]], " (", colnames(mm)[w[, 2]], ")")
    jmvcore::reject(paste0(what, sum(is.na(mm)), " rating(s) missing or not a number, e.g. ",
                           paste(utils::head(where, 4), collapse = ", "),
                           ". Every rater must rate every item."), code = "")
  }
  if (any(mm != round(mm) | mm < 1 | mm > maxv)) {
    w <- which(mm != round(mm) | mm < 1 | mm > maxv, arr.ind = TRUE)[1, ]
    jmvcore::reject(paste0(what, "Ratings must be whole numbers from 1 to ", maxv, ". Found ", mm[w[1], w[2]],
                           " for ", labels[w[1]], " (", colnames(mm)[w[2]], ")."), code = "")
  }
}

# ---- optional statistics ---------------------------------------------------

.vi_extras <- function(type, opts, x, m, checkpoint) {
  level <- opts$ciWidth / 100
  maxv <- .vi_maxv(type)
  out <- list()
  if (opts$ci) {
    w <- .wilson(if (type == "cvr") x$items$Essential else x$items$Agree, x$N, level)
    out$itemCI <- if (type == "cvr") 2 * w - 1 else w            # CVR = 2p - 1
    out$scaleCI <- if (x$K >= 2) .boot_items(m, .vi_mean_index(type), level, checkpoint = checkpoint) else c(NA, NA)
  }
  if (opts$aiken) out$aik <- .aiken(m, maxv, level)
  if (opts$gwet) {
    dich <- function(mm) (mm >= if (type == "cvr") 3 else 3) * 1
    a1 <- .gwet(dich(m), 0:1); a2 <- .gwet(m, seq_len(maxv), "quadratic")
    out$agr <- list(pa = a1[["pa"]], ac1 = a1[["coef"]], ac2 = a2[["coef"]])
    if (opts$ci && x$K >= 2) {
      out$agr$cip <- .boot_items(m, function(mm) .gwet(dich(mm), 0:1)[["pa"]], level, checkpoint = checkpoint)
      out$agr$ci1 <- .boot_items(m, function(mm) .gwet(dich(mm), 0:1)[["coef"]], level, checkpoint = checkpoint)
      out$agr$ci2 <- .boot_items(m, function(mm) .gwet(mm, seq_len(maxv), "quadratic")[["coef"]], level, checkpoint = checkpoint)
    }
  }
  out
}

.vi_mean_index <- function(type) {
  if (type == "cvr") function(mm) mean((rowSums(mm == 3) - ncol(mm) / 2) / (ncol(mm) / 2)) else
    function(mm) mean(rowSums(mm >= 3) / ncol(mm))
}

# ---- filling the tables ----------------------------------------------------

.vi_fill_scale <- function(R, type, opts, x, ex) {
  s <- x$summary; K <- x$K; N <- x$N
  sc <- R$scale
  ci <- if (opts$ci) list(lower = ex$scaleCI[1], upper = ex$scaleCI[2]) else list()
  if (type == "cvr") {
    cr <- x$critical
    sc$setRow(rowKey = "crit", values = list(value = cr$cvr_critical,
      status = if (is.na(cr$ne_critical)) "not reachable" else paste0("needs \u2265 ", cr$ne_critical, " of ", N, " 'essential'")))
    sc$setRow(rowKey = "mean", values = c(list(value = s$mean_cvr, status = ""), ci))
    sc$setRow(rowKey = "law", values = list(value = s$lawshe_cvi, status = ""))
  } else {
    sc$setRow(rowKey = "ave", values = c(list(value = s$ave,
      status = if (round(s$ave, 2) >= 0.90) "Excellent" else "Below benchmark"), ci))
    sc$setRow(rowKey = "ua", values = list(value = s$ua,
      status = if (round(s$ua, 2) >= 0.80) "Acceptable" else "Below benchmark"))
    sc$setRow(rowKey = "cut", values = list(value = x$cutoff, status = switch(x$cutoff_note,
      "set by user" = "chosen by you", "default" = "stricter of the two published criteria", x$cutoff_note)))
  }
  sc$setRow(rowKey = "ret", values = list(value = s$retained / K,
    status = paste0(s$retained, " of ", K, " (revise ", s$revise, ", eliminate ", s$eliminate, ")")))
}

.vi_fill_items <- function(R, type, opts, x, ex) {
  it <- x$items; N <- x$N
  for (i in seq_len(x$K)) {
    row <- list(item = it$Item[i], decision = it$Decision[i])
    if (type == "cvr") {
      row$agree <- paste0(it$Essential[i], "/", N); row$value <- it$CVR[i]
    } else {
      row$agree <- paste0(it$Agree[i], "/", N); row$value <- it[[4]][i]; row$ua <- it$UA[i]
      if (type == "cvi") {
        row$kappa <- if (abs(it$Kappa[i]) < 0.005) 0 else it$Kappa[i]
        row$kappaRating <- it$Kappa_rating[i]
      }
    }
    if (opts$ci) { row$lower <- ex$itemCI[i, 1]; row$upper <- ex$itemCI[i, 2] }
    if (opts$aiken) { a <- ex$aik; row$aikV <- a$V[i]; row$aikLower <- a$lower[i]; row$aikUpper <- a$upper[i]; row$aikP <- a$p[i] }
    R$items$addRow(rowKey = i, values = row)
  }
  if (type != "cvr") R$items$setNote("rule", paste0("Retain: ", .labels(type)$I, " \u2265 ", .f2(x$cutoff),
    ". Revise: 0.70 to below the cut-off. Eliminate: < 0.70 (Zamanzadeh et al., 2015).",
    if (type == "cvi") " \u03ba* = modified kappa (Polit et al., 2007): > 0.74 excellent, 0.60\u20130.74 good, 0.40\u20130.59 fair." else ""))
}

.vi_fill_agreement <- function(R, ex) {
  a <- ex$agr; ag <- R$agreement
  ci <- function(v) if (is.null(v)) list() else list(lower = v[1], upper = v[2])
  ag$setRow(rowKey = "pa", values = c(list(value = a$pa, interp = ""), ci(a$cip)))
  ag$setRow(rowKey = "ac1", values = c(list(value = a$ac1, interp = .landis(a$ac1)), ci(a$ci1)))
  ag$setRow(rowKey = "ac2", values = c(list(value = a$ac2, interp = .landis(a$ac2)), ci(a$ci2)))
}

.vi_fill_subscales <- function(R, type, opts, d, checkpoint) {
  level <- opts$ciWidth / 100
  for (lv in unique(d$sub)) {
    sel <- d$sub == lv
    xs <- .vi_engine(type, opts, d$m[sel, , drop = FALSE], d$labels[sel])
    ss <- xs$summary
    row <- list(sub = lv, k = sum(sel), ret = paste0(ss$retained, " of ", sum(sel)))
    if (type == "cvr") {
      row$v1 <- ss$mean_cvr; row$v2 <- ss$lawshe_cvi
    } else {
      row$v1 <- ss$ave; row$v2 <- ss$ua
      if (opts$ci) {
        b <- if (sum(sel) >= 2) .boot_items(d$m[sel, , drop = FALSE], .vi_mean_index(type), level, checkpoint = checkpoint) else c(NA, NA)
        row$lower <- b[1]; row$upper <- b[2]
      }
    }
    R$subscales$addRow(rowKey = lv, values = row)
  }
}

.vi_fill_rounds <- function(R, type, opts, x, d) {
  x2 <- .vi_engine(type, opts, d$m2, d$labels)
  idx <- if (type == "cvr") x$items$CVR else x$items[[4]]
  idx2 <- if (type == "cvr") x2$items$CVR else x2$items[[4]]
  for (i in seq_len(x$K))
    R$rounds$addRow(rowKey = i, values = list(item = d$labels[i], r1 = idx[i], r2 = idx2[i], change = idx2[i] - idx[i],
                                              dec1 = x$items$Decision[i], dec2 = x2$items$Decision[i]))
  s <- x$summary; s2 <- x2$summary; L <- .labels(type)
  R$rounds$setNote("sc", if (type == "cvr")
    paste0("Mean CVR: round 1 = ", .f2(s$mean_cvr), " (N = ", x$N, "), round 2 = ", .f2(s2$mean_cvr), " (N = ", x2$N,
           "). Items retained: ", s$retained, " \u2192 ", s2$retained, ".") else
    paste0(L$AVE, ": round 1 = ", .f2(s$ave), " (N = ", x$N, "), round 2 = ", .f2(s2$ave), " (N = ", x2$N, "). ",
           L$UA, ": ", .f2(s$ua), " \u2192 ", .f2(s2$ua), ". Items retained: ", s$retained, " \u2192 ", s2$retained, "."))
  x2
}

.vi_fill_planning <- function(R, type, opts, N) {
  level <- opts$ciWidth / 100
  pn <- .plan_n(opts$planP, opts$planHW, level)
  z <- stats::qnorm(1 - (1 - level) / 2); pp <- opts$planP
  curhw <- z * sqrt(pp * (1 - pp) / N + z^2 / (4 * N^2)) / (1 + z^2 / N)
  pl <- R$planning
  pl$setRow(rowKey = "p", values = list(value = pp))
  pl$setRow(rowKey = "hw", values = list(value = opts$planHW))
  pl$setRow(rowKey = "nw", values = list(n = as.integer(pn[["wilson"]])))
  pl$setRow(rowKey = "nn", values = list(n = as.integer(pn[["wald"]])))
  pl$setRow(rowKey = "cur", values = list(value = curhw))
  if (type == "cvr") pl$setRow(rowKey = "cvr5", values = list(n = .vi_min_panel(opts$alpha)))
}

# ---- interpretation and reporting text --------------------------------------

.vi_text <- function(R, type, opts, x, ex, x2) {
  s <- x$summary; K <- x$K; L <- .labels(type)
  ciTitle <- .vi_ci_title(opts)
  labels <- x$items$Item
  a <- if (type == "cvr") opts$alpha else 0.05     # significance level for Aiken's V text
  extra <- character(0)
  if (opts$ci) extra <- c(extra, paste0(ciTitle, " for ", if (type == "cvr") "mean CVR" else L$AVE, ": ",
    .f2(ex$scaleCI[1]), " to ", .f2(ex$scaleCI[2]),
    ". Item intervals are wide with small panels; items whose lower limit falls below the cut-off deserve a closer look."))
  if (opts$aiken) {
    ns <- labels[ex$aik$p >= a]
    extra <- c(extra, paste0("Aiken's V ranged from ", .f2(min(ex$aik$V)), " to ", .f2(max(ex$aik$V)), "; ",
                             if (length(ns)) paste0("not significant at ", format(a), ": ", .list_items(ns), ".") else paste0("all items significant at ", format(a), ".")))
  }
  if (opts$gwet) extra <- c(extra, paste0("Panel agreement: Gwet's AC1 = ", .f2(ex$agr$ac1), " (", tolower(.landis(ex$agr$ac1)),
                                          "), AC2 = ", .f2(ex$agr$ac2), " (", tolower(.landis(ex$agr$ac2)), ")."))
  if (!is.null(x2)) extra <- c(extra, paste0("Round 2: ", x2$summary$retained, " of ", K, " items retained (round 1: ", s$retained, ")."))
  R$interp$setContent(paste0("<ul>", paste0("<li>", .vi_html(c(.interpret(x), extra)), "</li>", collapse = ""), "</ul>"))

  rep <- strsplit(report(x, print = FALSE), "\n\n", fixed = TRUE)[[1]]
  mAdd <- character(0); rAdd <- character(0)
  if (opts$ci) {
    mAdd <- c(mAdd, paste0(ciTitle, "s were computed for item-level indices with the Wilson score method (Wilson, 1927) and for the scale average by percentile bootstrap over items (2,000 resamples)."))
    rAdd <- c(rAdd, paste0("The ", ciTitle, " for the ", if (type == "cvr") "mean CVR" else L$AVE, " was ",
                           .f2(ex$scaleCI[1]), " to ", .f2(ex$scaleCI[2]), "."))
  }
  if (opts$aiken) {
    mAdd <- c(mAdd, "Aiken's V was calculated for each item (Aiken, 1985), with score confidence intervals (Penfield & Giacobbi, 2004) and exact right-tailed p-values.")
    rAdd <- c(rAdd, paste0("Aiken's V ranged from ", .f2(min(ex$aik$V)), " to ", .f2(max(ex$aik$V)), ", and ",
                           sum(ex$aik$p < a), " of ", K, " items were significant at p < ", format(a), "."))
  }
  if (opts$gwet) {
    mAdd <- c(mAdd, "Overall chance-corrected agreement among raters was summarised with Gwet's AC1 (dichotomised ratings) and AC2 (quadratic weights) (Gwet, 2008).")
    rAdd <- c(rAdd, paste0("Agreement among raters was ", tolower(.landis(ex$agr$ac1)), " (AC1 = ", .f2(ex$agr$ac1),
                           "; AC2 = ", .f2(ex$agr$ac2), ")."))
  }
  if (!is.null(x2)) {
    mAdd <- c(mAdd, "Items were rated in two rounds; round 2 followed revision of items flagged in round 1.")
    rAdd <- c(rAdd, paste0("In round 2, ", x2$summary$retained, " of ", K, " items met the criterion (round 1: ", s$retained, ")",
      if (type == "cvr") paste0("; mean CVR changed from ", .f2(s$mean_cvr), " to ", .f2(x2$summary$mean_cvr)) else
        paste0("; ", L$AVE, " changed from ", .f2(s$ave), " to ", .f2(x2$summary$ave)), "."))
  }
  if (length(mAdd)) rep[1] <- sub(" Analyses were performed", paste0(" ", paste(mAdd, collapse = " "), " Analyses were performed"), rep[1], fixed = TRUE)
  if (length(rAdd) && length(rep) >= 2) rep[2] <- paste(rep[2], paste(rAdd, collapse = " "))
  R$report$setContent(paste0(paste0("<p>", .vi_html(rep), "</p>", collapse = ""),
                             "<p>Edit to fit your study; complete the text in [square brackets].</p>"))
}

# Smallest panel in which unanimous agreement reaches significance at alpha.
.vi_min_panel <- function(alpha) {
  for (N in 1:200) if (!is.na(cvr_critical(N, alpha)$ne_critical)) return(as.integer(N))
  NA_integer_
}

# ---- .run() ------------------------------------------------------------------

.vi_run <- function(self, type, checkpoint = NULL) {
  opts <- self$options; R <- self$results

  if (length(opts$raters) == 0) {                     # empty state: show how-to help
    R$notes$setVisible(TRUE)
    R$notes$setContent(.vi_welcome(type))
    return(invisible())
  }

  if (type != "cvr" && length(opts$raters) < 2)        # an index needs at least two raters
    jmvcore::reject(paste0("At least 2 ", if (type == "cvi") "experts" else "raters",
                           " are needed (", if (type == "cvi") "6\u201310 experts" else "at least 10 raters",
                           " are recommended)."), code = "")
  if (type != "cvr" && length(opts$round2) == 1)       # ... in round 2 as well
    jmvcore::reject("Round 2 needs at least 2 raters as well.", code = "")

  d <- .vi_read(self, type)
  x <- .vi_engine(type, opts, d$m, d$labels)
  N <- x$N

  # small-panel warnings as a jamovi Notice (round 1, and round 2 when used)
  .small_note <- function(N, alpha) {
    if (type == "cvi" && N < 6) return("Fewer than 6 experts: with 3\u20135 experts every item needs I-CVI = 1.00. Yusoff (2019) recommends 6\u201310 experts.")
    if (type == "fvi" && N < 10) return("Fewer than 10 raters: Yusoff (2019) recommends at least 10 raters from the target population.")
    if (type == "cvr" && is.na(cvr_critical(N, alpha)$ne_critical))
      return(paste0("With fewer than ", .vi_min_panel(alpha), " experts no item can reach significance, even with unanimous agreement."))
    NULL
  }
  alpha <- if (type == "cvr") opts$alpha else 0.05
  note <- .small_note(N, alpha)
  if (!is.null(note))
    R$insert(1, jmvcore::Notice$new(opts, name = ".smallPanel", type = jmvcore::NoticeType$WARNING, content = note))
  N2 <- length(opts$round2)
  if (N2 > 0) {
    note2 <- .small_note(N2, alpha)
    if (!is.null(note2))
      R$insert(1, jmvcore::Notice$new(opts, name = ".smallPanel2", type = jmvcore::NoticeType$WARNING,
                                      content = paste0("Round 2: ", note2)))
  }

  ex <- .vi_extras(type, opts, x, d$m, checkpoint)
  if (opts$ci) { x$items$Lower <- ex$itemCI[, 1]; x$items$Upper <- ex$itemCI[, 2] }   # whiskers on the item chart

  .vi_fill_scale(R, type, opts, x, ex)
  .vi_fill_items(R, type, opts, x, ex)
  if (opts$gwet) .vi_fill_agreement(R, ex)
  if (!is.null(d$sub)) .vi_fill_subscales(R, type, opts, d, checkpoint)
  x2 <- if (!is.null(d$m2)) .vi_fill_rounds(R, type, opts, x, d) else NULL
  if (opts$plan) .vi_fill_planning(R, type, opts, N)
  .vi_text(R, type, opts, x, ex, x2)

  # charts: store the result; size by number of items/raters
  K <- x$K
  R$plotItems$setState(x); R$plotItems$setSize(600, 110 + 26 * K)
  R$plotDonut$setState(x)
  R$plotRaters$setState(x); R$plotRaters$setSize(max(620, min(900, 160 + 40 * N)), 360)
  R$plotDist$setState(x); R$plotDist$setSize(600, 140 + 26 * K)
}

# ---- plots: jamovi's theme, no duplicated title ------------------------------

.vi_render <- function(image, ggtheme) {
  x <- image$state
  if (is.null(x)) return(FALSE)
  blank <- ggplot2::element_blank()
  # Take only the visual style (fonts, background, grid) from jamovi's theme.
  # Its colour scales are dropped so the decision colours (retain / revise /
  # eliminate) and the rating colours always keep their meaning.
  parts <- if (inherits(ggtheme, "theme")) list(ggtheme) else as.list(ggtheme)
  ggtheme <- Filter(function(e) inherits(e, "theme"), parts)
  g <- switch(image$name,
    plotItems = .plot_items(x) + ggtheme +
      ggplot2::theme(legend.position = "top", legend.justification = "left", legend.title = blank,
                     panel.grid.major.y = blank, panel.grid.minor = blank),
    plotRaters = {
      gg <- .plot_raters(x) + ggtheme + ggplot2::theme(panel.grid.major.x = blank, panel.grid.minor = blank)
      if (x$N > 6) gg <- gg + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = if (x$N > 20) 90 else 45,
                                                                                 hjust = 1, vjust = if (x$N > 20) 0.5 else 1))
      gg
    },
    plotDist = .plot_dist(x) + ggtheme +
      ggplot2::theme(legend.position = "top", legend.justification = "left", legend.title = blank,
                     panel.grid.major.y = blank, panel.grid.minor = blank),
    plotDonut = .plot_donut(x) + ggtheme +
      ggplot2::theme(axis.title = blank, axis.title.x = blank, axis.title.y = blank,
                     axis.text = blank, axis.text.x = blank, axis.text.y = blank,
                     axis.ticks = blank, axis.ticks.x = blank, axis.ticks.y = blank,
                     axis.line = blank, axis.line.x = blank, axis.line.y = blank,
                     panel.grid = blank, panel.border = blank, panel.background = blank,
                     legend.position = "left", legend.title = blank,
                     legend.box.spacing = ggplot2::unit(70, "pt"), plot.margin = ggplot2::margin(10, 80, 10, 10)))
  g <- g + ggplot2::labs(title = NULL) + ggplot2::theme(plot.title.position = "plot")
  # Wrap long subtitles so they never run off the edge of the image.
  st <- g$labels$subtitle
  if (is.character(st) && length(st) == 1)
    g$labels$subtitle <- paste(strwrap(st, width = max(40, floor(image$width / 8.5))), collapse = "\n")
  print(g)
  TRUE
}

utils::globalVariables(c("value", "item", "decision", "lab", "hj", "n", "rater", "p", "rating", "ink", "lo", "hi", "labx"))
