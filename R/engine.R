# jamovi glue: reads the spreadsheet, runs the shared engine, fills results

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

.vi_welcome <- function(type) {
  scale <- switch(type,
    cvi = "1 = not relevant, 2 = somewhat relevant, 3 = quite relevant, 4 = highly relevant",
    fvi = "1 = not clear, 2 = somewhat clear, 3 = quite clear, 4 = highly clear and understandable",
    cvr = "1 = not necessary, 2 = useful but not essential, 3 = essential")
  who <- if (type == "fvi") "rater" else "expert"
  paste0("<p><b>How to use</b></p><ol>",
         "<li>Arrange the spreadsheet with <b>one row per item</b> and <b>one column per ", who, "</b>.</li>",
         "<li>Move the ", who, " columns into the <b>", if (type == "fvi") "Raters" else "Experts",
         "</b> box, and (optionally) the column with item names into <b>Item labels</b>.</li>",
         "<li>Ratings: ", scale, ".</li></ol>",
         "<p>Example data: open the menu &#9776; &rarr; Open &rarr; Data Library &rarr; <i>cvi</i>.</p>")
}

.vi_refs <- function(type, opts = list()) {
  r <- c(
    yusoffCvi = "Yusoff MSB (2019). ABC of content validation and content validity index calculation. <i>Education in Medicine Journal</i>, 11(2), 49&ndash;54. doi:10.21315/eimj2019.11.2.6",
    yusoffFvi = "Yusoff MSB (2019). ABC of response process validation and face validity index calculation. <i>Education in Medicine Journal</i>, 11(3), 55&ndash;61. doi:10.21315/eimj2019.11.3.6",
    lynn = "Lynn MR (1986). Determination and quantification of content validity. <i>Nursing Research</i>, 35(6), 382&ndash;385. doi:10.1097/00006199-198611000-00017",
    polit06 = "Polit DF, Beck CT (2006). The content validity index: are you sure you know what's being reported? <i>Research in Nursing &amp; Health</i>, 29(5), 489&ndash;497. doi:10.1002/nur.20147",
    polit07 = "Polit DF, Beck CT, Owen SV (2007). Is the CVI an acceptable indicator of content validity? <i>Research in Nursing &amp; Health</i>, 30(4), 459&ndash;467. doi:10.1002/nur.20199",
    zaman = "Zamanzadeh V, et al. (2015). Design and implementation content validity study. <i>Journal of Caring Sciences</i>, 4(2), 165&ndash;178. doi:10.15171/jcs.2015.017",
    lawshe = "Lawshe CH (1975). A quantitative approach to content validity. <i>Personnel Psychology</i>, 28(4), 563&ndash;575. doi:10.1111/j.1744-6570.1975.tb01393.x",
    ayre = "Ayre C, Scally AJ (2014). Critical values for Lawshe's content validity ratio. <i>Measurement and Evaluation in Counseling and Development</i>, 47(1), 79&ndash;86. doi:10.1177/0748175613513808",
    wilson = "Wilson EB (1927). Probable inference, the law of succession, and statistical inference. <i>Journal of the American Statistical Association</i>, 22(158), 209&ndash;212. doi:10.1080/01621459.1927.10502953",
    aiken = "Aiken LR (1985). Three coefficients for analyzing the reliability and validity of ratings. <i>Educational and Psychological Measurement</i>, 45(1), 131&ndash;142. doi:10.1177/0013164485451012",
    penfield = "Penfield RD, Giacobbi PR (2004). Applying a score confidence interval to Aiken's item content-relevance index. <i>Measurement in Physical Education and Exercise Science</i>, 8(4), 213&ndash;225. doi:10.1207/s15327841mpee0804_3",
    gwet = "Gwet KL (2008). Computing inter-rater reliability and its variance in the presence of high agreement. <i>British Journal of Mathematical and Statistical Psychology</i>, 61(1), 29&ndash;48. doi:10.1348/000711006X126600",
    landis = "Landis JR, Koch GG (1977). The measurement of observer agreement for categorical data. <i>Biometrics</i>, 33(1), 159&ndash;174. doi:10.2307/2529310",
    module = "Azeez A (2026). <i>cvi: Content Validity Index, Face Validity Index and Content Validity Ratio</i> [jamovi module]. https://github.com/ahmed-azeez/validityindex")
  use <- switch(type, cvi = c("yusoffCvi", "lynn", "polit06", "polit07", "zaman"),
                fvi = c("yusoffFvi", "polit06", "zaman"), cvr = c("lawshe", "ayre"))
  if (isTRUE(opts$ci)) use <- c(use, "wilson")
  if (isTRUE(opts$aiken)) use <- c(use, "aiken", "penfield")
  if (isTRUE(opts$gwet)) use <- c(use, "gwet", "landis")
  use <- c(use, "module")
  paste0("<ol style='font-size:90%'>", paste0("<li>", r[use], "</li>", collapse = ""), "</ol>")
}

.vi_run <- function(self, type) {
  opts <- self$options
  R <- self$results
  R$refs$setContent(.vi_refs(type, opts))

  if (length(opts$raters) == 0) {
    R$notes$setVisible(TRUE)
    R$notes$setContent(.vi_welcome(type))
    return(invisible())
  }

  data <- self$data
  maxv <- if (type == "cvr") 3 else 4
  level <- opts$ciWidth / 100
  ciTitle <- paste0(format(opts$ciWidth), "% CI")

  # read rater columns into a numeric matrix
  getm <- function(vars) {
    mm <- do.call(cbind, lapply(vars, function(v) suppressWarnings(as.numeric(as.character(data[[v]])))))
    colnames(mm) <- vars
    mm
  }
  check <- function(mm, labels, what) {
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

  m <- getm(opts$raters)
  labels <- if (!is.null(opts$label)) as.character(data[[opts$label]]) else paste("Item", seq_len(nrow(m)))
  bad_lab <- is.na(labels) | labels == ""
  labels[bad_lab] <- paste("Item", which(bad_lab))

  keep <- rowSums(!is.na(m)) > 0                  # ignore completely empty rows
  m <- m[keep, , drop = FALSE]
  labels <- labels[keep]
  rownames(m) <- labels
  if (nrow(m) == 0) jmvcore::reject("The selected columns contain no ratings.", code = "")
  check(m, labels, "")

  cut <- if (type == "cvr") NULL else
    switch(opts$cutoff, auto = "auto", c078 = 0.78, c080 = 0.80, c083 = if (type == "fvi") "auto" else 0.83, c100 = 1)
  engine <- function(mm, lab) {
    p <- list(m = mm, labels = lab, raters = colnames(mm))
    if (type == "cvr") .cvr_engine(p, opts$alpha) else suppressMessages(.agree_index(p, type, cut))
  }
  x <- engine(m, labels)
  L <- .labels(type); s <- x$summary; N <- x$N; K <- x$K
  idx <- if (type == "cvr") x$items$CVR else x$items[[4]]
  pos <- if (type == "cvr") 3 else c(3, 4)

  # optional extra statistics -------------------------------------------
  itemCI <- NULL; scaleCI <- NULL; aik <- NULL; agr <- NULL
  if (opts$ci) {
    w <- .wilson(if (type == "cvr") x$items$Essential else x$items$Agree, N, level)
    itemCI <- if (type == "cvr") 2 * w - 1 else w          # CVR = 2p - 1
    fmean <- if (type == "cvr") function(mm) mean((rowSums(mm == 3) - ncol(mm) / 2) / (ncol(mm) / 2)) else
      function(mm) mean(rowSums(mm >= 3) / ncol(mm))
    scaleCI <- if (K >= 2) .boot_items(m, fmean, level) else c(NA, NA)
    x$items$Lower <- itemCI[, 1]; x$items$Upper <- itemCI[, 2]   # drawn as whiskers in the item chart
  }
  if (opts$aiken) aik <- .aiken(m, maxv, level)
  if (opts$gwet) {
    d <- (m >= min(pos)) * 1
    a1 <- .gwet(d, 0:1); a2 <- .gwet(m, seq_len(maxv), "quadratic")
    agr <- list(pa = a1[["pa"]], ac1 = a1[["coef"]], ac2 = a2[["coef"]])
    if (opts$ci && K >= 2) {
      agr$ci1 <- .boot_items(m, function(mm) .gwet((mm >= min(pos)) * 1, 0:1)[["coef"]], level)
      agr$ci2 <- .boot_items(m, function(mm) .gwet(mm, seq_len(maxv), "quadratic")[["coef"]], level)
      agr$cip <- .boot_items(m, function(mm) .gwet((mm >= min(pos)) * 1, 0:1)[["pa"]], level)
    }
  }
  for (tn in c("scale", "items", "agreement", "subscales")) {
    tb <- R[[tn]]
    for (cn in c("lower", "upper")) try(tb$getColumn(cn)$setSuperTitle(ciTitle), silent = TRUE)
  }
  try({ for (cn in c("aikLower", "aikUpper")) R$items$getColumn(cn)$setSuperTitle(paste0("Aiken's V (", ciTitle, ")"))
        for (cn in c("aikV", "aikP")) R$items$getColumn(cn)$setSuperTitle(paste0("Aiken's V (", ciTitle, ")")) }, silent = TRUE)

  # notes for small panels
  note <- character(0)
  if (type == "cvi" && N < 6) note <- "Fewer than 6 experts: with 3&ndash;5 experts every item needs I-CVI = 1.00. Yusoff (2019) recommends 6&ndash;10 experts."
  if (type == "fvi" && N < 10) note <- "Fewer than 10 raters: Yusoff (2019) recommends at least 10 raters from the target population."
  if (type == "cvr" && is.na(x$critical$ne_critical)) note <- "With fewer than 5 experts no item can reach significance, even with unanimous agreement."
  if (length(note)) { R$notes$setVisible(TRUE); R$notes$setContent(paste0("<p><b>Note:</b> ", note, "</p>")) }

  # scale-level table
  tab <- R$scale
  if (type == "cvr") {
    cr <- x$critical
    tab$addRow("crit", list(measure = "Critical CVR", value = cr$cvr_critical, benchmark = "",
                            status = if (is.na(cr$ne_critical)) "not reachable" else
                              paste0("needs \u2265 ", cr$ne_critical, " of ", N, " 'essential'")))
    tab$addRow("mean", list(measure = "Mean CVR (all items)", value = s$mean_cvr, benchmark = "", status = "",
                            lower = if (opts$ci) scaleCI[1] else NA, upper = if (opts$ci) scaleCI[2] else NA))
    tab$addRow("law", list(measure = "Lawshe's CVI (retained items)", value = s$lawshe_cvi, benchmark = "", status = ""))
    tab$setNote("exact", paste0("Critical value from the exact one-tailed binomial test, \u03b1 = ", opts$alpha, " (Ayre & Scally, 2014)."))
  } else {
    tab$addRow("ave", list(measure = L$AVE, value = s$ave, benchmark = "\u2265 0.90",
                           status = if (round(s$ave, 2) >= 0.90) "Excellent" else "Below benchmark",
                           lower = if (opts$ci) scaleCI[1] else NA, upper = if (opts$ci) scaleCI[2] else NA))
    tab$addRow("ua", list(measure = L$UA, value = s$ua, benchmark = "\u2265 0.80",
                          status = if (round(s$ua, 2) >= 0.80) "Acceptable" else "Below benchmark"))
    tab$addRow("cut", list(measure = paste(L$I, "cut-off used"), value = x$cutoff, benchmark = "",
                           status = switch(x$cutoff_note, "set by user" = "chosen by you", "default" = "stricter of the two published criteria", x$cutoff_note)))
  }
  tab$addRow("ret", list(measure = "Items retained", value = s$retained / K, benchmark = "",
                         status = paste0(s$retained, " of ", K, " (revise ", s$revise, ", eliminate ", s$eliminate, ")")))
  if (opts$ci) tab$setNote("boot", paste0("CI for the scale average: percentile bootstrap over items (2,000 resamples, fixed seed)."))

  # item-level table
  it <- x$items
  for (i in seq_len(K)) {
    row <- list(item = it$Item[i], decision = it$Decision[i])
    if (type == "cvr") {
      row$agree <- paste0(it$Essential[i], "/", N); row$value <- it$CVR[i]
    } else {
      row$agree <- paste0(it$Agree[i], "/", N); row$value <- it[[4]][i]; row$ua <- it$UA[i]
      if (type == "cvi") { row$kappa <- if (abs(it$Kappa[i]) < 0.005) 0 else it$Kappa[i]; row$kappaRating <- it$Kappa_rating[i] }
    }
    if (opts$ci) { row$lower <- itemCI[i, 1]; row$upper <- itemCI[i, 2] }
    if (opts$aiken) { row$aikV <- aik$V[i]; row$aikLower <- aik$lower[i]; row$aikUpper <- aik$upper[i]; row$aikP <- aik$p[i] }
    R$items$addRow(rowKey = i, values = row)
  }
  R$items$setNote("rule", if (type == "cvr")
    "Retain: CVR reaches the critical value. Revise: 0 < CVR < critical value. Eliminate: CVR \u2264 0." else
    paste0("Retain: ", L$I, " \u2265 ", .f2(x$cutoff), ". Revise: 0.70 to below the cut-off. Eliminate: < 0.70 (Zamanzadeh et al., 2015).",
           if (type == "cvi") " \u03ba* = modified kappa (Polit et al., 2007): > 0.74 excellent, 0.60\u20130.74 good, 0.40\u20130.59 fair." else ""))
  if (opts$ci) R$items$setNote("ci", paste0(ciTitle, ": Wilson score interval", if (type == "cvr") " for the proportion rating 'essential', converted to the CVR scale" else "", " (Wilson, 1927)."))
  if (opts$aiken) R$items$setNote("aik", paste0("Aiken's V = \u03a3(rating \u2212 1) / [N(c \u2212 1)] on the ", maxv,
                                                "-point scale (Aiken, 1985); score CI (Penfield & Giacobbi, 2004); p = exact probability of a V this high if raters chose categories at random."))

  # panel agreement
  if (opts$gwet) {
    ag <- R$agreement
    ag$addRow("pa", list(measure = paste0("Percent agreement (", if (type == "cvr") "essential vs not" else "3\u20134 vs 1\u20132", ")"),
                         value = agr$pa, lower = if (!is.null(agr$cip)) agr$cip[1] else NA, upper = if (!is.null(agr$cip)) agr$cip[2] else NA, interp = ""))
    ag$addRow("ac1", list(measure = "Gwet's AC1 (dichotomised)", value = agr$ac1, interp = .landis(agr$ac1),
                          lower = if (!is.null(agr$ci1)) agr$ci1[1] else NA, upper = if (!is.null(agr$ci1)) agr$ci1[2] else NA))
    ag$addRow("ac2", list(measure = paste0("Gwet's AC2 (", maxv, "-point scale, quadratic weights)"), value = agr$ac2, interp = .landis(agr$ac2),
                          lower = if (!is.null(agr$ci2)) agr$ci2[1] else NA, upper = if (!is.null(agr$ci2)) agr$ci2[2] else NA))
    ag$setNote("gw", "Chance-corrected agreement among all raters across items (Gwet, 2008, 2014). Interpretation: Landis & Koch (1977) benchmarks. AC1 is robust to the high prevalence of positive ratings typical of expert panels.")
  }

  # subscales
  if (!is.null(opts$subscale)) {
    sub <- as.character(data[[opts$subscale]])[keep]
    sub[is.na(sub) | sub == ""] <- "(none)"
    st <- R$subscales
    for (lv in unique(sub)) {
      sel <- sub == lv
      xs <- engine(m[sel, , drop = FALSE], labels[sel])
      ss <- xs$summary
      row <- list(sub = lv, k = sum(sel), ret = paste0(ss$retained, " of ", sum(sel)))
      if (type == "cvr") { row$v1 <- ss$mean_cvr; row$v2 <- ss$lawshe_cvi } else {
        row$v1 <- ss$ave; row$v2 <- ss$ua
        if (opts$ci) { b <- if (sum(sel) >= 2) .boot_items(m[sel, , drop = FALSE], function(mm) mean(rowSums(mm >= 3) / ncol(mm)), level) else c(NA, NA)
                       row$lower <- b[1]; row$upper <- b[2] }
      }
      st$addRow(rowKey = lv, values = row)
    }
  }

  # round 2
  x2 <- NULL
  if (length(opts$round2) > 0) {
    m2 <- getm(opts$round2)[keep, , drop = FALSE]
    rownames(m2) <- labels
    check(m2, labels, "Round 2: ")
    x2 <- engine(m2, labels)
    idx2 <- if (type == "cvr") x2$items$CVR else x2$items[[4]]
    for (i in seq_len(K))
      R$rounds$addRow(rowKey = i, values = list(item = labels[i], r1 = idx[i], r2 = idx2[i], change = idx2[i] - idx[i],
                                                dec1 = x$items$Decision[i], dec2 = x2$items$Decision[i]))
    R$rounds$setNote("sc", if (type == "cvr")
      paste0("Mean CVR: round 1 = ", .f2(s$mean_cvr), " (N = ", N, "), round 2 = ", .f2(x2$summary$mean_cvr), " (N = ", x2$N, "). Items retained: ", s$retained, " \u2192 ", x2$summary$retained, ".") else
      paste0(L$AVE, ": round 1 = ", .f2(s$ave), " (N = ", N, "), round 2 = ", .f2(x2$summary$ave), " (N = ", x2$N, "). ",
             L$UA, ": ", .f2(s$ua), " \u2192 ", .f2(x2$summary$ua), ". Items retained: ", s$retained, " \u2192 ", x2$summary$retained, "."))
  }

  # panel-size planning
  if (opts$plan) {
    pn <- .plan_n(opts$planP, opts$planHW, level)
    z <- stats::qnorm(1 - (1 - level) / 2); pp <- opts$planP
    curhw <- z * sqrt(pp * (1 - pp) / N + z^2 / (4 * N^2)) / (1 + z^2 / N)
    pl <- R$planning
    pl$addRow("p", list(measure = paste("Expected proportion of raters agreeing"), value = .f2(pp)))
    pl$addRow("hw", list(measure = paste0("Desired half-width of the ", ciTitle), value = paste0("\u00b1 ", .f2(opts$planHW))))
    pl$addRow("nw", list(measure = "Raters needed (Wilson score interval)", value = as.character(pn[["wilson"]])))
    pl$addRow("nn", list(measure = "Raters needed (normal approximation)", value = as.character(pn[["wald"]])))
    pl$addRow("cur", list(measure = paste0("Half-width with your current panel (N = ", N, ")"), value = paste0("\u00b1 ", .f2(curhw))))
    if (type == "cvr") pl$addRow("cvr5", list(measure = "Minimum panel for any item to reach significance (\u03b1 = 0.05)", value = "5"))
    pl$setNote("pl", "Panel size needed to estimate an item-level proportion with the chosen precision. Conventional panels of 6\u201310 experts give wide intervals; this is why item decisions should combine the index with the panel's qualitative comments.")
  }

  # interpretation and reporting text ------------------------------------
  extra <- character(0)
  if (opts$ci) extra <- c(extra, paste0(ciTitle, " for ", if (type == "cvr") "mean CVR" else L$AVE, ": ", .f2(scaleCI[1]), " to ", .f2(scaleCI[2]),
                                        ". Item intervals are wide with small panels; items whose lower limit falls below the cut-off deserve a closer look."))
  if (opts$aiken) { ns <- labels[aik$p >= 0.05]
    extra <- c(extra, paste0("Aiken's V ranged from ", .f2(min(aik$V)), " to ", .f2(max(aik$V)), "; ",
                             if (length(ns)) paste0("not significant at 0.05: ", .list_items(ns), ".") else "all items significant at 0.05.")) }
  if (opts$gwet) extra <- c(extra, paste0("Panel agreement: Gwet's AC1 = ", .f2(agr$ac1), " (", tolower(.landis(agr$ac1)), "), AC2 = ", .f2(agr$ac2), " (", tolower(.landis(agr$ac2)), ")."))
  if (!is.null(x2)) extra <- c(extra, paste0("Round 2: ", x2$summary$retained, " of ", K, " items retained (round 1: ", s$retained, ")."))
  R$interp$setContent(paste0("<ul>", paste0("<li>", .vi_html(c(.interpret(x), extra)), "</li>", collapse = ""), "</ul>"))

  rep <- strsplit(report(x, print = FALSE), "\n\n", fixed = TRUE)[[1]]
  mAdd <- character(0); rAdd <- character(0)
  if (opts$ci) { mAdd <- c(mAdd, paste0(ciTitle, "s were computed for item-level indices with the Wilson score method (Wilson, 1927) and for the scale average by percentile bootstrap over items (2,000 resamples)."))
                 rAdd <- c(rAdd, paste0("The ", ciTitle, " for the ", if (type == "cvr") "mean CVR" else L$AVE, " was ", .f2(scaleCI[1]), " to ", .f2(scaleCI[2]), ".")) }
  if (opts$aiken) { mAdd <- c(mAdd, "Aiken's V was calculated for each item (Aiken, 1985), with score confidence intervals (Penfield & Giacobbi, 2004) and exact right-tailed p-values.")
                    rAdd <- c(rAdd, paste0("Aiken's V ranged from ", .f2(min(aik$V)), " to ", .f2(max(aik$V)), ", and ", sum(aik$p < 0.05), " of ", K, " items were significant at p < 0.05.")) }
  if (opts$gwet) { mAdd <- c(mAdd, "Overall chance-corrected agreement among raters was summarised with Gwet's AC1 (dichotomised ratings) and AC2 (quadratic weights) (Gwet, 2008).")
                   rAdd <- c(rAdd, paste0("Agreement among raters was ", tolower(.landis(agr$ac1)), " (AC1 = ", .f2(agr$ac1), "; AC2 = ", .f2(agr$ac2), ")."))}
  if (!is.null(x2)) { mAdd <- c(mAdd, "Items were rated in two rounds; round 2 followed revision of items flagged in round 1.")
                      rAdd <- c(rAdd, paste0("In round 2, ", x2$summary$retained, " of ", K, " items met the criterion (round 1: ", s$retained, ")",
                                             if (type == "cvr") paste0("; mean CVR changed from ", .f2(s$mean_cvr), " to ", .f2(x2$summary$mean_cvr)) else paste0("; ", L$AVE, " changed from ", .f2(s$ave), " to ", .f2(x2$summary$ave)), ".")) }
  if (length(mAdd)) rep[1] <- sub(" Analyses were performed", paste0(" ", paste(mAdd, collapse = " "), " Analyses were performed"), rep[1], fixed = TRUE)
  if (length(rAdd) && length(rep) >= 2) rep[2] <- paste(rep[2], paste(rAdd, collapse = " "))
  R$report$setContent(paste0(paste0("<p>", .vi_html(rep), "</p>", collapse = ""),
                             "<p style='color:#666;font-size:90%'>Edit to fit your study; complete the text in [square brackets].</p>"))

  # charts: store the result; size by number of items/raters
  R$plotItems$setState(x); R$plotItems$setSize(600, 130 + 26 * K)
  R$plotDonut$setState(x)
  R$plotRaters$setState(x); R$plotRaters$setSize(max(500, min(900, 160 + 40 * N)), 380)
  R$plotDist$setState(x); R$plotDist$setSize(600, 160 + 26 * K)
}


.vi_html <- function(txt) {
  txt <- gsub(">=", "\u2265", txt, fixed = TRUE)
  txt <- gsub("<=", "\u2264", txt, fixed = TRUE)
  txt <- gsub("&", "&amp;", txt, fixed = TRUE)
  txt <- gsub("<", "&lt;", txt, fixed = TRUE)
  gsub(">", "&gt;", txt, fixed = TRUE)
}

.vi_render <- function(image) {
  x <- image$state
  if (is.null(x)) return(FALSE)
  g <- switch(image$name, plotItems = .plot_items(x), plotDonut = .plot_donut(x),
              plotRaters = .plot_raters(x), plotDist = .plot_dist(x))
  print(g)
  TRUE
}

utils::globalVariables(c("value", "item", "decision", "lab", "hj", "n", "rater", "p", "rating", "ink"))
