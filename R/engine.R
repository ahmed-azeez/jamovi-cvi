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

.vi_refs <- function(type) {
  r <- c(
    yusoffCvi = "Yusoff MSB (2019). ABC of content validation and content validity index calculation. <i>Education in Medicine Journal</i>, 11(2), 49&ndash;54. doi:10.21315/eimj2019.11.2.6",
    yusoffFvi = "Yusoff MSB (2019). ABC of response process validation and face validity index calculation. <i>Education in Medicine Journal</i>, 11(3), 55&ndash;61. doi:10.21315/eimj2019.11.3.6",
    lynn = "Lynn MR (1986). Determination and quantification of content validity. <i>Nursing Research</i>, 35(6), 382&ndash;385. doi:10.1097/00006199-198611000-00017",
    polit06 = "Polit DF, Beck CT (2006). The content validity index: are you sure you know what's being reported? <i>Research in Nursing &amp; Health</i>, 29(5), 489&ndash;497. doi:10.1002/nur.20147",
    polit07 = "Polit DF, Beck CT, Owen SV (2007). Is the CVI an acceptable indicator of content validity? <i>Research in Nursing &amp; Health</i>, 30(4), 459&ndash;467. doi:10.1002/nur.20199",
    zaman = "Zamanzadeh V, et al. (2015). Design and implementation content validity study. <i>Journal of Caring Sciences</i>, 4(2), 165&ndash;178. doi:10.15171/jcs.2015.017",
    lawshe = "Lawshe CH (1975). A quantitative approach to content validity. <i>Personnel Psychology</i>, 28(4), 563&ndash;575. doi:10.1111/j.1744-6570.1975.tb01393.x",
    ayre = "Ayre C, Scally AJ (2014). Critical values for Lawshe's content validity ratio. <i>Measurement and Evaluation in Counseling and Development</i>, 47(1), 79&ndash;86. doi:10.1177/0748175613513808",
    module = "Azeez A (2026). <i>cvi: Content Validity Index, Face Validity Index and Content Validity Ratio</i> [jamovi module]. https://github.com/ahmed-azeez/validityindex")
  use <- switch(type, cvi = c("yusoffCvi", "lynn", "polit06", "polit07", "zaman", "module"),
                fvi = c("yusoffFvi", "polit06", "zaman", "module"), cvr = c("lawshe", "ayre", "module"))
  paste0("<ol style='font-size:90%'>", paste0("<li>", r[use], "</li>", collapse = ""), "</ol>")
}

.vi_run <- function(self, type) {
  opts <- self$options
  R <- self$results
  R$refs$setContent(.vi_refs(type))

  if (length(opts$raters) == 0) {
    R$notes$setVisible(TRUE)
    R$notes$setContent(.vi_welcome(type))
    return(invisible())
  }

  data <- self$data
  m <- do.call(cbind, lapply(opts$raters, function(v) suppressWarnings(as.numeric(as.character(data[[v]])))))
  colnames(m) <- opts$raters
  labels <- if (!is.null(opts$label)) as.character(data[[opts$label]]) else paste("Item", seq_len(nrow(m)))
  bad_lab <- is.na(labels) | labels == ""
  labels[bad_lab] <- paste("Item", which(bad_lab))

  keep <- rowSums(!is.na(m)) > 0                  # ignore completely empty rows
  m <- m[keep, , drop = FALSE]
  labels <- labels[keep]
  rownames(m) <- labels
  if (nrow(m) == 0) jmvcore::reject("The selected columns contain no ratings.", code = "")

  maxv <- if (type == "cvr") 3 else 4
  if (anyNA(m)) {
    w <- which(is.na(m), arr.ind = TRUE)
    where <- paste0(labels[w[, 1]], " (", colnames(m)[w[, 2]], ")")
    jmvcore::reject(paste0(sum(is.na(m)), " rating(s) missing or not a number, e.g. ",
                           paste(utils::head(where, 4), collapse = ", "),
                           ". Every rater must rate every item."), code = "")
  }
  if (any(m != round(m) | m < 1 | m > maxv)) {
    w <- which(m != round(m) | m < 1 | m > maxv, arr.ind = TRUE)[1, ]
    jmvcore::reject(paste0("Ratings must be whole numbers from 1 to ", maxv, ". Found ", m[w[1], w[2]],
                           " for ", labels[w[1]], " (", colnames(m)[w[2]], ")."), code = "")
  }

  p <- list(m = m, labels = labels, raters = colnames(m))
  if (type == "cvr") {
    x <- .cvr_engine(p, opts$alpha)
  } else {
    cut <- switch(opts$cutoff, auto = "auto", c078 = 0.78, c080 = 0.80, c083 = if (type == "fvi") "auto" else 0.83, c100 = 1)
    x <- suppressMessages(.agree_index(p, type, cut))
  }
  L <- .labels(type); s <- x$summary; N <- x$N; K <- x$K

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
    tab$addRow("mean", list(measure = "Mean CVR (all items)", value = s$mean_cvr, benchmark = "", status = ""))
    tab$addRow("law", list(measure = "Lawshe's CVI (retained items)", value = s$lawshe_cvi, benchmark = "", status = ""))
    tab$setNote("exact", paste0("Critical value from the exact one-tailed binomial test, \u03b1 = ", opts$alpha, " (Ayre & Scally, 2014)."))
  } else {
    tab$addRow("ave", list(measure = L$AVE, value = s$ave, benchmark = "\u2265 0.90",
                           status = if (round(s$ave, 2) >= 0.90) "Excellent" else "Below benchmark"))
    tab$addRow("ua", list(measure = L$UA, value = s$ua, benchmark = "\u2265 0.80",
                          status = if (round(s$ua, 2) >= 0.80) "Acceptable" else "Below benchmark"))
    tab$addRow("cut", list(measure = paste(L$I, "cut-off used"), value = x$cutoff, benchmark = "",
                           status = switch(x$cutoff_note, "set by user" = "chosen by you", "default" = "stricter of the two published criteria", x$cutoff_note)))
  }
  tab$addRow("ret", list(measure = "Items retained", value = s$retained / K, benchmark = "",
                         status = paste0(s$retained, " of ", K, " (revise ", s$revise, ", eliminate ", s$eliminate, ")")))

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
    R$items$addRow(rowKey = i, values = row)
  }
  R$items$setNote("rule", if (type == "cvr")
    "Retain: CVR reaches the critical value. Revise: 0 < CVR < critical value. Eliminate: CVR \u2264 0." else
    paste0("Retain: ", L$I, " \u2265 ", .f2(x$cutoff), ". Revise: 0.70 to below the cut-off. Eliminate: < 0.70 (Zamanzadeh et al., 2015).",
           if (type == "cvi") " \u03ba* = modified kappa (Polit et al., 2007): > 0.74 excellent, 0.60\u20130.74 good, 0.40\u20130.59 fair." else ""))

  # interpretation and reporting text
  R$interp$setContent(paste0("<ul>", paste0("<li>", .vi_html(.interpret(x)), "</li>", collapse = ""), "</ul>"))
  rep <- strsplit(report(x, print = FALSE), "\n\n", fixed = TRUE)[[1]]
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
