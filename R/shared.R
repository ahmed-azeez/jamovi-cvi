# Copied unchanged from the 'cvi' R package (github.com/ahmed-azeez/validityindex)
# so that jamovi and R give identical results.

.agree_index <- function(p, type, cutoff) {
  m <- p$m; N <- ncol(m); K <- nrow(m)
  if (identical(cutoff, "auto")) {
    cut <- if (type == "cvi") cvi_cutoff(N) else 0.83
    cut_note <- if (type == "cvi") paste0("automatic for ", N, " experts") else "default"
  } else {
    cut <- as.numeric(cutoff)
    if (is.na(cut) || cut <= 0 || cut > 1) stop("`cutoff` must be \"auto\" or a number between 0 and 1.", call. = FALSE)
    cut_note <- "set by user"
  }
  agree <- rowSums(m >= 3)
  value <- agree / N
  ua <- as.integer(agree == N)
  pc <- choose(N, agree) * 0.5^N
  kappa <- (value - pc) / (1 - pc)
  v2 <- round(value + 1e-9, 2)
  dec <- ifelse(!is.na(cut) & v2 >= cut, "Retain", ifelse(v2 >= 0.70, "Revise", "Eliminate"))
  items <- data.frame(Item = p$labels, Agree = agree, N = N, Index = value,
                      Pc = pc, Kappa = kappa, Kappa_rating = kappa_rating(kappa),
                      UA = ua, Decision = dec, stringsAsFactors = FALSE)
  names(items)[4] <- if (type == "cvi") "I_CVI" else "I_FVI"
  if (type == "fvi") items$Pc <- items$Kappa <- items$Kappa_rating <- NULL
  if (N < 2 && type == "cvi") warning("A CVI needs at least 2 experts; 6-10 are recommended.", call. = FALSE)
  if (N < 10 && type == "fvi") message("Note: at least 10 raters are recommended for face validity (Yusoff, 2019).")
  res <- list(type = type, items = items, ratings = m, N = N, K = K,
              cutoff = cut, cutoff_note = cut_note,
              summary = list(ave = mean(value), ua = mean(ua),
                             ave_by_rater = mean(colMeans(m >= 3)),
                             retained = sum(dec == "Retain"),
                             revise = sum(dec == "Revise"),
                             eliminate = sum(dec == "Eliminate"),
                             kappa_excellent = if (type == "cvi") sum(kappa > 0.74) else NA),
              rater_prop = colMeans(m >= 3))
  class(res) <- "validity_index"
  res
}

cvi_cutoff <- function(n) {
  vapply(n, function(k) {
    if (k < 2) NA_real_ else if (k == 2) 0.80 else if (k <= 5) 1 else if (k <= 8) 0.83 else 0.78
  }, numeric(1))
}

cvr_critical <- function(n, alpha = 0.05) {
  rows <- lapply(n, function(N) {
    ne <- NA_integer_; p <- NA_real_
    if (N >= 1) for (k in seq(floor(N / 2) + 1, N)) {
      pk <- stats::pbinom(k - 1, N, 0.5, lower.tail = FALSE)
      if (pk <= alpha + 1e-12) { ne <- k; p <- pk; break }
    }
    data.frame(N = N, ne_critical = ne,
               cvr_critical = if (is.na(ne)) NA_real_ else (ne - N / 2) / (N / 2),
               p_value = p)
  })
  do.call(rbind, rows)
}

kappa_rating <- function(kappa) {
  ifelse(kappa > 0.74, "Excellent", ifelse(kappa >= 0.60, "Good",
         ifelse(kappa >= 0.40, "Fair", "Poor")))
}

.f2 <- function(x) { r <- round(x + sign(x) * 1e-9, 2); r[!is.na(r) & r == 0] <- 0; ifelse(is.na(x), "-", formatC(r, format = "f", digits = 2)) }

.f3 <- function(x) ifelse(is.na(x), "-", formatC(x, format = "f", digits = 3))

.labels <- function(type) {
  switch(type,
    cvi = list(name = "Content Validity Index (CVI)", I = "I-CVI", AVE = "S-CVI/Ave",
               UA = "S-CVI/UA", rater = "expert", raters = "experts"),
    fvi = list(name = "Face Validity Index (FVI)", I = "I-FVI", AVE = "S-FVI/Ave",
               UA = "S-FVI/UA", rater = "rater", raters = "raters"),
    cvr = list(name = "Content Validity Ratio (CVR, Lawshe)", I = "CVR",
               rater = "expert", raters = "experts"))
}

.list_items <- function(x, n = 6) {
  if (length(x) <= n) paste(x, collapse = ", ") else
    paste0(paste(x[seq_len(n)], collapse = ", "), " and ", length(x) - n, " more")
}

.interpret <- function(x) {
  L <- .labels(x$type); it <- x$items; s <- x$summary; out <- character(0)
  rv <- it$Item[it$Decision == "Revise"]; el <- it$Item[it$Decision == "Eliminate"]
  if (x$type == "cvr") {
    cr <- x$critical
    if (is.na(cr$ne_critical)) {
      out <- c(out, paste0("With ", x$N, " experts no item can reach significance; use at least 5 experts."))
    } else {
      out <- c(out, paste0("An item is retained when at least ", cr$ne_critical, " of ", x$N,
                           " experts rate it essential (CVR >= ", .f3(cr$cvr_critical), ")."))
    }
    if (s$retained == x$K) out <- c(out, "All items reached the critical value.")
    if (length(rv)) out <- c(out, paste0("Revise (positive but not significant CVR): ", .list_items(rv), "."))
    if (length(el)) out <- c(out, paste0("Eliminate (CVR <= 0): ", .list_items(el), "."))
    if (!is.na(s$lawshe_cvi)) out <- c(out, paste0("Lawshe's CVI (mean CVR of retained items) = ", .f2(s$lawshe_cvi), "."))
    return(out)
  }
  if (s$retained == x$K) {
    out <- c(out, paste0("All ", x$K, " items meet the ", L$I, " cut-off of ", .f2(x$cutoff), "."))
  }
  if (length(rv)) out <- c(out, paste0("Revise (", L$I, " from 0.70 to below the cut-off): ", .list_items(rv), "."))
  if (length(el)) out <- c(out, paste0("Eliminate or rewrite (", L$I, " below 0.70): ", .list_items(el), "."))
  ave_ok <- round(s$ave, 2) >= 0.90; ua_ok <- round(s$ua, 2) >= 0.80
  out <- c(out, paste0(L$AVE, " = ", .f2(s$ave),
                       if (ave_ok) " meets the 0.90 benchmark (excellent)." else " is below the 0.90 benchmark."))
  out <- c(out, paste0(L$UA, " = ", .f2(s$ua),
                       if (ua_ok) " meets the 0.80 benchmark." else
                         if (x$N >= 10 && ave_ok) paste0(" is below 0.80; with ", x$N, " ", L$raters,
                           " this strict index is expected to be lower, so rely on ", L$AVE, ".") else
                           " is below 0.80; check items without full agreement."))
  if (x$type == "cvi") {
    poor <- it$Item[it$Kappa < 0.60]
    out <- c(out, if (length(poor)) paste0("Modified kappa below 0.60 (fair/poor): ", .list_items(poor), ".") else
      paste0("All items have modified kappa >= 0.60; ", s$kappa_excellent, " of ", x$K, " are excellent (> 0.74)."))
  }
  rp <- x$rater_prop
  if (max(rp) - min(rp) >= 0.4) out <- c(out, paste0("Raters differ a lot (", .f2(min(rp)), " to ", .f2(max(rp)),
                                                     " of items rated positively); check that every rater understood the scale."))
  out
}

.col_dec <- c(Retain = "#0aac23", Revise = "#f2a600", Eliminate = "#dc3c3d")

.col_r4 <- c("#d2550f", "#f6b18c", "#84b9f3", "#1b64be")

.col_r3 <- c("#d2550f", "#c3c8cf", "#1b64be")

.accent <- "#1b64be"

.theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.subtitle = ggplot2::element_text(colour = "grey35"),
                   panel.grid.minor = ggplot2::element_blank(),
                   legend.position = "top", legend.justification = "left",
                   plot.title.position = "plot")
}

.plot_items <- function(x) {
  L <- .labels(x$type); it <- x$items
  val <- if (x$type == "cvr") it$CVR else it[[4]]
  hasci <- !is.null(it$Lower)
  d <- data.frame(item = factor(it$Item, levels = rev(unique(it$Item))), value = val,
                  decision = factor(it$Decision, levels = names(.col_dec)),
                  lab = .f2(val), hj = ifelse(val < 0, 1.2, -0.2))
  # value labels sit just beyond the bar, or beyond the CI whisker when intervals are shown
  d$labx <- val
  if (hasci) { d$lo <- it$Lower; d$hi <- it$Upper; d$labx <- ifelse(val < 0, d$lo, d$hi) }
  cut <- if (x$type == "cvr") x$critical$cvr_critical else x$cutoff
  lims <- if (x$type == "cvr") c(-1.2, 1.2) else c(0, if (hasci) 1.18 else 1.12)
  g <- ggplot2::ggplot(d, ggplot2::aes(x = value, y = item, fill = decision)) +
    ggplot2::geom_col(width = 0.62)
  if (hasci) g <- g + ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.3,
                                             colour = "grey25", orientation = "y")
  g <- g +
    ggplot2::geom_text(ggplot2::aes(x = labx, label = lab, hjust = hj), size = 3.4, fontface = "bold") +
    ggplot2::scale_fill_manual(values = .col_dec, drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(limits = lims, breaks = if (x$type == "cvr") seq(-1, 1, .5) else seq(0, 1, .2)) +
    ggplot2::labs(title = paste0(L$I, " by item"), x = L$I, y = NULL,
                  subtitle = paste0("N = ", x$N, " ", L$raters,
                                    if (!is.na(cut)) paste0("; dashed line = ",
                                      if (x$type == "cvr") "critical CVR " else "cut-off ",
                                      if (x$type == "cvr") .f3(cut) else .f2(cut)) else "",
                                    if (hasci) "; whiskers = confidence interval" else "")) +
    .theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  if (x$type == "cvr") g <- g + ggplot2::geom_vline(xintercept = 0, colour = "grey55")
  if (!is.na(cut)) g <- g + ggplot2::geom_vline(xintercept = cut, linetype = "dashed", linewidth = 0.7)
  g
}

.plot_donut <- function(x) {
  L <- .labels(x$type)
  n <- table(factor(x$items$Decision, levels = names(.col_dec)))
  d <- data.frame(decision = factor(names(n), levels = names(.col_dec)), n = as.numeric(n))
  d <- d[d$n > 0, ]
  d$pct <- d$n / sum(d$n)
  d$lab <- paste0(d$n, " (", formatC(100 * d$pct, format = "f", digits = 2), "%)")
  # angle of each slice's middle: stacking starts with the last level at 12 o'clock and runs anticlockwise
  ord <- rev(seq_len(nrow(d)))
  mid <- numeric(nrow(d)); acc <- 0
  for (k in ord) { mid[k] <- acc + d$pct[k] / 2; acc <- acc + d$pct[k] }
  side <- sin(2 * pi * mid)            # > 0: left half of the circle
  d$hj <- ifelse(side > 0.2, 1, ifelse(side < -0.2, 0, 0.5))
  key <- if (x$type == "cvr") c(Retain = "Retain (significant CVR)", Revise = "Revise (0 < CVR < critical)",
                                Eliminate = "Eliminate (CVR \u2264 0)") else
    c(Retain = paste0("Retain (\u2265 ", .f2(x$cutoff), ")"), Revise = "Revise (0.70 to cut-off)",
      Eliminate = "Eliminate (< 0.70)")
  ggplot2::ggplot(d, ggplot2::aes(x = 2, y = n, fill = decision)) +
    ggplot2::geom_col(width = 1, colour = "white", linewidth = 1.2) +
    ggplot2::geom_text(ggplot2::aes(x = 2.75, label = lab, hjust = hj), position = ggplot2::position_stack(vjust = 0.5),
                       size = 3.8, fontface = "bold") +
    ggplot2::annotate("text", x = 0.5, y = 0, label = paste0(x$K, "\nitems"), size = 5, fontface = "bold",
                      lineheight = 0.9) +
    ggplot2::coord_polar(theta = "y", direction = -1, clip = "off") +
    ggplot2::scale_x_continuous(limits = c(0.5, 2.9)) +
    ggplot2::scale_fill_manual(values = .col_dec, labels = key, drop = FALSE, name = NULL) +
    ggplot2::labs(title = "Items by decision", subtitle = paste0(L$I, ", N = ", x$N, " ", L$raters)) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.subtitle = ggplot2::element_text(colour = "grey35"),
                   legend.position = "left", legend.box.spacing = ggplot2::unit(70, "pt"),
                   plot.margin = ggplot2::margin(10, 80, 10, 10))
}

.plot_raters <- function(x) {
  L <- .labels(x$type)
  d <- data.frame(rater = factor(names(x$rater_prop), levels = names(x$rater_prop)), p = x$rater_prop)
  mn <- mean(d$p)
  g <- ggplot2::ggplot(d, ggplot2::aes(x = rater, y = p)) +
    ggplot2::geom_col(fill = .accent, width = 0.62) +
    ggplot2::geom_hline(yintercept = mn, linetype = "dashed", linewidth = 0.7) +
    ggplot2::scale_y_continuous(limits = c(0, 1.08), breaks = seq(0, 1, .25)) +
    ggplot2::labs(title = paste0("Rater profile"), x = NULL,
                  y = if (x$type == "cvr") "Proportion rated essential" else "Proportion rated 3 or 4",
                  subtitle = paste0("Share of the ", x$K, " items each ", L$rater, " rated positively; dashed line = mean ", .f2(mn))) +
    .theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  if (x$N <= 25) g <- g + ggplot2::geom_text(ggplot2::aes(label = .f2(p)), vjust = -0.4, size = 3)
  if (x$N > 6) g <- g + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = if (x$N > 20) 90 else 45,
                                                                              hjust = 1, vjust = if (x$N > 20) 0.5 else 1))
  g
}

.plot_dist <- function(x) {
  m <- x$ratings
  sc <- if (x$type == "cvr") c("1 = Not necessary", "2 = Useful, not essential", "3 = Essential") else
    if (x$type == "cvi") c("1 = Not relevant", "2 = Somewhat relevant", "3 = Quite relevant", "4 = Highly relevant") else
      c("1 = Not clear", "2 = Somewhat clear", "3 = Quite clear", "4 = Highly clear")
  cols <- if (x$type == "cvr") .col_r3 else .col_r4
  names(cols) <- sc
  d <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
    data.frame(item = rownames(m)[i], rating = factor(sc[seq_along(sc)], levels = sc),
               n = vapply(seq_along(sc), function(k) sum(m[i, ] == k), numeric(1)))
  }))
  d$item <- factor(d$item, levels = rev(unique(rownames(m))))
  d <- d[d$n > 0, ]
  dark <- sc[c(1, length(sc))]
  d$ink <- d$rating %in% dark
  ggplot2::ggplot(d, ggplot2::aes(x = n, y = item, fill = rating, group = rating)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE), width = 0.65, colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = n, colour = ink),
                       position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE), size = 3.2, fontface = "bold",
                       show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey10"), guide = "none") +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.03)),
                                breaks = function(l) unique(round(pretty(l)))) +
    ggplot2::labs(title = "Rating distribution", subtitle = paste0("Number of ", .labels(x$type)$raters,
                                                                  " choosing each scale point"),
                  x = paste0("Number of ", .labels(x$type)$raters), y = NULL) +
    .theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank()) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = if (length(sc) == 4) 2 else 1))
}

report <- function(x, print = TRUE) {
  stopifnot(inherits(x, "validity_index"))
  it <- x$items; s <- x$summary; N <- x$N; K <- x$K
  flag <- it$Item[it$Decision != "Retain"]
  fl <- if (length(flag)) paste0(" The following ", if (length(flag) > 1) "items fell" else "item fell",
                                 " below the criterion and ", if (length(flag) > 1) "were" else "was",
                                 " [revised/removed]: ", paste(flag, collapse = ", "), ".") else ""
  pkg <- "the cvijamovi module for jamovi (Azeez, 2026)"
  rng <- function(v) paste0(.f2(min(v)), " to ", .f2(max(v)))
  txt <- switch(x$type,
    cvi = c(
      paste0("Methods: Content validity was evaluated by a panel of ", N, " experts, who independently rated the relevance of each of the ", K,
             " items on a 4-point scale (1 = not relevant, 2 = somewhat relevant, 3 = quite relevant, 4 = highly relevant). Ratings of 3 or 4 were recoded as 1 and ratings of 1 or 2 as 0. The item-level content validity index (I-CVI) and the scale-level indices based on the averaging method (S-CVI/Ave) and the universal agreement method (S-CVI/UA) were calculated following Yusoff (2019), and a modified kappa statistic was computed for each item to adjust for chance agreement (Polit et al., 2007). Items were considered acceptable when I-CVI >= ",
             .f2(x$cutoff), " for a panel of ", N, " experts; S-CVI/Ave >= 0.90 and S-CVI/UA >= 0.80 indicated acceptable scale-level content validity (Polit & Beck, 2006). Analyses were performed with ", pkg, "."),
      paste0("Results: I-CVI values ranged from ", rng(it$I_CVI), ", and ", s$retained, " of ", K, " items met the acceptance criterion.", fl,
             " Modified kappa values ranged from ", rng(it$Kappa), ", with ", s$kappa_excellent, " items rated excellent (kappa > 0.74). The S-CVI/Ave was ",
             .f2(s$ave), " and the S-CVI/UA was ", .f2(s$ua), ".")),
    fvi = c(
      paste0("Methods: Response process (face) validity was evaluated by ", N, " raters from the target population, who independently rated the clarity and comprehension of each of the ", K,
             " items on a 4-point scale (1 = not clear and understandable to 4 = highly clear and understandable). Ratings of 3 or 4 were recoded as 1 and ratings of 1 or 2 as 0. The item-level face validity index (I-FVI) and the scale-level indices based on the averaging (S-FVI/Ave) and universal agreement (S-FVI/UA) methods were calculated following Yusoff (2019). An I-FVI >= ",
             .f2(x$cutoff), " was considered acceptable. Analyses were performed with ", pkg, "."),
      paste0("Results: I-FVI values ranged from ", rng(it$I_FVI), ", and ", s$retained, " of ", K, " items met the acceptance criterion.", fl,
             " The S-FVI/Ave was ", .f2(s$ave), " and the S-FVI/UA was ", .f2(s$ua), ".")),
    cvr = {
      cr <- x$critical
      c(paste0("Methods: Content validity was assessed using Lawshe's (1975) content validity ratio. A panel of ", N, " experts rated each of the ", K,
               " items as essential, useful but not essential, or not necessary. The CVR was calculated for each item as CVR = (ne - N/2)/(N/2), where ne is the number of experts rating the item essential. Items were retained when the CVR reached the critical value derived from the exact one-tailed binomial distribution at alpha = ",
               x$alpha, " (Ayre & Scally, 2014)",
               if (!is.na(cr$ne_critical)) paste0(", which for ", N, " experts corresponds to ne >= ", cr$ne_critical, " (CVR >= ", .f3(cr$cvr_critical), ")") else "",
               ". Analyses were performed with ", pkg, "."),
        paste0("Results: Item CVR values ranged from ", rng(it$CVR), " (mean ", .f2(s$mean_cvr), "). ", s$retained, " of ", K,
               " items reached the critical value and were retained.", fl,
               if (!is.na(s$lawshe_cvi)) paste0(" The content validity index of the retained items (mean CVR) was ", .f2(s$lawshe_cvi), ".") else ""))
    })
  if (print) { cat("\n"); for (p in txt) cat(strwrap(p, width = 80), "", sep = "\n") }
  invisible(paste(txt, collapse = "\n\n"))
}

