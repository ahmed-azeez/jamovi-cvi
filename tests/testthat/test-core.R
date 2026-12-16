# Core calculations, checked against published values and independent methods.
`%:::%` <- function(pkg, fun) get(fun, envir = asNamespace(pkg))
ns <- function(f) "cvijamovi" %:::% f

# 12 items x 10 raters with the agreement pattern of Yusoff (2019), Table 3:
# Q2 rated not relevant by one expert, Q3 by all experts.
yusoff <- function() {
  m <- t(sapply(0:11, function(i) {
    r <- ifelse(((i + 0:9) %% 3) == 0, 3, 4)
    if (i == 1) r[2] <- 2
    if (i == 2) r <- ifelse((0:9) %% 2 == 1, 1, 2)
    r
  }))
  dimnames(m) <- list(paste0("Q", 1:12), paste0("E", 1:10))
  m
}
agree <- function(m, type, cut = "auto")
  ns(".agree_index")(list(m = m, labels = rownames(m), raters = colnames(m)), type, cut)

test_that("CVI and FVI reproduce Yusoff (2019): S-Ave = 0.91, S-UA = 0.83", {
  for (type in c("cvi", "fvi")) {
    x <- agree(yusoff(), type)
    expect_equal(round(x$summary$ave, 2), 0.91)
    expect_equal(round(x$summary$ua, 2), 0.83)
    expect_equal(x$summary$ave, x$summary$ave_by_rater)       # both averaging routes agree
  }
})

test_that("I-CVI cut-offs follow panel size (Lynn, 1986; Polit et al., 2007; Davis, 1992)", {
  expect_equal(ns("cvi_cutoff")(c(1, 2, 3, 5, 6, 8, 9, 20)), c(NA, 0.80, 1, 1, 0.83, 0.83, 0.78, 0.78))
  m <- matrix(c(rep(4, 7), 1, 1), nrow = 1, dimnames = list("i1", paste0("E", 1:9)))
  expect_equal(agree(m, "cvi")$items$Decision, "Retain")          # 7/9 = 0.78 retained
})

test_that("modified kappa follows Polit et al. (2007)", {
  x <- agree(yusoff(), "cvi")
  pc <- choose(10, 9) * 0.5^10
  expect_equal(x$items$Kappa[2], (0.9 - pc) / (1 - pc))
})

test_that("CVR critical values match Ayre & Scally (2014)", {
  cv <- ns("cvr_critical")(c(4, 5, 8, 9, 10, 11, 20, 40))
  expect_equal(cv$ne_critical, c(NA, 5, 7, 8, 9, 9, 15, 26))
  expect_equal(round(cv$cvr_critical, 3), c(NA, 1, 0.75, 0.778, 0.8, 0.636, 0.5, 0.3))
  m <- rbind(rep(3, 10), c(rep(3, 8), 2, 1), c(rep(3, 5), rep(1, 5)))
  dimnames(m) <- list(c("a", "b", "c"), paste0("E", 1:10))
  x <- ns(".cvr_engine")(list(m = m, labels = rownames(m), raters = colnames(m)), 0.05)
  expect_equal(x$items$CVR, c(1, 0.6, 0))
  expect_equal(x$items$Decision, c("Retain", "Revise", "Eliminate"))
})

test_that("Wilson interval equals prop.test without continuity correction", {
  w <- ns(".wilson")(c(4, 7, 10), 10)
  ref <- t(sapply(c(4, 7, 10), function(k) stats::prop.test(k, 10, correct = FALSE)$conf.int))
  expect_equal(unname(w), ref, tolerance = 1e-12)
})

test_that("Aiken's V, its score interval and exact p-value", {
  m <- rbind(c(4, 4, 3, 4), c(2, 3, 1, 4))
  a <- ns(".aiken")(m, 4)
  expect_equal(a$V, c(11, 6) / 12)
  grid <- as.matrix(expand.grid(rep(list(0:3), 4)))              # every possible rating pattern
  expect_equal(a$p, sapply(rowSums(m - 1), function(s) mean(rowSums(grid) >= s)))
  z <- stats::qnorm(0.975); n <- 4; k <- 3; V <- a$V[1]           # Penfield & Giacobbi (2004)
  expect_equal(a$lower[1], (2 * n * k * V + z^2 - z * sqrt(4 * n * k * V * (1 - V) + z^2)) / (2 * (n * k + z^2)))
})

test_that("Gwet's AC1 and AC2 match the irrCAC package", {
  set.seed(1)
  m <- matrix(sample(1:4, 12 * 7, TRUE, prob = c(.1, .15, .35, .4)), 12)
  g <- ns(".gwet")
  # reference values from irrCAC::gwet.ac1.raw (Gwet's own implementation)
  expect_equal(unname(round(g(m, 1:4)["coef"], 5)), 0.09456)
  expect_equal(unname(round(g(m, 1:4, "quadratic")["coef"], 5)), 0.43889)
  expect_equal(unname(round(g((m >= 3) * 1, 0:1)["coef"], 5)), 0.34011)
})

test_that("panel-size planning", {
  expect_equal(unname(ns(".plan_n")(0.85, 0.10)), c(49, 49))
})

test_that("bootstrap is reproducible and leaves the user's random seed untouched", {
  m <- yusoff()
  f <- function(mm) mean(rowSums(mm >= 3) / ncol(mm))
  set.seed(42); before <- .Random.seed
  a <- ns(".boot_items")(m, f); b <- ns(".boot_items")(m, f)
  expect_identical(a, b)
  expect_identical(.Random.seed, before)
})

test_that("the analyses run end to end with every option", {
  d <- as.data.frame(yusoff()); d$Item <- rownames(d); d$Dom <- rep(c("A", "B", "C"), each = 4)
  r <- cviIndex(data = d, raters = paste0("E", 1:10), label = "Item", subscale = "Dom",
                ci = TRUE, aiken = TRUE, gwet = TRUE, plan = TRUE)
  expect_equal(r$scale$getCell(rowKey = "ave", "value")$value, 10.9 / 12)
  expect_equal(r$items$rowCount, 12)
  expect_equal(r$subscales$rowCount, 3)
  expect_equal(r$planning$getCell(rowKey = "nw", "n")$value, 49L)
  bad <- d; bad$E1[1] <- 7
  expect_error(cviIndex(data = bad, raters = paste0("E", 1:10)), "whole numbers from 1 to 4")
})

test_that("CVI and FVI reject a single rater", {
  d <- data.frame(E1 = c(4, 3, 2, 1))
  expect_error(cviIndex(data = d, raters = "E1"), "At least 2")
  expect_error(fviIndex(data = d, raters = "E1"), "At least 2")
})

test_that("minimum CVR panel follows alpha", {
  expect_equal(.vi_min_panel(0.05), 5L)
  expect_equal(.vi_min_panel(0.01), 7L)
})

test_that("CVI and FVI reject a single rater in round 2", {
  d <- data.frame(E1 = c(4, 3, 4, 4), E2 = c(4, 4, 3, 4), F1 = c(4, 4, 4, 3))
  expect_error(cviIndex(data = d, raters = c("E1", "E2"), round2 = "F1"), "Round 2 needs at least 2")
  expect_error(fviIndex(data = d, raters = c("E1", "E2"), round2 = "F1"), "Round 2 needs at least 2")
})

test_that("CVR Aiken's V text follows alpha", {
  set.seed(2); d <- as.data.frame(matrix(sample(c(1, 2, 3), 60, TRUE, prob = c(.1, .2, .7)), 10))
  r <- cvrIndex(data = d, raters = names(d), alpha = 0.01, aiken = TRUE)
  txt <- paste(r$interp$content, r$report$content)
  expect_true(grepl("0.01", txt, fixed = TRUE))
  expect_false(grepl("0.05", txt, fixed = TRUE))
})
