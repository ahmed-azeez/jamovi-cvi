# Additional statistics (module v0.2.0) ------------------------------------

# Wilson score interval for a proportion x/n (Wilson, 1927)
.wilson <- function(x, n, level = 0.95) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  lo <- pmax(0, centre - half); hi <- pmin(1, centre + half)
  lo[abs(lo) < 1e-10] <- 0; hi[abs(1 - hi) < 1e-10] <- 1
  cbind(lower = lo, upper = hi)
}

# Aiken's V (Aiken, 1985) with the score interval of Penfield & Giacobbi (2004)
# and an exact right-tailed p-value under uniformly random ratings.
#   m: items x raters matrix of ratings on 1..ncat
.aiken <- function(m, ncat, level = 0.95) {
  n <- ncol(m); k <- ncat - 1
  S <- rowSums(m - 1)
  V <- S / (n * k)
  z <- stats::qnorm(1 - (1 - level) / 2)
  rad <- z * sqrt(4 * n * k * V * (1 - V) + z^2)
  L <- (2 * n * k * V + z^2 - rad) / (2 * (n * k + z^2))
  U <- (2 * n * k * V + z^2 + rad) / (2 * (n * k + z^2))
  # exact null distribution of S: sum of n independent uniforms on 0..k
  dist <- 1
  for (j in seq_len(n)) {
    new <- numeric(length(dist) + k)
    for (s in 0:k) new[seq_along(dist) + s] <- new[seq_along(dist) + s] + dist / (k + 1)
    dist <- new
  }
  pval <- vapply(S, function(s) sum(dist[(s + 1):length(dist)]), numeric(1))
  data.frame(V = V, lower = L, upper = U, p = pval)
}

# Gwet's AC1 (unweighted) and AC2 (weighted) for multiple raters
# (Gwet, 2008; Gwet, 2014). m: items x raters, categ: all possible categories.
.gwet <- function(m, categ, weights = c("unweighted", "quadratic")) {
  weights <- match.arg(weights)
  q <- length(categ)
  w <- if (weights == "unweighted") diag(q) else
    outer(seq_len(q), seq_len(q), function(a, b) 1 - (a - b)^2 / (q - 1)^2)
  r_ik <- t(apply(m, 1, function(x) vapply(categ, function(cc) sum(x == cc), numeric(1))))
  if (q == 1) r_ik <- matrix(r_ik, ncol = 1)
  r_i <- rowSums(r_ik)
  rstar <- r_ik %*% t(w)
  ok <- r_i >= 2
  pa <- mean(rowSums(r_ik[ok, , drop = FALSE] * (rstar[ok, , drop = FALSE] - 1)) / (r_i[ok] * (r_i[ok] - 1)))
  pik <- colMeans(r_ik / r_i)
  tw <- sum(w)
  pe <- tw * sum(pik * (1 - pik)) / (q * (q - 1))
  c(pa = pa, pe = pe, coef = (pa - pe) / (1 - pe))
}

# Percentile bootstrap over items for any statistic f(matrix) (fixed seed: reproducible)
.boot_items <- function(m, f, level = 0.95, B = 2000, seed = 20261203, checkpoint = NULL) {
  if (exists(".Random.seed", envir = globalenv())) {
    old <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old, envir = globalenv()))
  }
  set.seed(seed)
  K <- nrow(m)
  est <- numeric(B)
  for (b in seq_len(B)) {
    est[b] <- f(m[sample.int(K, K, replace = TRUE), , drop = FALSE])
    if (!is.null(checkpoint) && b %% 250 == 0) checkpoint()   # lets jamovi abandon a long run
  }
  a <- (1 - level) / 2
  stats::quantile(est, c(a, 1 - a), names = FALSE, na.rm = TRUE)
}

.landis <- function(x) {
  if (is.na(x)) return("")
  if (x < 0) "Poor" else if (x <= 0.20) "Slight" else if (x <= 0.40) "Fair" else
    if (x <= 0.60) "Moderate" else if (x <= 0.80) "Substantial" else "Almost perfect"
}

# Smallest panel size whose Wilson interval half-width at the expected proportion
# is no wider than hw; plus the usual normal-approximation (Wald) figure
.plan_n <- function(p, hw, level = 0.95) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  wald <- ceiling(z^2 * p * (1 - p) / hw^2)
  wil <- NA_integer_
  for (n in 2:5000) {
    half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
    if (half <= hw) { wil <- n; break }
  }
  c(wilson = wil, wald = wald)
}
