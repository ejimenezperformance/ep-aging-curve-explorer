# Synthetic known-answer tests for aging_functions.R
# Run from the repo root:  Rscript tests/test_aging.R
source("aging_functions.R")
pass <- 0
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg); pass <<- pass + 1; cat("ok -", msg, "\n") }

# Synthetic league: true curve = -0.002 * (age - peak)^2, players 22-36, 400-650 PA
make_league <- function(peak, n = 600, noise = 0.01, seed = 7) {
  set.seed(seed)
  rows <- lapply(seq_len(n), function(p) {
    start <- sample(21:31, 1); len <- sample(4:9, 1)
    ages <- start:(start + len - 1); talent <- rnorm(1, 0.72, 0.05)
    data.frame(playerID = sprintf("p%04d", p), yearID = 2000 + ages - start, age = ages,
               PA = sample(400:650, len, replace = TRUE),
               OPS = talent - 0.002 * (ages - peak)^2 + rnorm(len, 0, noise))
  })
  do.call(rbind, rows)
}

# 1. Recovers a late peak and an early peak (both directions)
for (pk in c(24, 29)) {
  lg <- make_league(pk)
  pr <- build_pairs(lg, "OPS", 300, 1990, 2100)
  cv <- curve_from_deltas(mean_deltas(pr, TRUE), min_n = 20)
  est <- peak_age(cv, TRUE)
  check(abs(est - pk) < 0.5, sprintf("peak recovered: true %d, estimated %.2f", pk, est))
}

# 2. Lower-is-better metric: flip the sign and the same vertex must come back
lg <- make_league(27); lg$Kpct <- -lg$OPS
cv <- curve_from_deltas(mean_deltas(build_pairs(lg, "Kpct", 300, 1990, 2100)), min_n = 20)
check(abs(peak_age(cv, FALSE) - 27) < 0.5, "lower-is-better metric finds the minimum")

# 3. Curve arithmetic: constant +0.01 per year -> curve = 0.01 * (age - anchor)
d <- data.frame(age_pair = 25:30, mean_delta = 0.01, n_players = c(10, 50, 20, 20, 20, 20))
cv <- curve_from_deltas(d)
check(isTRUE(all.equal(cv$curve, 0.01 * (cv$age - 26))), "cumulative sum anchored at the best-supported age")

# 4. A gap stops the curve instead of bridging it
d2 <- d[d$age_pair != 28, ]
check(max(curve_from_deltas(d2)$age) == 28, "curve stops at a missing age pair")

# 5. No peak on a straight line
d3 <- data.frame(age_pair = 22:34, mean_delta = 0.005, n_players = 30)
check(is.na(peak_age(curve_from_deltas(d3))), "no interior peak -> NA, not a fake number")

# 6. Season age: born July 2 or later counts as one year younger
check(identical(season_age(2020, 1990, c(6, 7, 7, 8, NA), c(30, 1, 2, 1, NA)), c(30, 30, 29, 29, 30)),
      "July 1 age definition")

# 7. Bootstrap interval covers the true peak
lg <- make_league(28)
pr <- build_pairs(lg, "OPS", 300, 1990, 2100)
cv <- curve_from_deltas(mean_deltas(pr, TRUE), min_n = 20)
bs <- bootstrap_curve(pr, TRUE, 20, cv$age[which.max(cv$n_players)], TRUE, B = 100)
check(bs$peak_ci[1] < 28 && bs$peak_ci[2] > 28, sprintf("bootstrap CI %.2f-%.2f covers 28", bs$peak_ci[1], bs$peak_ci[2]))

cat("\nAll", pass, "tests passed\n")
