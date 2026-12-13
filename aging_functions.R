# =============================================================================
# EP Aging Curve Explorer — computation layer (no Shiny code here)
#
# Kept separate from app.R so the same functions run in the app, in
# tests/test_aging.R (synthetic data with a known answer) and from the console.
# =============================================================================

# ---- Age ----------------------------------------------------------------
# "season" age = age on July 1 of the season (the usual sabermetric convention).
# "simple" age = season year - birth year (the app's original definition).
season_age <- function(yearID, birthYear, birthMonth, birthDay, definition = c("season", "simple")) {
  definition <- match.arg(definition)
  simple <- yearID - birthYear
  if (definition == "simple") return(simple)
  born_after_july1 <- !is.na(birthMonth) &
    (birthMonth > 7 | (birthMonth == 7 & !is.na(birthDay) & birthDay > 1))
  # Missing birth month: fall back to the simple definition for that player
  simple - as.integer(born_after_july1)
}

# ---- Pairs ----------------------------------------------------------------
# One row per player and pair of consecutive qualifying seasons.
# w = harmonic mean of the two seasons' PA (standard delta-method weight).
build_pairs <- function(df, metric, min_pa, year_lo, year_hi) {
  d <- df[df$PA >= min_pa & df$yearID >= year_lo & df$yearID <= year_hi & !is.na(df$age), ]
  d <- d[order(d$playerID, d$yearID), ]
  same_next <- c(d$playerID[-1] == d$playerID[-nrow(d)], FALSE)
  nxt <- c(seq_len(nrow(d))[-1], NA)
  keep <- which(same_next & d$yearID[nxt] == d$yearID + 1)
  if (length(keep) == 0) {
    return(data.frame(playerID = character(), age = numeric(), delta = numeric(), w = numeric()))
  }
  i <- keep; j <- nxt[keep]
  v <- d[[metric]]
  data.frame(
    playerID = d$playerID[i],
    age      = d$age[i],                      # age in the first season of the pair
    delta    = v[j] - v[i],
    w        = 2 / (1 / d$PA[i] + 1 / d$PA[j]),
    stringsAsFactors = FALSE
  )
}

# ---- Mean delta by age --------------------------------------------------
mean_deltas <- function(pairs, weighted = FALSE) {
  if (nrow(pairs) == 0) return(data.frame(age_pair = numeric(), mean_delta = numeric(), n_players = integer()))
  w <- if (weighted) pairs$w else rep(1, nrow(pairs))
  ok <- !is.na(pairs$delta)
  num <- rowsum(pairs$delta[ok] * w[ok], pairs$age[ok])
  den <- rowsum(w[ok], pairs$age[ok])
  n   <- rowsum(rep(1L, sum(ok)), pairs$age[ok])
  data.frame(age_pair = as.numeric(rownames(num)), mean_delta = num[, 1] / den[, 1], n_players = n[, 1])
}

# ---- Curve from deltas ------------------------------------------------------
# Cumulative sum from the anchor (the age pair with the most players).
# Only age pairs with at least min_n players are used, and the curve stops at
# the first gap on either side of the anchor (it never bridges a missing age).
curve_from_deltas <- function(deltas, min_n = 1, anchor = NULL) {
  deltas <- deltas[deltas$n_players >= min_n, ]
  empty <- data.frame(age = numeric(), curve = numeric(), n_players = integer())
  if (nrow(deltas) == 0) return(empty)
  deltas <- deltas[order(deltas$age_pair), ]
  if (is.null(anchor)) anchor <- deltas$age_pair[which.max(deltas$n_players)]
  if (!anchor %in% deltas$age_pair) return(empty)

  # contiguous run of age pairs that contains the anchor
  run <- cumsum(c(1, diff(deltas$age_pair) != 1))
  deltas <- deltas[run == run[deltas$age_pair == anchor], ]

  ages <- c(deltas$age_pair, max(deltas$age_pair) + 1)
  # value at age a = sum of deltas from anchor up to a-1 (or minus those from a to anchor-1)
  cs <- c(0, cumsum(deltas$mean_delta))        # cs[k] = sum of the first k-1 deltas
  curve <- cs - cs[which(ages == anchor)]
  data.frame(age = ages, curve = curve,
             n_players = c(deltas$n_players, NA_integer_))
}

# ---- Peak age ---------------------------------------------------------------
# Vertex of a quadratic fitted to the curve, weighted by the number of players
# behind each age pair. higher_is_better = FALSE for metrics like K%.
# Returns NA when the fit has no interior peak (no curvature in the right
# direction, or the vertex falls outside the ages observed).
peak_age <- function(curve, higher_is_better = TRUE) {
  cv <- curve
  if (nrow(cv) < 4) return(NA_real_)
  # the last age has no pair starting at it; weight it like the pair that reaches it
  wts <- cv$n_players
  wts[is.na(wts)] <- utils::tail(stats::na.omit(cv$n_players), 1)
  y <- if (higher_is_better) cv$curve else -cv$curve
  fit <- stats::lm(y ~ age + I(age^2), data = data.frame(y = y, age = cv$age), weights = wts)
  b <- stats::coef(fit)
  if (is.na(b[3]) || b[3] >= 0) return(NA_real_)
  v <- unname(-b[2] / (2 * b[3]))
  if (v < min(cv$age) || v > max(curve$age)) return(NA_real_)
  v
}

# ---- Player bootstrap ----------------------------------------------------------
# Resamples players (all of a player's pairs travel together), rebuilds the
# curve at the same anchor, and returns the 95% band and the peak-age interval.
bootstrap_curve <- function(pairs, weighted, min_n, anchor, higher_is_better, B = 200, seed = 1) {
  set.seed(seed)
  idx_by_player <- split(seq_len(nrow(pairs)), pairs$playerID)
  ids <- names(idx_by_player)
  curves <- vector("list", B); peaks <- rep(NA_real_, B)
  for (b in seq_len(B)) {
    take <- unlist(idx_by_player[sample(ids, length(ids), replace = TRUE)], use.names = FALSE)
    cb <- curve_from_deltas(mean_deltas(pairs[take, ], weighted), min_n = min_n, anchor = anchor)
    curves[[b]] <- cb[, c("age", "curve")]
    peaks[b] <- peak_age(cb, higher_is_better)
  }
  all_c <- do.call(rbind, curves)
  band <- do.call(rbind, lapply(split(all_c$curve, all_c$age), function(x)
    data.frame(lo = stats::quantile(x, 0.025, names = FALSE), hi = stats::quantile(x, 0.975, names = FALSE),
               share = length(x) / B)))
  band$age <- as.numeric(rownames(band))
  list(band = band[band$share >= 0.9, c("age", "lo", "hi")],   # ages present in >=90% of resamples
       peak_ci = stats::quantile(peaks, c(0.025, 0.975), na.rm = TRUE, names = FALSE),
       peak_found = mean(!is.na(peaks)))
}

# ---- Sensitivity grid ------------------------------------------------------------
# Peak age under the four combinations of age definition x delta weighting.
sensitivity_grid <- function(seasons_simple, seasons_season, metric, min_pa, year_lo, year_hi,
                             min_n, higher_is_better) {
  grid <- expand.grid(age_def = c("season", "simple"), weighting = c("PA-weighted", "Unweighted"),
                      stringsAsFactors = FALSE)
  grid$peak <- NA_real_; grid$pairs <- NA_integer_
  for (k in seq_len(nrow(grid))) {
    df <- if (grid$age_def[k] == "season") seasons_season else seasons_simple
    pr <- build_pairs(df, metric, min_pa, year_lo, year_hi)
    cv <- curve_from_deltas(mean_deltas(pr, grid$weighting[k] == "PA-weighted"), min_n = min_n)
    grid$peak[k] <- peak_age(cv, higher_is_better)
    grid$pairs[k] <- nrow(pr)
  }
  grid
}
