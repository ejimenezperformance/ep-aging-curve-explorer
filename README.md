# EP Aging Curve Explorer (R / Shiny)

> **v2 headline (CONFIRMED):** with 1990–2025 hitters (300+ PA), the delta-method
> OPS curve peaks at **25.7 (95% CI 24.7–26.4)**. Across four reasonable method
> variants the peak moves between 25.5 and 26.3. A peak-age difference smaller
> than about 2 years is within the method's own noise.

| Metric | Peak age | 95% CI (player bootstrap) | Range across 4 method variants |
|---|---|---|---|
| OPS | 25.7 | 24.7–26.4 | 25.5–26.3 |
| ISO | 26.9 | 25.9–27.5 | 26.7–27.4 |
| K% (lowest point) | 28.0 | 26.8–28.9 | 27.8–28.5 |

Settings: July 1 age, PA-weighted deltas, 300+ PA per season, at least 20 players
per age pair, 200 bootstrap resamples. Variants = {July 1 age, season year − birth
year} × {PA-weighted, unweighted}. Computed with Lahman data through the 2025 season; numbers can shift slightly with the `Lahman` package version you install.


A population-level hitter aging curve, built with the classic **delta method**
(year-over-year change among players who qualified in both consecutive
seasons), with an optional overlay of any individual player's own career
trajectory against that baseline.

Uses Sean Lahman's MLB database, distributed via the Chadwick Baseball Bureau (CC BY-SA 3.0), via the `Lahman` CRAN package — the same source behind the EP College Pipeline Intelligence work in Python, now in R.

## Run it

```r
install.packages(c("shiny", "Lahman", "dplyr", "tidyr", "ggplot2", "DT"))
shiny::runApp()                 # from the repo folder
```

Tests (synthetic leagues with a known peak, in both directions, no Lahman needed):

```bash
Rscript tests/test_aging.R
```

## Files

| File | What it does |
|---|---|
| `app.R` | Shiny UI and server |
| `aging_functions.R` | Pairs, delta means, curve, peak age, player bootstrap, sensitivity grid |
| `tests/test_aging.R` | 8 known-answer tests (peak at 24 and 29 recovered, lower-is-better metrics, gaps, July 1 age, bootstrap coverage) |

## What v2 adds

- **Uncertainty band and peak-age interval** from a player bootstrap (all of a
  player's seasons are resampled together).
- **Peak age** as the vertex of a quadratic fitted to the curve, weighted by players
  per age; reported as "no peak" when the curve does not turn inside the observed ages.
  For K% the peak is the lowest point.
- **Sensitivity table:** the peak under age definition × delta weighting, so the
  user sees how much of a result is method and how much is data.
- **July 1 age** (from birth month and day) as the default; the old
  `season year − birth year` stays available as a variant.
- **Harmonic-mean PA weighting** of deltas as the default.
- **Minimum players per age pair**; the curve stops at a missing age instead of
  bridging it.

**INTERPRETATION:** the delta method reduces survivor bias but does not remove it.
Players who decline quickly lose playing time and drop out of the pairs, so late-career
declines are probably understated.

## Corrections log

- **v2:** the shaded band in v1 was a fixed ±0.01 around the curve, not a measure
  of uncertainty. It is now a 95% player-bootstrap band.
- **v2:** age was `season year − birth year`, which makes about half of players one
  year older than their July 1 age. July 1 age is now the default.

## What this demonstrates

- **R + Shiny**, end to end (reactive UI, `selectizeInput` server-side search
  over 20k+ players, `ggplot2` + `DT` output)
- **A named statistical method** (delta method for aging curves — Tango,
  2006) rather than an ad hoc smoother, with the anchor-age / forward-backward
  cumulative-sum logic implemented from scratch
- **EP's standing methodology habit**: every output is labeled CONFIRMED vs.
  a stated limitation (age is `season year − birth year`, not exact age —
  called out in-app, not hidden)
- A parameterized pipeline (metric, minimum PA, year range, player) instead
  of a one-off script — the same "reusable tool, not a single chart" bar used
  across the EP repos

## Possible next steps

- Add a second delta-method line split by era (e.g., pre/post-2015) to show
  how aging curves have shifted
- Port the same pattern to a pitching metric (K%, BB%, velocity if a
  Statcast-linked dataset is available)

## Resumen en español

**v2 (CONFIRMED):** con bateadores de 1990–2025 (300+ PA), la curva de OPS por el
método delta tiene su pico a los **25.7 años (IC 95% 24.7–26.4)**. Con cuatro
variantes razonables del método, el pico se mueve entre 25.5 y 26.3. Una diferencia
de edad pico menor de unos 2 años está dentro del ruido del propio método.

La versión 2 agrega una banda de incertidumbre (bootstrap por jugador), la edad pico
con su intervalo, una tabla de sensibilidad (definición de edad × ponderación),
edad al 1 de julio y ponderación por PA. La banda de la v1 era un ±0.01 fijo, no una
medida de incertidumbre; quedó corregido.

**INTERPRETATION:** el método delta reduce el sesgo de supervivencia, pero no lo
elimina; los declives al final de la carrera probablemente están subestimados.

v1 screenshot:

<img width="1240" height="893" alt="Screenshot_14-9-2026_174542_127 0 0 1" src="https://github.com/user-attachments/assets/dac4e7d4-2f54-49ef-bed0-5774c678d551" />
