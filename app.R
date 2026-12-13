

# =============================================================================
# EP Aging Curve Explorer
# Emerson Performance — R / Shiny portfolio piece
#
# WHAT THIS DOES
#   Builds a population-level hitter aging curve using the classic "delta
#   method" (year-over-year change among players who logged qualifying
#   playing time in both seasons of a pair), then overlays any individual
#   player's own career trajectory against that population baseline.
#
#   This mirrors the EP methodology used across the Python repos:
#     - CONFIRMED vs. INTERPRETATION labeling on every output
#     - explicit assumptions/limitations stated in-app, not buried in a README
#     - a reusable, parameterized pipeline rather than a one-off script
#
# DATA
#   Lahman::Batting + Lahman::People (public-domain historical MLB data,
#   Sean Lahman's database, distributed via the "Lahman" CRAN package).
#
# HOW TO RUN
#   install.packages(c("shiny", "Lahman", "dplyr", "tidyr", "ggplot2", "DT"))
#   shiny::runApp()          # from the repo folder (app.R + aging_functions.R)
#
# ROBUSTNESS (v2)
#   The peak age of a delta-method curve depends on method choices. The app
#   now shows: a player-bootstrap 95% band and peak-age interval, and the peak
#   under four variants (age definition x delta weighting). Computation lives
#   in aging_functions.R and is tested in tests/test_aging.R.
#
# METHOD NOTE (delta method for aging curves)
#   For a given metric M and two consecutive seasons (age a, age a+1) for the
#   same player, the delta is M(a+1) - M(a). Averaging that delta across all
#   qualifying players at each age transition, then taking a cumulative sum
#   from an arbitrary anchor age, produces a survivorship-bias-resistant
#   population aging curve (Tango, 2006 delta method; standard sabermetric
#   technique, not proprietary to any org or vendor).
# =============================================================================

library(shiny)
library(Lahman)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
source("aging_functions.R")

# ---- EP brand -----------------------------------------------------------
ep_navy  <- "#0B1B33"
ep_gold  <- "#D4A53A"
ep_off   <- "#F5F3EC"
ep_gray  <- "#5B6472"

ep_theme <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background  = element_rect(fill = ep_off, color = NA),
      panel.background = element_rect(fill = ep_off, color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E3DDC9", linewidth = 0.3),
      plot.title    = element_text(color = ep_navy, face = "bold", size = 15),
      plot.subtitle = element_text(color = ep_gray, size = 10),
      axis.title    = element_text(color = ep_navy, size = 10),
      axis.text     = element_text(color = ep_gray),
      legend.position = "bottom",
      legend.title  = element_text(color = ep_navy)
    )
}

# ---- Data prep ------------------------------------------------------------
# Season-level rate stats, joined to birth year for an approximate age
# (year - birthYear; ignores exact birthdate-vs-season-start, which is noted
# in-app as a stated limitation rather than silently absorbed into the model).
batting_seasons <- Batting %>%
  filter(!is.na(AB), AB > 0) %>%
  group_by(playerID, yearID) %>%
  summarise(
    PA  = sum(AB + coalesce(BB, 0) + coalesce(HBP, 0) + coalesce(SH, 0) + coalesce(SF, 0), na.rm = TRUE),
    AB  = sum(AB, na.rm = TRUE),
    H   = sum(H,  na.rm = TRUE),
    X2B = sum(X2B, na.rm = TRUE),
    X3B = sum(X3B, na.rm = TRUE),
    HR  = sum(HR,  na.rm = TRUE),
    BB  = sum(coalesce(BB, 0), na.rm = TRUE),
    SO  = sum(coalesce(SO, 0), na.rm = TRUE),
    HBP = sum(coalesce(HBP, 0), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    OBP = (H + BB + HBP) / pmax(AB + BB + HBP, 1),
    SLG = (H + X2B + 2 * X3B + 3 * HR) / pmax(AB, 1),
    OPS = OBP + SLG,
    ISO = SLG - (H / pmax(AB, 1)),
    `K%`  = SO / pmax(PA, 1),
    `BB%` = BB / pmax(PA, 1)
  ) %>%
  inner_join(People %>% select(playerID, birthYear, birthMonth, birthDay, nameFirst, nameLast), by = "playerID") %>%
  mutate(
    age_simple = yearID - birthYear,
    age_season = season_age(yearID, birthYear, birthMonth, birthDay, "season"),
    player_name = paste(nameFirst, nameLast)
  ) %>%
  filter(!is.na(age_simple), age_simple >= 18, age_simple <= 45)

# Two copies differing only in the age column, so the pipeline code stays the same
seasons_by_age <- list(
  season = as.data.frame(batting_seasons %>% mutate(age = age_season)),
  simple = as.data.frame(batting_seasons %>% mutate(age = age_simple))
)
last_year <- max(batting_seasons$yearID)

metric_choices <- c("OPS", "SLG", "OBP", "ISO", "K%", "BB%")
lower_is_better <- c("K%")
n_boot <- 200

# ---- UI ----------------------------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML(sprintf("
    body { background:%s; font-family:-apple-system,Segoe UI,Roboto,sans-serif; }
    .well { background:#FFFFFF; border:none; border-top:3px solid %s; }
    h2.ep-title { color:%s; font-weight:700; }
    .ep-sub { color:%s; font-size:13px; margin-bottom:18px; }
    .ep-kicker { color:%s; letter-spacing:2px; font-size:11px; font-weight:700; text-transform:uppercase; }
    .ep-note { background:%s; border-left:4px solid %s; padding:10px 14px; font-size:12.5px; color:%s; margin-top:14px;}
  ", ep_off, ep_gold, ep_navy, ep_gray, ep_gold, ep_off, ep_gold, ep_navy)))),

  div(style = "padding:18px 6px;",
    div(class = "ep-kicker", "Emerson Performance"),
    h2(class = "ep-title", "Aging Curve Explorer"),
    div(class = "ep-sub", "Population-level hitter aging curves (delta method) with individual player overlay — Lahman database.")
  ),

  sidebarLayout(
    sidebarPanel(
      selectInput("metric", "Metric", choices = metric_choices, selected = "OPS"),
      sliderInput("min_pa", "Minimum PA per qualifying season", min = 100, max = 500, value = 300, step = 25),
      sliderInput("year_range", "Seasons included", min = 1970, max = last_year, value = c(1990, last_year), sep = ""),
      selectizeInput("player", "Overlay a player (optional)", choices = NULL,
                      options = list(placeholder = "Start typing a last name...", maxOptions = 20)),
      h4("Method choices", style = sprintf("color:%s; font-size:14px; font-weight:700;", ep_navy)),
      radioButtons("age_def", "Age definition",
                   choices = c("Age on July 1 of the season" = "season", "Season year - birth year" = "simple"),
                   selected = "season"),
      radioButtons("weighting", "Delta weighting",
                   choices = c("PA-weighted (harmonic mean)" = "PA-weighted", "Unweighted" = "Unweighted"),
                   selected = "PA-weighted"),
      sliderInput("min_n", "Minimum players per age pair", min = 5, max = 100, value = 20, step = 5),
      div(class = "ep-note",
          strong("Method note (CONFIRMED): "),
          "population curve built with the delta method — mean year-over-year change among players qualifying in both consecutive seasons, cumulative-summed from the best-supported age pair.",
          br(), br(),
          strong("Uncertainty (CONFIRMED): "),
          sprintf("the shaded band and the peak-age interval come from resampling players %d times (all of a player's seasons move together).", n_boot),
          br(), br(),
          strong("Limitation (stated, not hidden): "),
          "the peak is the vertex of a quadratic fitted to the curve; ages with fewer players than the minimum are dropped. Survivor bias is reduced by the delta method, not removed: players who decline fast lose playing time and leave the sample."
      )
    ),
    mainPanel(
      plotOutput("agingPlot", height = "420px"),
      uiOutput("peakNote"),
      h4("How much does the peak depend on method choices?", style = sprintf("color:%s; font-weight:700;", ep_navy)),
      DTOutput("sensTable"),
      br(),
      h4("Curve by age", style = sprintf("color:%s; font-weight:700;", ep_navy)),
      DTOutput("deltaTable")
    )
  )
)

# ---- Server ----------------------------------------------------------------
server <- function(input, output, session) {

  # Exclude pitchers so the search only surfaces position players. This is a
  # simplification (it also drops rare two-way players like Ohtani) — stated
  # here rather than silently baked in.
  pitcher_ids <- unique(Pitching$playerID)

  updateSelectizeInput(session, "player",
    choices = batting_seasons %>%
      filter(!playerID %in% pitcher_ids) %>%
      distinct(playerID, player_name) %>% arrange(player_name) %>%
      { setNames(.$playerID, .$player_name) },
    server = TRUE)

  higher_better <- reactive(!input$metric %in% lower_is_better)

  pairs_data <- reactive({
    build_pairs(seasons_by_age[[input$age_def]], input$metric, input$min_pa,
                input$year_range[1], input$year_range[2])
  })

  curve_data <- reactive({
    curve_from_deltas(mean_deltas(pairs_data(), input$weighting == "PA-weighted"), min_n = input$min_n)
  })

  peak_point <- reactive(peak_age(curve_data(), higher_better()))

  boot_data <- reactive({
    cd <- curve_data(); req(nrow(cd) > 0)
    withProgress(message = "Bootstrapping players...", value = 0.5, {
      bootstrap_curve(pairs_data(), input$weighting == "PA-weighted", input$min_n,
                      anchor = cd$age[which.max(cd$n_players)], higher_is_better = higher_better(), B = n_boot)
    })
  })

  sens_data <- reactive({
    sensitivity_grid(seasons_by_age$simple, seasons_by_age$season, input$metric, input$min_pa,
                     input$year_range[1], input$year_range[2], input$min_n, higher_better())
  })

  player_data <- reactive({
    req(input$player)
    batting_seasons %>%
      filter(playerID == input$player, PA >= 100) %>%
      transmute(age = if (input$age_def == "season") age_season else age_simple,
                value = .data[[input$metric]]) %>%
      arrange(age)
  })

  output$agingPlot <- renderPlot({
    cd <- curve_data()
    validate(need(nrow(cd) > 0, "No qualifying player-seasons for this filter combination — widen the PA or year range."))

    bs <- boot_data()
    pk <- peak_point()
    p <- ggplot(cd, aes(x = age, y = curve)) +
      geom_ribbon(data = bs$band, aes(x = age, ymin = lo, ymax = hi), inherit.aes = FALSE,
                  fill = ep_gold, alpha = 0.25) +
      geom_line(color = ep_navy, linewidth = 1.1) +
      geom_point(color = ep_navy, size = 1.6) +
      labs(
        title = paste("Population aging curve —", input$metric,
                      if (!higher_better()) "(lower is better)" else ""),
        subtitle = sprintf("Delta method · %s · min %d PA/season · %d–%d · band = 95%% player bootstrap",
                           input$weighting, input$min_pa, input$year_range[1], input$year_range[2]),
        x = if (input$age_def == "season") "Age (July 1 of season)" else "Age (season year - birth year)",
        y = paste(input$metric, "(relative to anchor age)")
      ) + ep_theme()

    if (!is.na(pk)) {
      p <- p + geom_vline(xintercept = pk, linetype = "dashed", color = ep_gray, linewidth = 0.5) +
        expand_limits(y = max(c(cd$curve, bs$band$hi)) + 0.12 * diff(range(c(cd$curve, bs$band$lo, bs$band$hi)))) +
        annotate("label", x = pk, y = Inf, vjust = 1.3, size = 3.3, color = ep_navy,
                 fill = "white", label.size = 0,
                 label = sprintf("Peak %.1f (95%% CI %.1f-%.1f)", pk, bs$peak_ci[1], bs$peak_ci[2]))
    }

    if (!is.null(input$player) && input$player != "") {
      pd <- player_data()
      if (nrow(pd) > 0) {
        anchor_age <- cd$age[which.max(cd$n_players)]
        anchor_val <- pd$value[pd$age == anchor_age]
        offset <- if (length(anchor_val) == 1) anchor_val else mean(pd$value, na.rm = TRUE)
        pd$centered <- pd$value - offset
        p <- p + geom_line(data = pd, aes(x = age, y = centered), color = ep_gold, linewidth = 1.1, inherit.aes = FALSE) +
                 geom_point(data = pd, aes(x = age, y = centered), color = ep_gold, size = 2, inherit.aes = FALSE) +
                 annotate("text", x = max(pd$age), y = pd$centered[which.max(pd$age)], hjust = -0.1,
                          size = 3.3, color = ep_navy,
                          label = batting_seasons$player_name[match(input$player, batting_seasons$playerID)])
      }
    }
    p
  })

  output$peakNote <- renderUI({
    pk <- peak_point(); bs <- boot_data(); sg <- sens_data()
    rng <- range(sg$peak, na.rm = TRUE)
    txt <- if (is.na(pk)) {
      "<b>CONFIRMED:</b> the quadratic fit finds no interior peak for this metric and filter — the curve does not turn within the ages observed."
    } else {
      sprintf(paste0("<b>CONFIRMED:</b> peak age %.1f, 95%% CI %.1f-%.1f (peak found in %.0f%% of resamples). ",
                     "Across the four method variants below the peak ranges from %.1f to %.1f.<br><br>",
                     "<b>INTERPRETATION:</b> differences in peak age smaller than %.1f years (the wider of the CI width and the variant range) ",
                     "should not be read as real differences between groups or eras."),
              pk, bs$peak_ci[1], bs$peak_ci[2], 100 * bs$peak_found, rng[1], rng[2],
              max(diff(bs$peak_ci), diff(rng)))
    }
    div(class = "ep-note", HTML(txt))
  })

  output$sensTable <- renderDT({
    sg <- sens_data()
    out <- data.frame(
      `Age definition` = ifelse(sg$age_def == "season", "July 1 age", "Year - birth year"),
      `Delta weighting` = sg$weighting,
      `Pairs` = sg$pairs,
      `Peak age` = ifelse(is.na(sg$peak), "no peak", sprintf("%.1f", sg$peak)),
      check.names = FALSE)
    datatable(out, options = list(dom = "t", ordering = FALSE), rownames = FALSE)
  })

  output$deltaTable <- renderDT({
    cd <- curve_data() %>% transmute(Age = age, `Curve value` = round(curve, 4), `Players in pair starting at this age` = n_players)
    datatable(cd, options = list(pageLength = 8, dom = "tp"), rownames = FALSE)
  })
}

shinyApp(ui, server)
