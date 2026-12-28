# =============================================================================
# NFL Contract Value Analyzer — Shiny app
# Built by Noah Pashman
# =============================================================================
# Tabs:
#   Player          search any player: contract history, grades, chart
#   Contract finder filter every graded contract (position, team, grade, year)
#   Team            a team's active contracts and where its cap value sits
#   Model accuracy  how the model did on contracts it never saw
#   About           what this is and how to read it
#
# Run:  shiny::runApp("app.R")   (needs: shiny, bslib, tidyverse, DT)
# =============================================================================

library(shiny)
library(bslib)
library(tidyverse)
library(DT)

grades     <- read_csv("output/contract_grades.csv",      show_col_types = FALSE, guess_max = 1e5)
validation <- read_csv("output/model_validation.csv",     show_col_types = FALSE)
backtest   <- read_csv("output/backtest_predictions.csv", show_col_types = FALSE)
cap        <- read_csv("data/salary_cap_by_year.csv",     show_col_types = FALSE)
CAP_2026   <- cap$salary_cap[cap$year_signed == 2026]
team_colors <- read_csv("data/team_colors.csv", show_col_types = FALSE)   # from nflverse (colors only)

# ---- Look & feel -------------------------------------------------------------
NAVY   <- "#013369"   # football navy (header, accents)
RED    <- "#D50A0A"   # football red (thin accent line, highlights)
INK    <- "#191919"
INK_2  <- "#5f6368"
GRID   <- "#e7e7e7"
BLUE   <- "#257de0"
ORANGE <- "#f47230"
# Verdicts are a diverging scale: two hues + a neutral gray midpoint
VERDICT_COLORS <- c(Bargain = BLUE, Fair = "#b8b8b8", Overpaid = ORANGE)

app_theme <- bs_theme(
  version   = 5,
  bg        = "#ffffff",
  fg        = INK,
  primary   = NAVY,
  secondary = RED,
  base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI",
                              "Helvetica Neue", "Arial", "sans-serif"),
  "border-radius" = "10px"
)

app_css <- HTML(paste0("
  body { background: #f4f6f9; }
  .navbar { border-bottom: 4px solid ", RED, " !important; padding-top: 6px; padding-bottom: 6px; }
  .brand-title { font-weight: 800; font-size: 1.15rem; letter-spacing: .02em; line-height: 1.1; }
  .brand-sub   { font-size: .78rem; opacity: .8; font-weight: 400; letter-spacing: .03em; }
  .card { border: 1px solid #e3e7ee; box-shadow: 0 1px 2px rgba(1,51,105,.06); }
  .card-header { background: #fff; font-weight: 700; color: ", NAVY, "; border-bottom: 1px solid #eef1f5; }
  .stat-row { display: flex; flex-wrap: wrap; gap: 14px; margin-bottom: 4px; }
  .stat { flex: 1 1 150px; background: #fff; border: 1px solid #e3e7ee; border-radius: 10px;
          padding: 12px 16px; border-top: 3px solid ", NAVY, "; }
  .stat .v { font-size: 1.45rem; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; font-weight: 800; color: ", INK, "; line-height: 1.15; }
  .stat .l { font-size: .72rem; color: ", INK_2, "; text-transform: uppercase; letter-spacing: .06em; margin-top: 2px; }
  .note { color: ", INK_2, "; font-size: .85rem; }
  .hover-box { min-height: 24px; font-size: .92rem; color: ", INK, "; padding: 2px 4px; }
  .verdict { display: inline-block; padding: 1px 9px; border-radius: 999px; font-size: .8rem;
             font-weight: 600; white-space: nowrap; }
  .v-Bargain  { background: #e3eefc; color: #1659a8; }
  .v-Fair     { background: #eeeeee; color: #4a4a4a; }
  .v-Overpaid { background: #fde9df; color: #b2470f; }
  .v-other    { background: transparent; color: ", INK_2, "; font-weight: 400; padding: 0; white-space: normal; }
  table.table { font-size: .88rem; }
  .footer { color: ", INK_2, "; font-size: .78rem; text-align: center; padding: 18px 0 8px; }
  .team-banner { border-radius: 12px; padding: 18px 22px; margin: 4px 0 14px; }
  .team-banner .tn { font-size: 1.6rem; font-weight: 800; line-height: 1.1; }
  .team-banner .ts { font-size: .85rem; opacity: .85; margin-top: 4px; }
  .about h5 { color: ", NAVY, "; font-weight: 700; margin-top: 1rem; }
"))

theme_cva <- function() {
  theme_minimal(base_size = 13) +
    theme(panel.grid.major.x = element_blank(),
          panel.grid.minor   = element_blank(),
          panel.grid.major.y = element_line(color = GRID, linewidth = 0.4),
          axis.text  = element_text(color = INK_2),
          axis.title = element_text(color = INK_2),
          plot.subtitle = element_text(color = INK_2, size = 11),
          legend.position = "top", legend.justification = "left",
          legend.title = element_blank(),
          legend.text = element_text(color = INK_2))
}

# ---- Helpers -----------------------------------------------------------------
fmt_M      <- function(x) if_else(is.na(x), "—", paste0("$", round(x, 1), "M"))
fmt_range  <- function(lo, hi) if_else(is.na(lo), "—", paste0("$", round(lo, 1), "–", round(hi, 1), "M"))
fmt_signed <- function(x) if_else(is.na(x), "—", paste0(if_else(x >= 0, "+$", "−$"), round(abs(x), 1), "M"))

# Colored pill for Bargain / Fair / Overpaid; plain gray text for everything else
pill <- function(v) {
  cls <- if_else(v %in% names(VERDICT_COLORS), paste0("v-", v), "v-other")
  paste0('<span class="verdict ', cls, '">', v, '</span>')
}

# ---- Team color helpers --------------------------------------------------------
hex_lab <- function(h) grDevices::convertColor(t(col2rgb(h) / 255), from = "sRGB", to = "Lab")
color_gap <- function(a, b) sqrt(sum((hex_lab(a) - hex_lab(b))^2))     # perceptual distance
luminance <- function(h) { v <- col2rgb(h)[, 1] / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4); sum(c(0.2126, 0.7152, 0.0722) * v) }

# Each team's palette: primary + a second color that's clearly different from it
team_palette <- function(team) {
  fallback <- list(primary = NAVY, second = RED, text = "#ffffff", ink = NAVY, name = "", sub = "")
  if (length(team) == 0 || is.na(team)) return(fallback)
  # older names for the Washington franchise use its current colors
  key <- if (team %in% c("Redskins", "Washington")) "Commanders" else team
  r <- team_colors[team_colors$team == key, ]
  if (nrow(r) == 0) return(modifyList(fallback, list(name = team)))
  second <- if (color_gap(r$color1, r$color2) >= 40) r$color2 else
            if (color_gap(r$color1, r$color3) >= 40) r$color3 else "#9aa3ad"
  list(primary = r$color1,
       second  = second,
       text    = if (luminance(r$color1) > 0.45) INK else "#ffffff",  # readable text on the banner
       ink     = if (luminance(r$color1) > 0.45) INK else r$color1,   # card titles on white
       name    = if (key != team) team else r$team_name,
       sub     = r$division)
}

stat_tiles <- function(...) {
  items <- list(...)
  div(class = "stat-row",
      lapply(names(items), \(n) div(class = "stat", div(class = "v", items[[n]]), div(class = "l", n))))
}

# ---- Choices -----------------------------------------------------------------
# Players are picked by ID so two players with the same name stay separate.
players <- grades |>
  filter(!is.na(gsis_id)) |>
  arrange(desc(year_signed)) |>
  distinct(gsis_id, .keep_all = TRUE) |>
  mutate(label = paste0(player, " (", position, ")")) |>
  arrange(label)
player_choices <- setNames(players$gsis_id, players$label)

POS_ORDER  <- c("QB", "RB", "WR", "TE", "OT", "IOL", "ED", "IDL", "LB", "CB", "S")
team_list  <- sort(unique(na.omit(grades$current_team[grades$contract_active_2026])))
year_range <- range(grades$year_signed)
graded_verdicts <- c("Bargain", "Fair", "Overpaid")

# =============================================================================
# UI
# =============================================================================
ui_parts <- list(
  title = div(div(class = "brand-title", "NFL Contract Value Analyzer"),
              div(class = "brand-sub", "Built by Noah Pashman")),
  window_title = "NFL Contract Value Analyzer · Noah Pashman",
  theme = app_theme,
  fillable = FALSE,
  header = tags$head(tags$style(app_css)),
  footer = div(class = "footer",
    "Built by Noah Pashman · Data: OverTheCap contracts and nflverse stats, 2013–2026 ·",
    "All money in 2026-cap dollars · Independent project, not affiliated with or endorsed by the NFL"),

  # ---- Player ---------------------------------------------------------------
  nav_panel("Player",
    div(id = "player-page",
      uiOutput("player_style"),          # player's-team-colored CSS for this tab
      layout_columns(col_widths = c(4, 8),
        selectizeInput("player", "Player", choices = NULL, width = "100%",
                       options = list(placeholder = "Start typing a name…")),
        div()
      ),
      uiOutput("player_banner"),
      uiOutput("player_stats"),
      card(card_header("Pay vs. market value, by contract"),
           plotOutput("player_plot", height = "330px"),
           p(class = "note", "Dots = per-year value. Bars = 25th–75th percentile of comparable deals (where half of them land).")),
      card(card_header("Contract history"),
           tableOutput("player_table"),
           p(class = "note",
             "Market value = the median of what comparable deals pay for his production at signing. ",
             "Bargain / Overpaid = beyond where two-thirds of comparable deals land and at least ~$1.5M/yr off. ",
             "Current value = what his most recent full season (8+ games) would earn on the same terms today."))
    )
  ),

  # ---- Contract finder ------------------------------------------------------
  nav_panel("Contract finder",
    card(
      layout_columns(col_widths = c(2, 2, 2, 4, 2),
        selectInput("f_pos", "Position", choices = c("All", POS_ORDER)),
        selectInput("f_team", "Team", choices = c("All", team_list)),
        selectInput("f_verdict", "Price grade", choices = c("All", graded_verdicts)),
        sliderInput("f_years", "Signed", min = year_range[1], max = year_range[2],
                    value = c(2020, year_range[2]), step = 1, sep = ""),
        div(style = "padding-top: 32px;", checkboxInput("f_active", "Active only", value = FALSE))
      )
    ),
    card(card_header("Actual pay vs. market value"),
         plotOutput("finder_plot", height = "400px", hover = hoverOpts("finder_hover", delay = 80)),
         div(class = "hover-box", uiOutput("finder_hover_text")),
         p(class = "note", "Each dot is a contract. Above the line = paid more than the market median. Hover a dot to see the deal.")),
    card(card_header("Contracts"), DTOutput("finder_table"))
  ),

  # ---- Team -----------------------------------------------------------------
  nav_panel("Team",
    div(id = "team-page",
      uiOutput("team_style"),            # team-colored CSS for this tab
      layout_columns(col_widths = c(3, 9),
        selectInput("team", "Team", choices = team_list, width = "100%",
                    selected = if ("Eagles" %in% team_list) "Eagles" else team_list[1]),
        div()
      ),
      uiOutput("team_banner"),
      uiOutput("team_stats"),
      card(card_header("Who's worth more (or less) than they're paid"),
           plotOutput("team_plot", height = "540px"),
           p(class = "note", "Current value minus APY for active contracts (current value = what his most recent full season would earn on the same terms). Right of zero = worth more than he's paid.")),
      card(card_header("Active contracts"), DTOutput("team_table"))
    )
  ),

  # ---- Model accuracy -------------------------------------------------------
  nav_panel("Model accuracy",
    uiOutput("acc_stats"),
    card(card_header("Predicted vs. actual pay on contracts the model never saw"),
         plotOutput("acc_plot", height = "430px"),
         p(class = "note", "Rolling backtest: for each period the models were trained only on earlier contracts, then predicted that period's contracts. On the line = perfect prediction.")),
    card(card_header("Accuracy by position"), tableOutput("acc_table"))
  ),

  # ---- About ----------------------------------------------------------------
  nav_panel("About",
    card(class = "about",
      card_header("What this is"),
      p("A market-value model for every NFL contract since 2013. Think of it as a Zestimate for NFL contracts:",
        "it estimates what players like this one usually get paid, then compares that to what he actually got."),
      h5("How to read a grade"),
      tags$ul(
        tags$li(strong("Market value (median): "), "what comparable deals pay for his production, age, availability, and contract terms."),
        tags$li(strong("25th–75th percentile: "), "where half of comparable deals land."),
        tags$li(HTML(paste0(pill("Bargain"), " / ", pill("Fair"), " / ", pill("Overpaid"))),
                " — only flagged when a deal is beyond where two-thirds of comparable deals land ",
                em("and"), " at least ~$1.5M/yr off."),
        tags$li(strong("Realized grade: "), "looking back, did he earn the contract with how he actually played?"),
        tags$li(strong("Current value: "), "what his most recent full season would earn on the same terms today.")
      ),
      h5("How it works"),
      p("One regression model per position learns what the open market pays for recent production, age,",
        "availability, and contract terms, using only negotiated deals. Rookie-scale deals are set by draft slot,",
        "so they get realized and current grades but no price grade."),
      h5("How accurate it is"),
      p("Tested on 2,294 contracts it had never seen across five time periods: it explains about 75% of the",
        "differences in pay, with a typical miss of about 27%. A machine-learning benchmark did not beat it."),
      h5("Limitations"),
      tags$ul(
        tags$li("Box scores can't measure blocking quality, so offensive line grades are the least reliable."),
        tags$li("Contracts also depend on cap space, team need, and agents, which no public data captures."),
        tags$li("QB ranges are widest: few contracts, and the top of the market moves fast.")
      ),
      p(class = "note", "Built by Noah Pashman in R. Independent project, not affiliated with or endorsed by the NFL.")
    )
  )
)

# Navbar color: newer bslib (0.9+) takes navbar_options(); older versions take
# bg / inverse directly. Support both so the app runs without warnings anywhere.
navbar_args <- if (exists("navbar_options", envir = asNamespace("bslib"))) {
  list(navbar_options = bslib::navbar_options(bg = NAVY, theme = "dark"))
} else {
  list(bg = NAVY, inverse = TRUE)
}
ui <- do.call(page_navbar, c(ui_parts, navbar_args))

# =============================================================================
# Server
# =============================================================================
server <- function(input, output, session) {

  # ---------------------------------------------------------------- Player tab
  updateSelectizeInput(session, "player", choices = player_choices, server = TRUE,
                       selected = player_choices[["Jalen Hurts (QB)"]])

  # reactive(): the player's contracts, computed once and reused by the
  # tiles, chart and table below (they all re-run when the player changes)
  player_rows <- reactive({
    req(input$player)
    grades |> filter(gsis_id == input$player) |> arrange(desc(year_signed))
  })

  # colors follow the team on his most recent contract
  player_pal <- reactive(team_palette(player_rows()$current_team[1]))

  output$player_style <- renderUI({
    p <- player_pal()
    tags$style(HTML(paste0(
      "#player-page .stat { border-top-color: ", p$primary, "; }",
      "#player-page .card-header { color: ", p$ink, "; border-bottom: 2px solid ", p$second, "33; }")))
  })

  output$player_banner <- renderUI({
    d <- player_rows(); p <- player_pal(); latest <- d[1, ]
    div(class = "team-banner",
        style = paste0("background:", p$primary, "; color:", p$text,
                       "; border-left: 10px solid ", p$second, ";"),
        div(class = "tn", latest$player),
        div(class = "ts", paste0(latest$position, " · ", p$name)))
  })

  output$player_stats <- renderUI({
    d <- player_rows()
    latest <- d[1, ]
    stat_tiles(
      "Latest deal"   = paste0(latest$year_signed, ", ", latest$years, " yrs"),
      "APY"           = fmt_M(latest$apy_2026M),
      "Market value"  = fmt_M(latest$market_value_2026M),
      "Current value" = fmt_M(latest$current_value_2026M),
      "Price grade"   = HTML(pill(latest$price_verdict))
    )
  })

  output$player_plot <- renderPlot({
    d <- player_rows() |>
      mutate(deal = paste0(year_signed, "\n", contract_type),
             deal = fct_reorder(deal, year_signed))
    long <- bind_rows(
      transmute(d, deal, what = "Market value (median)", value = market_value_2026M,
                lo = market_p25_2026M, hi = market_p75_2026M),
      transmute(d, deal, what = "Current value", value = current_value_2026M,
                lo = current_p25_2026M, hi = current_p75_2026M),
      transmute(d, deal, what = "Actual APY", value = apy_2026M, lo = NA, hi = NA)
    ) |>
      filter(!is.na(value)) |>
      mutate(what = factor(what, levels = c("Actual APY", "Market value (median)", "Current value")))
    validate(need(nrow(long) > 0, "No values to chart for this player."))
    pd <- position_dodge(width = 0.55)
    ggplot(long, aes(deal, value, color = what)) +
      geom_errorbar(aes(ymin = lo, ymax = hi), position = pd, width = 0, linewidth = 2.2,
                    alpha = 0.3, na.rm = TRUE) +
      geom_point(position = pd, size = 3.8) +
      scale_color_manual(values = c("Actual APY" = INK, "Market value (median)" = BLUE,
                                    "Current value" = ORANGE)) +
      scale_y_continuous(labels = \(x) paste0("$", x, "M"), limits = c(0, NA),
                         expand = expansion(mult = c(0, 0.08))) +
      labs(x = NULL, y = "Per year (2026-cap $)") +
      theme_cva()
  }, res = 96)

  output$player_table <- renderTable({
    player_rows() |>
      transmute(
        Year = as.character(year_signed), Team = current_team, Type = contract_type,
        Yrs = as.character(years), APY = fmt_M(apy_2026M),
        `Market value` = fmt_M(market_value_2026M),
        `25th–75th` = fmt_range(market_p25_2026M, market_p75_2026M),
        `Price grade` = pill(price_verdict),
        Guaranteed = fmt_M(gtd_2026M),
        `Gtd grade` = pill(gtd_verdict),
        `Realized grade` = pill(realized_verdict),
        `Current value` = fmt_M(current_value_2026M),
        `Current 25th–75th` = fmt_range(current_p25_2026M, current_p75_2026M))
  }, sanitize.text.function = identity, striped = FALSE, hover = TRUE, spacing = "s", width = "100%")

  # ------------------------------------------------------- Contract finder tab
  finder_rows <- reactive({
    d <- grades |>
      filter(price_verdict %in% graded_verdicts,
             between(year_signed, input$f_years[1], input$f_years[2]))
    if (input$f_pos  != "All")     d <- filter(d, pos_group == input$f_pos)
    if (input$f_team != "All")     d <- filter(d, current_team == input$f_team)
    if (input$f_verdict != "All")  d <- filter(d, price_verdict == input$f_verdict)
    if (input$f_active)            d <- filter(d, contract_active_2026)
    d
  })

  output$finder_plot <- renderPlot({
    d <- finder_rows()
    validate(need(nrow(d) > 0, "No contracts match these filters."))
    rng <- range(c(d$apy_2026M, d$market_value_2026M), na.rm = TRUE)
    money_breaks <- c(1, 2, 3, 5, 10, 20, 30, 50, 75, 100, 150)
    ggplot(d, aes(market_value_2026M, apy_2026M, color = price_verdict)) +
      geom_abline(slope = 1, intercept = 0, color = "#c2c2c2", linewidth = 0.6) +
      geom_point(size = 2.6, alpha = 0.8) +
      scale_color_manual(values = VERDICT_COLORS, drop = FALSE) +
      # log scale spreads out the many smaller deals; equal limits keep the
      # diagonal a true "paid exactly the market median" line
      scale_x_log10(breaks = money_breaks, labels = \(x) paste0("$", x, "M"), limits = rng) +
      scale_y_log10(breaks = money_breaks, labels = \(x) paste0("$", x, "M"), limits = rng) +
      labs(x = "Market value at signing (median, log scale)", y = "Actual APY (log scale)") +
      theme_cva() +
      theme(panel.grid.major.x = element_line(color = GRID, linewidth = 0.4))
  }, res = 96)

  output$finder_hover_text <- renderUI({
    req(input$finder_hover)
    pt <- nearPoints(finder_rows(), input$finder_hover,
                     xvar = "market_value_2026M", yvar = "apy_2026M", maxpoints = 1, threshold = 12)
    if (nrow(pt) == 0) return(span(class = "note", "Hover a dot to see the deal."))
    HTML(paste0("<strong>", pt$player, "</strong> (", pt$position, ", ", pt$current_team, ") · ",
                pt$year_signed, ", ", pt$years, " yrs · APY ", fmt_M(pt$apy_2026M),
                " vs. market ", fmt_M(pt$market_value_2026M),
                " (", fmt_range(pt$market_p25_2026M, pt$market_p75_2026M), ") ", pill(pt$price_verdict)))
  })

  output$finder_table <- renderDT({
    finder_rows() |>
      arrange(desc(apy_2026M)) |>
      transmute(Player = player, Pos = pos_group, Team = current_team, Year = year_signed,
                Yrs = years, Type = contract_type,
                `APY ($M)` = round(apy_2026M, 1),
                `Market ($M)` = round(market_value_2026M, 1),
                `25th–75th` = fmt_range(market_p25_2026M, market_p75_2026M),
                `Surplus ($M)` = round(price_surplus_2026M, 1),
                `Price grade` = pill(price_verdict),
                `Realized grade` = pill(realized_verdict),
                Confidence = model_confidence) |>
      datatable(rownames = FALSE, escape = FALSE, style = "auto",
                options = list(pageLength = 15, scrollX = TRUE, order = list()))
  })

  # ------------------------------------------------------------------ Team tab
  pal <- reactive(team_palette(input$team))

  # CSS that recolors only the Team tab (tiles, card titles) in the team's colors
  output$team_style <- renderUI({
    p <- pal()
    tags$style(HTML(paste0(
      "#team-page .stat { border-top-color: ", p$primary, "; }",
      "#team-page .card-header { color: ", p$ink, "; border-bottom: 2px solid ", p$second, "33; }")))
  })

  output$team_banner <- renderUI({
    p <- pal()
    div(class = "team-banner",
        style = paste0("background:", p$primary, "; color:", p$text,
                       "; border-left: 10px solid ", p$second, ";"),
        div(class = "tn", p$name),
        div(class = "ts", paste(p$sub, "· 2026 active contracts")))
  })

  team_rows <- reactive({
    grades |>
      filter(contract_active_2026, current_team == input$team) |>
      mutate(current_surplus = current_value_2026M - apy_2026M)
  })

  output$team_stats <- renderUI({
    d <- team_rows()
    stat_tiles(
      "Active contracts"    = nrow(d),
      "Total APY"           = fmt_M(sum(d$apy_2026M, na.rm = TRUE)),
      "Current value"       = fmt_M(sum(d$current_value_2026M, na.rm = TRUE)),
      "Net surplus"         = fmt_signed(sum(d$current_surplus, na.rm = TRUE)),
      "Bargains / Overpaid" = paste0(sum(d$realized_verdict == "Bargain"), " / ",
                                     sum(d$realized_verdict == "Overpaid"))
    )
  })

  output$team_plot <- renderPlot({
    d <- team_rows() |>
      filter(!is.na(current_surplus)) |>
      slice_max(abs(current_surplus), n = 25) |>
      mutate(label = paste0(player, " (", pos_group, ")"),
             label = fct_reorder(label, current_surplus),
             side  = factor(if_else(current_surplus >= 0, "Worth more than paid", "Paid more than worth"),
                            levels = c("Worth more than paid", "Paid more than worth")))
    validate(need(nrow(d) > 0, "No active contracts with a current value."))
    ggplot(d, aes(current_surplus, label, fill = side)) +
      geom_col(width = 0.7) +
      geom_vline(xintercept = 0, color = "#c2c2c2") +
      scale_fill_manual(values = c("Worth more than paid" = pal()$primary,
                                   "Paid more than worth" = pal()$second)) +
      scale_x_continuous(labels = \(x) paste0(if_else(x >= 0, "+$", "−$"), abs(x), "M")) +
      labs(x = "Current value minus APY (2026-cap $)", y = NULL,
           subtitle = "25 largest gaps among active contracts") +
      theme_cva() +
      theme(panel.grid.major.y = element_blank(),
            panel.grid.major.x = element_line(color = GRID, linewidth = 0.4))
  }, res = 96)

  output$team_table <- renderDT({
    team_rows() |>
      arrange(desc(apy_2026M)) |>
      transmute(Player = player, Pos = pos_group, Signed = year_signed, Yrs = years,
                Type = contract_type,
                `APY ($M)` = round(apy_2026M, 1),
                `Current value ($M)` = round(current_value_2026M, 1),
                `Current 25th–75th` = fmt_range(current_p25_2026M, current_p75_2026M),
                `Gap ($M)` = round(current_surplus, 1),
                `Price grade` = pill(price_verdict),
                `Realized grade` = pill(realized_verdict)) |>
      datatable(rownames = FALSE, escape = FALSE, style = "auto",
                options = list(pageLength = 15, scrollX = TRUE, order = list()))
  })

  # -------------------------------------------------------- Model accuracy tab
  output$acc_stats <- renderUI({
    r2   <- 1 - sum((backtest$actual_pct - backtest$pred_pct)^2) /
                sum((backtest$actual_pct - mean(backtest$actual_pct))^2)
    miss <- median(abs(backtest$actual_pct / backtest$pred_pct - 1)) * 100
    stat_tiles(
      "Contracts tested"   = format(nrow(backtest), big.mark = ","),
      "R² (out of sample)" = sprintf("%.2f", r2),
      "Typical miss"       = paste0(round(miss), "%"),
      "Test periods"       = n_distinct(backtest$test_period)
    )
  })

  output$acc_plot <- renderPlot({
    d <- backtest |> mutate(pred = pred_pct / 100 * CAP_2026, actual = actual_pct / 100 * CAP_2026)
    ggplot(d, aes(pred, actual)) +
      geom_abline(slope = 1, intercept = 0, color = "#c2c2c2", linewidth = 0.6) +
      geom_point(color = NAVY, alpha = 0.3, size = 1.8) +
      scale_x_log10(labels = \(x) paste0("$", x, "M")) +
      scale_y_log10(labels = \(x) paste0("$", x, "M")) +
      labs(x = "Predicted APY (log scale)", y = "Actual APY (log scale)") +
      theme_cva() +
      theme(panel.grid.major.x = element_line(color = GRID, linewidth = 0.4))
  }, res = 96)

  output$acc_table <- renderTable({
    validation |>
      mutate(pos_group = factor(pos_group, levels = POS_ORDER)) |>
      arrange(pos_group) |>
      transmute(Position = as.character(pos_group),
                `Contracts tested` = as.character(as.integer(n_test_deals)),
                `R²` = sprintf("%.2f", test_r2),
                `Typical miss` = paste0(round(typical_miss_pct), "%"),
                `Avg miss` = fmt_M(mae_2026M),
                Confidence = model_confidence)
  }, hover = TRUE, spacing = "s", width = "100%")
}

shinyApp(ui, server)
