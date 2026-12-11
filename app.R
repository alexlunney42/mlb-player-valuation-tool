
# Packages
library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(reactable)
library(htmltools)
library(scales)
library(mlbplotR)


# LOAD DATA 

app_data <- readRDS("app_data.rds")

players_2026  <- app_data$players_2026
war_history   <- app_data$war_history
contracts     <- app_data$contracts
fa_class_2027 <- app_data$fa_class_2027


# HEADSHOTS AND TEAM LOGOS

headshots <- load_headshots()
teams <- load_mlb_teams()

# Cot's and FanGraphs abbreviations -> mlbplotR abbreviations
standardize_team <- function(x) {
  case_when(
    # Cot's
    x == "ANA" ~ "LAA", x == "ARI" ~ "AZ",  x == "CHA" ~ "CWS",
    x == "CHN" ~ "CHC", x == "KCA" ~ "KC",  x == "LAN" ~ "LAD",
    x == "NYA" ~ "NYY", x == "NYN" ~ "NYM", x == "OAK" ~ "ATH",
    x == "SDN" ~ "SD",  x == "SFN" ~ "SF",  x == "SLN" ~ "STL",
    x == "TBA" ~ "TB",  x == "WAS" ~ "WSH",
    # FanGraphs
    x == "KCR" ~ "KC",  x == "SDP" ~ "SD",  x == "SFG" ~ "SF",
    x == "TBR" ~ "TB",  x == "WSN" ~ "WSH", x == "CHW" ~ "CWS",
    TRUE ~ x
  )
}

team_logos <- teams |>
  select(team_abbr, team_logo_espn) |>
  distinct(team_abbr, .keep_all = TRUE)

# Character ids so the join works whatever type each table uses
headshot_tbl <- headshots |>
  transmute(pid = as.character(fangraphs_id), espn_headshot) |>
  filter(!is.na(pid)) |>
  distinct(pid, .keep_all = TRUE)


# ---- 2026 players ----
players_2026 <- players_2026 |>
  mutate(
    key = paste(type, playerid, sep = "_"),          # unique id (Ohtani has 2 rows)
    pid = as.character(playerid),
    team_abbr = standardize_team(team_name),
    proj_3yr = predicted_war_1 + predicted_war_2 + predicted_war_3,
    # Display label: "2B/SS · Bats L" for hitters, "LHP · SP" for pitchers
    bats_label = case_when(hand == "B" ~ "Switch", TRUE ~ hand),
    pos_label = case_when(
      type == "Hitter" & !is.na(hand) ~ paste0(position, " · Bats ", bats_label),
      type == "Hitter" ~ position,
      !is.na(hand) ~ paste0(hand, "HP · ", pos_group),
      TRUE ~ pos_group
    )
  ) |>
  left_join(headshot_tbl, by = "pid") |>
  left_join(team_logos |> rename(team_logo = team_logo_espn), by = "team_abbr")


# ---- Past contracts (2016-2026) ----
contracts <- contracts |>
  mutate(
    # "Last, First" -> "First Last"
    name = str_replace(player, "^([^,]+),\\s*(.+)$", "\\2 \\1"),
    pid = as.character(playerid),
    new_team_abbr = standardize_team(new_club)
  ) |>
  left_join(headshot_tbl, by = "pid") |>
  left_join(team_logos |> rename(new_team_abbr = team_abbr, new_team_logo = team_logo_espn),
            by = "new_team_abbr")


# ---- 2027 free-agent class ----
fa_class_2027 <- fa_class_2027 |>
  mutate(
    key = paste(type, playerid, sep = "_"),
    pid = as.character(playerid),
    old_team_abbr = standardize_team(old_club),
    new_team_abbr = standardize_team(new_club),
    proj_3yr = predicted_war_1 + predicted_war_2 + predicted_war_3,
    war_per_m = predicted_war_1 / fair_aav_m
  ) |>
  left_join(headshot_tbl, by = "pid") |>
  left_join(team_logos |> rename(old_team_abbr = team_abbr, old_team_logo = team_logo_espn),
            by = "old_team_abbr") |>
  left_join(team_logos |> rename(new_team_abbr = team_abbr, new_team_logo = team_logo_espn),
            by = "new_team_abbr") |>
  left_join(players_2026 |> select(key, pos_label), by = "key")

# Keys of the 2027 free agents still available
fa_available_keys <- fa_class_2027 |>
  filter(status == "Available") |>
  pull(key)

# Words for each role in sentences and legends
role_word <- c(Hitter = "hitter", Starter = "starting pitcher", Reliever = "relief pitcher")


# OVERVIEW HEADLINES 

top_player <- players_2026 |>
  arrange(desc(predicted_war_1)) |>
  slice(1)

best_available <- fa_class_2027 |>
  filter(status == "Available", !is.na(predicted_war_1)) |>
  arrange(desc(predicted_war_1)) |>
  slice(1)

best_bargain <- contracts |>
  filter(!is.na(over_under_m)) |>
  arrange(over_under_m) |>
  slice(1)

live_test <- fa_class_2027 |>
  filter(status == "Signed", !is.na(fair_aav_m)) |>
  summarise(
    n = n(),
    mae = mean(abs(aav_m - fair_aav_m)),
    market_gap = mean(aav_m) / mean(fair_aav_m) - 1
  )


# COLORS, THEME AND SMALL HELPERS

RED   <- "#9A202B"
BLUE  <- "#07448F"
GREEN <- "#1F6F3A"
GREY  <- "#5B6270"

app_theme <- bs_theme(
  version = 5,
  primary = BLUE,
  base_font = font_google("Inter"),
  bg = "#F5F6F8",
  fg = "#1A1D23"
)

# $ in millions, e.g. 24.31 -> "$24.3M"
fmt_m <- function(x) paste0("$", formatC(x, format = "f", digits = 1), "M")

# Headshot + name cell for tables
player_cell <- function(name, img_url) {
  div(
    style = "display: flex; align-items: center; gap: 10px;",
    if (!is.na(img_url)) {
      img(src = img_url,
          style = "width: 34px; height: 34px; object-fit: cover; border-radius: 50%; background: #DCE2EA;")
    } else {
      div(style = "width: 34px; height: 34px; border-radius: 50%; background: #DCE2EA;")
    },
    span(style = "font-weight: 600;", name)
  )
}

# Logo + team cell for tables
logo_cell <- function(abbr, logo_url) {
  div(
    style = "display: flex; align-items: center; gap: 8px;",
    if (!is.na(logo_url)) {
      img(src = logo_url, style = "width: 26px; height: 26px; object-fit: contain;")
    },
    span(abbr)
  )
}

# Put reactable search boxes on the left, above the Player column
search_left <- reactableTheme(
  searchInputStyle = list(alignSelf = "flex-start", width = "280px", marginLeft = 0)
)

# Verdict from the +/- 10% rule
get_verdict <- function(offer, fair) {
  pct <- (offer - fair) / fair
  case_when(
    pct > 0.10  ~ "Overpay",
    pct < -0.10 ~ "Bargain",
    TRUE        ~ "Fair"
  )
}

verdict_color <- function(v) {
  case_when(v == "Overpay" ~ RED, v == "Bargain" ~ GREEN, TRUE ~ BLUE)
}

# Headline card for the Overview
headline_card <- function(label, value, detail, link_id, link_text) {
  card(
    card_body(
      div(style = paste0("font-size: 13px; color: ", GREY, ";"), label),
      div(style = paste0("font-size: 22px; font-weight: 700; color: ", RED, ";"), value),
      div(style = paste0("font-size: 13px; color: ", GREY, ";"), detail),
      actionLink(link_id, paste(link_text, "→"),
                 style = "font-size: 13px; font-weight: 600; text-decoration: none;")
    )
  )
}

# Player card (Player Projections and Contract Evaluator sidebars)
player_card <- function(r) {
  # Free agents show their last club, everyone else their team
  team_text <- if (r$key %in% fa_available_keys) paste("Last club:", r$team_name) else r$team_name

  div(
    style = "background: #FFFFFF; border: 1px solid #E2E5EA; border-radius: 10px; padding: 14px;",
    div(
      style = "display: flex; align-items: center; gap: 12px; margin-bottom: 10px;",
      if (!is.na(r$espn_headshot)) {
        img(src = r$espn_headshot,
            style = "width: 60px; height: 60px; border-radius: 50%; object-fit: cover; background: #DCE2EA;")
      },
      div(
        style = "flex: 1;",
        div(style = "font-weight: 700; font-size: 16px;", r$player_name),
        div(style = paste0("font-size: 13px; color: ", GREY, ";"), r$pos_label),
        div(style = paste0("font-size: 13px; color: ", GREY, ";"), team_text)
      ),
      if (!is.na(r$team_logo)) img(src = r$team_logo, style = "width: 38px; height: 38px; object-fit: contain;")
    ),
    div(
      style = "display: grid; grid-template-columns: 1fr 1fr; gap: 8px; font-size: 13px;",
      div(div(style = paste0("color: ", GREY, ";"), "Age (2026)"), strong(r$age)),
      div(div(style = paste0("color: ", GREY, ";"), "2026 WAR"), strong(formatC(r$war, format = "f", digits = 1))),
      div(div(style = paste0("color: ", GREY, ";"), "3-season avg WAR"), strong(formatC(r$war_3yr, format = "f", digits = 1))),
      div(div(style = paste0("color: ", GREY, ";"), "Projected AAV"), strong(fmt_m(r$fair_aav_m)))
    )
  )
}

# Choices for player pickers: label "Name (Team)", value = key
make_choices <- function(df) {
  df <- df |> arrange(desc(predicted_war_1))
  setNames(df$key, paste0(df$player_name, " (", df$team_name, ")"))
}

all_teams <- sort(unique(players_2026$team_name))
pos_choices <- c("Any", "C", "1B/DH", "2B", "3B", "SS", "OF", "SP", "RP")


# UI

ui <- page_navbar(
  id = "tabs",
  title = "MLB Player Valuation Tool",
  theme = app_theme,
  bg = RED,
  fillable = FALSE,      # let pages scroll instead of squeezing cards into the window

  # TAB 0: OVERVIEW
  nav_panel(
    "Overview",
    div(
      style = "max-width: 1240px; margin: 0 auto; padding: 24px 8px;",

      h1("MLB Player Valuation Tool", style = "font-size: 34px; font-weight: 700; margin-bottom: 20px;"),

      h4("What's inside", style = "font-weight: 700;"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        card(card_body(strong("Player Projections", style = paste0("color: ", BLUE, ";")),
                       p("See projected WAR for the next three seasons for any player, plus the league's biggest projected risers and decliners."))),
        card(card_body(strong("Contract Evaluator", style = paste0("color: ", BLUE, ";")),
                       p("Enter a proposed contract to get a verdict, the surplus versus the market, the cost per projected WAR, and the most similar signed contracts."))),
        card(card_body(strong("Free-Agent Board", style = paste0("color: ", BLUE, ";")),
                       p("Browse the 2027 free-agent class: who is still available, how they are projected to perform, and what they are projected to cost."))),
        card(card_body(strong("Market Check", style = paste0("color: ", BLUE, ";")),
                       p("Compare every 2022–26 free-agent contract with the model's projection to find the biggest overpays and bargains.")))
      ),

      h4("2027 offseason at a glance", style = "margin-top: 24px; font-weight: 700;"),

      layout_columns(
        col_widths = c(3, 3, 3, 3),
        headline_card(
          "Top projected player, 2027",
          top_player$player_name,
          paste0(round(top_player$predicted_war_1, 1), " WAR projected · ",
                 top_player$team_name, " · age ", top_player$age),
          "go_proj", "View projection"),
        headline_card(
          "Best available free agent",
          best_available$player_name,
          paste0(round(best_available$predicted_war_1, 1), " proj. WAR · projected AAV ",
                 fmt_m(best_available$fair_aav_m)),
          "go_board", "Open board"),
        headline_card(
          "Biggest recent bargain",
          paste0(best_bargain$name, ", ", best_bargain$fa_year),
          paste0("Signed ", fmt_m(best_bargain$aav_m), " · model ", fmt_m(best_bargain$pred_aav_m)),
          "go_market", "See market check"),
        headline_card(
          "Live test on 2027 signings",
          paste0(fmt_m(live_test$mae), " error"),
          paste0("Average miss on ", live_test$n, " deals the model never saw"),
          "go_board2", "See signings")
      ),

      p("Data: FanGraphs player stats 2002–2026 (hitters 100+ PA, pitchers 30+ IP; 2020 excluded) and
         Cot's Baseball Contracts free agents 2016–2027.",
        style = paste0("font-size: 13px; color: ", GREY,
                       "; border-top: 1px solid #E2E5EA; padding-top: 16px; margin-top: 16px; margin-bottom: 4px;")),
      p(strong("2026 market-adjusted AAV"), " = AAV × (2026 average MLB salary ÷ average MLB salary the season
         before the contract was signed), using Cot's Opening Day averages.",
        style = paste0("font-size: 13px; color: ", GREY, ";"))
    )
  ),

  # -------------------------------------------------------
  # TAB 1: PLAYER PROJECTIONS
  # -------------------------------------------------------
  nav_panel(
    "Player Projections",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 300,
        radioButtons("proj_type", "Player type",
                     choices = c("Hitters" = "Hitter", "Pitchers" = "Pitcher"),
                     selected = "Hitter", inline = TRUE),
        selectInput("proj_team", "Team", choices = c("All teams", all_teams)),
        selectizeInput("proj_player", "Player", choices = NULL),
        uiOutput("proj_card"),
        actionButton("proj_to_contract", "Evaluate a contract →", class = "btn-primary")
      ),

      uiOutput("proj_boxes"),

      card(
        full_screen = TRUE,
        card_header("Actual and projected WAR"),
        plotlyOutput("proj_plot", height = "520px")
      ),

      card(
        card_header(
          div(
            style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px;",
            span("Projected movers, 2026 → 2027"),
            radioButtons("movers_view", NULL, choices = c("Risers", "Decliners"),
                         selected = "Risers", inline = TRUE)
          )
        ),
        p("Follows the player-type and team filters. Click a player to load his projection.",
          style = paste0("font-size: 13px; color: ", GREY, "; margin: 8px 16px 0;")),
        reactableOutput("movers_table")
      )
    )
  ),

  # TAB 2: CONTRACT EVALUATOR
  
  nav_panel(
    "Contract Evaluator",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 300,
        h5("Proposed contract", style = "font-weight: 700;"),
        radioButtons("ce_pool", "Show players",
                     choices = c("2027 free agents (available)" = "fa", "All 2026 players" = "all"),
                     selected = "fa"),
        selectizeInput("ce_player", "Player", choices = NULL),
        uiOutput("ce_card"),
        numericInput("ce_offer", "Offer AAV ($M)", value = 20, min = 0.5, step = 0.5),
        numericInput("ce_years", "Years", value = 3, min = 1, max = 12, step = 1),
        p("Verdict: within ±10% of projected AAV is Fair; more than 10% below is a Bargain,
           more than 10% above is an Overpay. Surplus = (projected AAV − offer) × years.
           Years 4+ reuse the year-3 WAR projection.",
          style = paste0("font-size: 12px; color: ", GREY, ";"))
      ),

      uiOutput("ce_verdict"),

      card(
        card_header("Offer vs. the market"),
        plotlyOutput("ce_scatter", height = "500px"),
        p("AAVs are in 2026 market-adjusted dollars: each contract is scaled by the 2026 average MLB salary divided by
           the average salary the season before it was signed (Cot's Opening Day averages). For example,
           a $20M deal from the 2017–18 offseason counts as about $23.2M today.",
          style = paste0("font-size: 13px; color: ", GREY, "; margin: 0 16px 12px;"))
      ),

      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Year by year"), tableOutput("ce_years_table")),
        card(card_header("Cost per projected WAR"), plotlyOutput("ce_cost_plot", height = "320px"))
      ),

      card(
        card_header("Comparable signed contracts"),
        uiOutput("ce_comp_summary"),
        reactableOutput("ce_comps")
      )
    )
  ),

  # TAB 3: FREE-AGENT BOARD
  nav_panel(
    "Free-Agent Board",
    div(
      style = "padding: 8px;",
      h3("2027 Free-Agent Class", style = "font-weight: 700;"),
      p(paste0("Cot's free agents as of 12/2/26: ",
               sum(fa_class_2027$status == "Available"), " still available, ",
               sum(fa_class_2027$status == "Signed"), " already signed (players with a 2026 projection)."),
        style = paste0("color: ", GREY, ";")),

      card(
        style = "overflow: visible;",
        card_body(
          style = "overflow: visible;",
          layout_columns(
            col_widths = c(2, 3, 2, 2, 3),
            selectInput("fa_role", "Role", choices = c("All", "Hitter", "Starter", "Reliever"), selectize = FALSE),
            selectInput("fa_pos", "Position", choices = pos_choices, selectize = FALSE),
            numericInput("fa_age", "Max age", value = 40, min = 20, max = 45),
            numericInput("fa_budget", "Max projected AAV ($M)", value = 60, min = 1),
            selectInput("fa_sort", "Sort by",
                        choices = c("2027 proj. WAR", "3-yr proj. WAR", "WAR per $M", "Projected AAV"),
                        selectize = FALSE)
          )
        )
      ),

      navset_card_tab(
        id = "fa_tabs",
        nav_panel(
          "Still available",
          p("Click a player to evaluate a contract for him.",
            style = paste0("font-size: 13px; color: ", GREY, "; margin: 8px 0 0;")),
          reactableOutput("fa_table")
        ),
        nav_panel(
          "Signed",
          p("Live test on deals the model never saw.",
            style = paste0("font-size: 13px; color: ", GREY, "; margin: 8px 0 0;")),
          layout_columns(
            col_widths = c(3, 3),
            div(div(style = paste0("font-size: 12px; color: ", GREY, ";"), "Average miss"),
                div(style = "font-size: 22px; font-weight: 700;", fmt_m(live_test$mae))),
            div(div(style = paste0("font-size: 12px; color: ", GREY, ";"), "Market vs. model"),
                div(style = paste0("font-size: 22px; font-weight: 700; color: ", RED, ";"),
                    paste0(ifelse(live_test$market_gap > 0, "+", ""),
                           round(100 * live_test$market_gap), "%")))
          ),
          reactableOutput("fa_signed")
        )
      )
    )
  ),

  # TAB 4: MARKET CHECK
  nav_panel(
    "Market Check",
    div(
      style = "padding: 8px;",
      h3("Market Check: who overpaid?", style = "font-weight: 700;"),
      p("2022–26 free-agent deals compared with what the model predicted without seeing them.
         All AAVs in 2026 market-adjusted dollars.",
        style = paste0("color: ", GREY, ";")),

      card(
        style = "overflow: visible;",
        card_body(
          style = "overflow: visible;",
          layout_columns(
            col_widths = c(6, 3),
            sliderInput("mc_years", "FA years", min = 2022, max = 2026,
                        value = c(2022, 2026), step = 1, sep = ""),
            selectInput("mc_role", "Role", choices = c("All", "Hitter", "Starter", "Reliever"), selectize = FALSE)
          )
        )
      ),

      navset_card_tab(
        id = "mc_tabs",
        nav_panel(
          "Biggest overpays",
          p("Paid well above the model.",
            style = paste0("font-size: 13px; color: ", GREY, "; margin: 8px 0 0;")),
          reactableOutput("mc_over")
        ),
        nav_panel(
          "Biggest bargains",
          p("Paid well below the model.",
            style = paste0("font-size: 13px; color: ", GREY, "; margin: 8px 0 0;")),
          reactableOutput("mc_under")
        )
      )
    )
  )
)


# SERVER

server <- function(input, output, session) {

  # OVERVIEW LINKS

  observeEvent(input$go_proj, {
    updateRadioButtons(session, "proj_type", selected = top_player$type)
    nav_select("tabs", "Player Projections")
  })
  observeEvent(input$go_board,  nav_select("tabs", "Free-Agent Board"))
  observeEvent(input$go_board2, {
    nav_select("tabs", "Free-Agent Board")
    nav_select("fa_tabs", "Signed")
  })
  observeEvent(input$go_market, nav_select("tabs", "Market Check"))


  
  # PLAYER PROJECTIONS

  # Players matching the type + team filters
  proj_pool <- reactive({
    d <- players_2026 |> filter(type == input$proj_type)
    if (input$proj_team != "All teams") {
      d <- d |> filter(team_name == input$proj_team)
    }
    d
  })

  # Update the player picker when filters change
  observe({
    d <- proj_pool()
    updateSelectizeInput(session, "proj_player", choices = make_choices(d),
                         selected = d$key[which.max(d$predicted_war_1)])
  })

  # The selected player (one row)
  proj_row <- reactive({
    req(input$proj_player)
    players_2026 |> filter(key == input$proj_player)
  })

  # ---- Player card ----
  output$proj_card <- renderUI({
    r <- proj_row()
    req(nrow(r) == 1)
    player_card(r)
  })

  # ---- Value boxes ----
  output$proj_boxes <- renderUI({
    r <- proj_row()
    req(nrow(r) == 1)

    change_text <- function(now, before, label) {
      d <- now - before
      paste0(ifelse(d >= 0, "+", "−"), formatC(abs(d), format = "f", digits = 1), " vs. ", label)
    }

    stat_tile <- function(label, value, detail, color) {
      div(
        style = "background: #FFFFFF; border: 1px solid #E2E5EA; border-radius: 10px; padding: 12px 16px;",
        div(style = paste0("font-size: 13px; color: ", GREY, ";"), label),
        div(style = paste0("font-size: 28px; font-weight: 700; color: ", color, ";"), value),
        div(style = paste0("font-size: 13px; color: ", GREY, ";"), detail)
      )
    }

    layout_columns(
      col_widths = c(3, 3, 3, 3),
      stat_tile("2027 projected WAR", formatC(r$predicted_war_1, format = "f", digits = 1),
                change_text(r$predicted_war_1, r$war, "2026"), RED),
      stat_tile("2028 projected WAR", formatC(r$predicted_war_2, format = "f", digits = 1),
                change_text(r$predicted_war_2, r$predicted_war_1, "2027"), RED),
      stat_tile("2029 projected WAR", formatC(r$predicted_war_3, format = "f", digits = 1),
                change_text(r$predicted_war_3, r$predicted_war_2, "2028"), RED),
      stat_tile("3-season total", formatC(r$proj_3yr, format = "f", digits = 1),
                "projected WAR, 2027–29", BLUE)
    )
  })

  #  Actual + projected WAR chart 
  output$proj_plot <- renderPlotly({
    r <- proj_row()
    req(nrow(r) == 1)

    hist <- war_history |>
      filter(type == r$type, playerid == r$playerid) |>
      arrange(season)

    proj <- tibble(
      season = c(2026, 2027, 2028, 2029),
      war = c(r$war, r$predicted_war_1, r$predicted_war_2, r$predicted_war_3)
    )

    plot_ly() |>
      add_trace(
        data = hist, x = ~season, y = ~war, type = "scatter", mode = "lines+markers",
        name = "Actual", line = list(color = RED, width = 3),
        marker = list(color = RED, size = 8),
        text = ~paste0(season, " (age ", age, ", ", team_name, ")<br>WAR: ", round(war, 1)),
        hoverinfo = "text"
      ) |>
      add_trace(
        data = proj, x = ~season, y = ~war, type = "scatter", mode = "lines+markers",
        name = "Projected", line = list(color = BLUE, width = 3, dash = "dash"),
        marker = list(color = BLUE, size = 8),
        text = ~paste0(season, "<br>WAR: ", round(war, 1)),
        hoverinfo = "text"
      ) |>
      layout(
        font = list(size = 14),
        xaxis = list(title = "", dtick = 1, tickformat = "d"),
        yaxis = list(title = "WAR", zeroline = TRUE, zerolinecolor = "#C9CED6"),
        legend = list(orientation = "h", x = 0, y = 1.08),
        margin = list(t = 40),
        shapes = list(list(type = "line", x0 = 2026.5, x1 = 2026.5, yref = "paper", y0 = 0, y1 = 1,
                           line = list(color = "#A9AFB9", dash = "dot"))),
        hovermode = "closest"
      )
  })

  #  Movers table 
  movers_data <- reactive({
    d <- proj_pool() |>
      select(key, player_name, espn_headshot, pos_label, team_name, age, war, predicted_war_1, war_change_1yr)
    if (input$movers_view == "Risers") {
      d |> arrange(desc(war_change_1yr)) |> head(10)
    } else {
      d |> arrange(war_change_1yr) |> head(10)
    }
  })

  output$movers_table <- renderReactable({
    d <- movers_data()
    change_col <- if (input$movers_view == "Risers") GREEN else RED

    reactable(
      d,
      pagination = FALSE,
      highlight = TRUE,
      onClick = JS("function(rowInfo) { Shiny.setInputValue('mover_click', rowInfo.values.key, {priority: 'event'}) }"),
      rowStyle = list(cursor = "pointer"),
      columns = list(
        key = colDef(show = FALSE),
        espn_headshot = colDef(show = FALSE),
        player_name = colDef(name = "Player", minWidth = 200,
                             cell = function(value, index) player_cell(value, d$espn_headshot[index])),
        pos_label = colDef(name = "Position", minWidth = 140),
        team_name = colDef(name = "Team"),
        age = colDef(name = "Age", align = "right"),
        war = colDef(name = "2026 WAR", format = colFormat(digits = 1), align = "right"),
        predicted_war_1 = colDef(name = "2027 proj.", format = colFormat(digits = 1), align = "right"),
        war_change_1yr = colDef(name = "Change", align = "right",
                                cell = function(value) paste0(ifelse(value >= 0, "+", ""), formatC(value, format = "f", digits = 1)),
                                style = list(color = change_col, fontWeight = 600))
      )
    )
  })

  observeEvent(input$mover_click, {
    updateSelectizeInput(session, "proj_player", selected = input$mover_click)
  })

  # Send the selected player to the Contract Evaluator
  observeEvent(input$proj_to_contract, {
    ce_wanted(input$proj_player)
    if (input$proj_player %in% fa_class_2027$key[fa_class_2027$status == "Available"]) {
      updateRadioButtons(session, "ce_pool", selected = "fa")
    } else {
      updateRadioButtons(session, "ce_pool", selected = "all")
    }
    nav_select("tabs", "Contract Evaluator")
  })


  # CONTRACT EVALUATOR

  # Player we want selected (changed by the picker, the board and the projections button)
  ce_wanted <- reactiveVal(NULL)

  # Fill the player picker from the chosen pool
  observe({
    d <- players_2026
    if (input$ce_pool == "fa") d <- d |> filter(key %in% fa_available_keys)
    d <- d |>
      arrange(desc(fair_aav_m)) |>
      mutate(lab = paste0(player_name, " (", pos_label, ", ", team_name, ")"))

    want <- ce_wanted()
    sel <- if (!is.null(want) && want %in% d$key) want else d$key[1]

    updateSelectizeInput(session, "ce_player", choices = setNames(d$key, d$lab), selected = sel)
  })

  observeEvent(input$ce_player, {
    if (!identical(input$ce_player, ce_wanted())) ce_wanted(input$ce_player)
  })

  ce_row <- reactive({
    req(input$ce_player)
    players_2026 |> filter(key == input$ce_player)
  })

  output$ce_card <- renderUI({
    r <- ce_row()
    req(nrow(r) == 1)
    player_card(r)
  })

  # Default the offer to the player's projected AAV when the player changes
  observeEvent(input$ce_player, {
    r <- ce_row()
    req(nrow(r) == 1)
    updateNumericInput(session, "ce_offer", value = round(r$fair_aav_m, 1))
  })

  # ---- Year-by-year numbers ----
  ce_years_data <- reactive({
    r <- ce_row()
    req(nrow(r) == 1, input$ce_years >= 1, input$ce_offer > 0)
    n <- input$ce_years
    war_by_year <- c(r$predicted_war_1, r$predicted_war_2, r$predicted_war_3)

    tibble(
      year_num = 1:n,
      Season = 2026 + (1:n),
      Age = r$age + (1:n),
      proj_war = war_by_year[pmin(1:n, 3)],       # years 4+ reuse year 3
      Salary = input$ce_offer
    ) |>
      mutate(cost_per_war = if_else(proj_war > 0, Salary / proj_war, NA_real_))
  })

  # ---- Verdict + headline numbers ----
  output$ce_verdict <- renderUI({
    r <- ce_row()
    yd <- ce_years_data()
    offer <- input$ce_offer
    fair <- r$fair_aav_m
    verdict <- get_verdict(offer, fair)
    pct <- (offer - fair) / fair
    surplus <- (fair - offer) * input$ce_years
    total_war <- sum(yd$proj_war)
    cost_war <- if (total_war > 0) offer * input$ce_years / total_war else NA

    verdict_label <- case_when(verdict == "Fair" ~ "Fair deal",
                               verdict == "Bargain" ~ "Bargain",
                               TRUE ~ "Overpay")

    card(
      card_body(
        layout_columns(
          col_widths = c(5, 7),
          div(
            div(style = paste0("font-size: 13px; color: ", GREY, ";"), "Verdict"),
            div(style = paste0("font-size: 30px; font-weight: 700; color: ", verdict_color(verdict), ";"),
                verdict_label),
            div(style = paste0("font-size: 14px; color: ", GREY, ";"),
                paste0("Offer is ", abs(round(100 * pct)), "% ",
                       ifelse(pct >= 0, "above", "below"), " the projected AAV."))
          ),
          layout_columns(
            col_widths = c(4, 4, 4),
            div(div(style = paste0("font-size: 13px; color: ", GREY, ";"), "Projected AAV"),
                div(style = paste0("font-size: 26px; font-weight: 700; color: ", BLUE, ";"), fmt_m(fair)),
                div(style = paste0("font-size: 12px; color: ", GREY, ";"), "Stacked AAV model")),
            div(div(style = paste0("font-size: 13px; color: ", GREY, ";"), "Cost per proj. WAR"),
                div(style = "font-size: 26px; font-weight: 700;",
                    ifelse(is.na(cost_war), "—", fmt_m(cost_war))),
                div(style = paste0("font-size: 12px; color: ", GREY, ";"),
                    paste0(fmt_m(offer * input$ce_years), " ÷ ", round(total_war, 1), " WAR"))),
            div(div(style = paste0("font-size: 13px; color: ", GREY, ";"), "Surplus vs. market"),
                div(style = paste0("font-size: 26px; font-weight: 700; color: ",
                                   ifelse(surplus >= 0, GREEN, RED), ";"),
                    paste0(ifelse(surplus >= 0, "+", "−"), fmt_m(abs(surplus)))),
                div(style = paste0("font-size: 12px; color: ", GREY, ";"),
                    paste0("(", fmt_m(fair), " − ", fmt_m(offer), ") × ", input$ce_years, " yrs")))
          )
        )
      )
    )
  })

  # ---- Comps: same role, closest on last-season WAR, 3-year WAR and age ----
  ce_comps_data <- reactive({
    r <- ce_row()
    req(nrow(r) == 1)

    pool <- contracts |>
      filter(role == r$role, !is.na(war), !is.na(war_3yr), !is.na(age_fg))

    # Standardize with the pool's mean and sd so each variable counts equally
    pool |>
      mutate(
        dist = sqrt(
          ((war - r$war) / sd(war))^2 +
          ((war_3yr - r$war_3yr) / sd(war_3yr))^2 +
          ((age_fg - r$age) / sd(age_fg))^2
        ),
        match = round(100 / (1 + dist))
      ) |>
      arrange(dist) |>
      head(5)
  })

  # ---- Market scatter ----
  output$ce_scatter <- renderPlotly({
    r <- ce_row()
    req(nrow(r) == 1)
    comps <- ce_comps_data()

    pool <- contracts |>
      filter(role == r$role, !is.na(war_3yr)) |>
      mutate(hover = paste0(name, " (", fa_year, ", ", new_club, ")<br>3-yr WAR: ", round(war_3yr, 1),
                            "<br>", years, " yrs, ", fmt_m(aav_m)))

    comps <- comps |>
      mutate(hover = paste0(name, " (", fa_year, ", ", new_club, ")<br>3-yr WAR: ", round(war_3yr, 1),
                            "<br>", years, " yrs, ", fmt_m(aav_m)))

    plot_ly() |>
      add_trace(data = pool, x = ~war_3yr, y = ~aav_m, type = "scatter", mode = "markers",
                name = paste("Signed", role_word[r$role], "contracts"),
                marker = list(color = "rgba(150, 158, 170, 0.45)", size = 7),
                text = ~hover, hoverinfo = "text") |>
      add_trace(data = comps, x = ~war_3yr, y = ~aav_m, type = "scatter", mode = "markers",
                name = "Comps", marker = list(color = BLUE, size = 13, line = list(color = "#FFFFFF", width = 2)),
                text = ~hover, hoverinfo = "text") |>
      add_trace(x = r$war_3yr, y = r$fair_aav_m, type = "scatter", mode = "markers",
                name = "Projected AAV", marker = list(color = BLUE, symbol = "line-ew-open", size = 26,
                                                       line = list(width = 4, color = BLUE)),
                text = paste0("Projected AAV: ", fmt_m(r$fair_aav_m)), hoverinfo = "text") |>
      add_trace(x = r$war_3yr, y = input$ce_offer, type = "scatter", mode = "markers",
                name = "Your offer", marker = list(color = RED, symbol = "star", size = 20,
                                                   line = list(color = "#FFFFFF", width = 1)),
                text = paste0("Offer: ", fmt_m(input$ce_offer)), hoverinfo = "text") |>
      layout(
        font = list(size = 14),
        xaxis = list(title = "3-year average WAR before signing"),
        yaxis = list(title = "AAV (2026 market-adjusted $M)", tickprefix = "$", ticksuffix = "M"),
        legend = list(orientation = "h", x = 0, y = 1.1),
        margin = list(t = 40),
        hovermode = "closest"
      )
  })

  # ---- Year-by-year table ----
  output$ce_years_table <- renderTable({
    ce_years_data() |>
      transmute(
        Season = as.character(Season),
        Age = as.character(Age),
        `Proj. WAR` = formatC(proj_war, format = "f", digits = 1),
        Salary = fmt_m(Salary),
        `Cost per proj. WAR` = ifelse(is.na(cost_per_war), "—", fmt_m(cost_per_war))
      )
  }, striped = TRUE, width = "100%", align = "lrrrr")

  # ---- Cost per WAR chart ----
  output$ce_cost_plot <- renderPlotly({
    yd <- ce_years_data() |> filter(!is.na(cost_per_war))
    req(nrow(yd) > 0)

    plot_ly(yd, x = ~Season, y = ~cost_per_war, type = "scatter", mode = "lines+markers+text",
            line = list(color = RED, width = 3), marker = list(color = RED, size = 9),
            text = ~fmt_m(cost_per_war), textposition = "top center",
            hoverinfo = "text") |>
      layout(
        xaxis = list(title = "", dtick = 1, tickformat = "d"),
        yaxis = list(title = "$M per proj. WAR", rangemode = "tozero", tickprefix = "$", ticksuffix = "M"),
        font = list(size = 13),
        showlegend = FALSE
      )
  })

  # ---- Comps summary + table ----
  output$ce_comp_summary <- renderUI({
    r <- ce_row()
    comps <- ce_comps_data()
    div(
      style = "font-size: 14px; margin: 8px 16px;",
      span(style = paste0("color: ", GREY, ";"),
           paste0("The 5 closest ", role_word[r$role], " free agents who signed (2016–26), matched on last-season WAR, ",
                  "3-year average WAR and age. This player: ", round(r$war, 1), " WAR, ",
                  round(r$war_3yr, 1), " 3-yr avg, age ", r$age, ".  ")),
      br(),
      span("Comps median AAV ", strong(fmt_m(median(comps$aav_m))), " · Projected AAV ",
           strong(fmt_m(r$fair_aav_m), style = paste0("color: ", BLUE, ";")), " · Your offer ",
           strong(fmt_m(input$ce_offer), style = paste0("color: ", RED, ";")))
    )
  })

  output$ce_comps <- renderReactable({
    d <- ce_comps_data() |>
      select(name, espn_headshot, new_team_abbr, new_team_logo, fa_year, age_fg, war, war_3yr, years, aav_m, match)

    reactable(
      d,
      pagination = FALSE,
      columns = list(
        espn_headshot = colDef(show = FALSE),
        new_team_logo = colDef(show = FALSE),
        name = colDef(name = "Player", minWidth = 200,
                      cell = function(value, index) player_cell(value, d$espn_headshot[index])),
        new_team_abbr = colDef(name = "Signed with",
                               cell = function(value, index) logo_cell(value, d$new_team_logo[index])),
        fa_year = colDef(name = "FA year"),
        age_fg = colDef(name = "Age", align = "right"),
        war = colDef(name = "WAR, last season", format = colFormat(digits = 1), align = "right"),
        war_3yr = colDef(name = "WAR, 3-yr avg", format = colFormat(digits = 1), align = "right"),
        years = colDef(name = "Years", align = "right"),
        aav_m = colDef(name = "AAV (2026 market-adj.)", align = "right", cell = function(value) fmt_m(value),
                       style = list(fontWeight = 600)),
        match = colDef(name = "Match", align = "right",
                       style = list(color = BLUE, fontWeight = 600))
      )
    )
  })


  # =======================================================
  # FREE-AGENT BOARD
  # =======================================================

  fa_available <- reactive({
    d <- fa_class_2027 |>
      filter(status == "Available", !is.na(predicted_war_1),
             age_contract <= input$fa_age, fair_aav_m <= input$fa_budget)

    if (input$fa_role != "All") d <- d |> filter(role == input$fa_role)
    if (input$fa_pos != "Any")  d <- d |> filter(pos_group == input$fa_pos)

    if (input$fa_sort == "2027 proj. WAR") d <- d |> arrange(desc(predicted_war_1))
    if (input$fa_sort == "3-yr proj. WAR") d <- d |> arrange(desc(proj_3yr))
    if (input$fa_sort == "WAR per $M")     d <- d |> arrange(desc(war_per_m))
    if (input$fa_sort == "Projected AAV")       d <- d |> arrange(desc(fair_aav_m))

    d
  })

  output$fa_table <- renderReactable({
    d <- fa_available() |>
      select(key, player_name, espn_headshot, pos_label, age_contract, old_team_abbr, old_team_logo,
             predicted_war_1, proj_3yr, fair_aav_m, war_per_m)

    # Color WAR per $M by thirds of the full available class
    cuts <- quantile(fa_class_2027$war_per_m[fa_class_2027$status == "Available"],
                     c(1/3, 2/3), na.rm = TRUE)

    reactable(
      d,
      defaultPageSize = 15,
      searchable = TRUE,
      theme = search_left,
      highlight = TRUE,
      onClick = JS("function(rowInfo) { Shiny.setInputValue('board_click', rowInfo.values.key, {priority: 'event'}) }"),
      rowStyle = list(cursor = "pointer"),
      columns = list(
        key = colDef(show = FALSE),
        espn_headshot = colDef(show = FALSE),
        old_team_logo = colDef(show = FALSE),
        player_name = colDef(name = "Player", minWidth = 190,
                             cell = function(value, index) player_cell(value, d$espn_headshot[index])),
        pos_label = colDef(name = "Position", minWidth = 140),
        age_contract = colDef(name = "Age", align = "right"),
        old_team_abbr = colDef(name = "Last club",
                               cell = function(value, index) logo_cell(value, d$old_team_logo[index])),
        predicted_war_1 = colDef(name = "2027 proj. WAR", format = colFormat(digits = 1), align = "right",
                                 style = list(fontWeight = 600)),
        proj_3yr = colDef(name = "3-yr proj. WAR", format = colFormat(digits = 1), align = "right"),
        fair_aav_m = colDef(name = "Projected AAV", align = "right", cell = function(value) fmt_m(value)),
        war_per_m = colDef(name = "WAR per $M", align = "right", format = colFormat(digits = 2),
                           style = function(value) {
                             col <- if (value >= cuts[2]) GREEN else if (value < cuts[1]) RED else "#1A1D23"
                             list(color = col, fontWeight = 600)
                           })
      )
    )
  })

  # Click a board row -> evaluate a contract for that player
  observeEvent(input$board_click, {
    ce_wanted(input$board_click)
    updateRadioButtons(session, "ce_pool", selected = "fa")
    nav_select("tabs", "Contract Evaluator")
  })

  output$fa_signed <- renderReactable({
    d <- fa_class_2027 |>
      filter(status == "Signed", !is.na(fair_aav_m)) |>
      mutate(verdict = get_verdict(aav_m, fair_aav_m)) |>
      arrange(desc(aav_m)) |>
      select(player_name, espn_headshot, new_team_abbr, new_team_logo, years, aav_m, fair_aav_m, verdict)

    reactable(
      d,
      defaultPageSize = 15,
      searchable = TRUE,
      theme = search_left,
      columns = list(
        espn_headshot = colDef(show = FALSE),
        new_team_logo = colDef(show = FALSE),
        player_name = colDef(name = "Player", minWidth = 190,
                             cell = function(value, index) player_cell(value, d$espn_headshot[index])),
        new_team_abbr = colDef(name = "Club",
                               cell = function(value, index) logo_cell(value, d$new_team_logo[index])),
        years = colDef(name = "Yrs", align = "right"),
        aav_m = colDef(name = "Signed", align = "right", cell = function(value) fmt_m(value)),
        fair_aav_m = colDef(name = "Model", align = "right", cell = function(value) fmt_m(value)),
        verdict = colDef(name = "Verdict",
                         cell = function(value) {
                           span(value, style = paste0("color: ", verdict_color(value), "; font-weight: 600;"))
                         })
      )
    )
  })

  # MARKET CHECK

  mc_data <- reactive({
    d <- contracts |>
      filter(!is.na(over_under_m),
             fa_year >= input$mc_years[1], fa_year <= input$mc_years[2])
    if (input$mc_role != "All") d <- d |> filter(role == input$mc_role)
    d |>
      select(name, espn_headshot, fa_year, new_team_abbr, new_team_logo, years, aav_m, pred_aav_m, over_under_m)
  })

  mc_table <- function(d, diff_color) {
    reactable(
      d,
      pagination = FALSE,
      columns = list(
        espn_headshot = colDef(show = FALSE),
        new_team_logo = colDef(show = FALSE),
        name = colDef(name = "Player", minWidth = 180,
                      cell = function(value, index) player_cell(value, d$espn_headshot[index])),
        fa_year = colDef(name = "FA year"),
        new_team_abbr = colDef(name = "Signed with",
                               cell = function(value, index) logo_cell(value, d$new_team_logo[index])),
        years = colDef(name = "Years", align = "right"),
        aav_m = colDef(name = "AAV", align = "right", cell = function(value) fmt_m(value)),
        pred_aav_m = colDef(name = "Model", align = "right", cell = function(value) fmt_m(value)),
        over_under_m = colDef(name = "Diff ($M)", align = "right",
                              cell = function(value) paste0(ifelse(value >= 0, "+", ""), formatC(value, format = "f", digits = 1)),
                              style = list(color = diff_color, fontWeight = 600))
      )
    )
  }

  output$mc_over <- renderReactable({
    mc_table(mc_data() |> arrange(desc(over_under_m)) |> head(10), RED)
  })

  output$mc_under <- renderReactable({
    mc_table(mc_data() |> arrange(over_under_m) |> head(10), GREEN)
  })
}


# Run App
shinyApp(ui = ui, server = server)
