suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(ggplot2)
  library(DT)
  library(bslib)
  library(plotly)
  library(readr)
  library(tidyr)
  library(purrr)
  library(stringr)
})

source("R/validation.R")
source("R/ingest_csv.R")
source("R/ingest_api.R")
source("R/clean_lines.R")
source("R/metrics_betting.R")
source("R/metrics_team.R")

DEFAULT_PROVIDER <- "Bovada"
MIN_GAMES_DEFAULT <- 15
UPSET_THRESHOLD <- 0.40
SPORT_KEY <- "americanfootball_ncaaf"
MARKETS <- "h2h"

DATA_DIR <- "data"
RAW_DIR <- file.path(DATA_DIR, "raw")
PROCESSED_PATH <- file.path(DATA_DIR, "processed", "combined.csv")

load_all_data <- function() {
  csv_df <- load_csv_data(DATA_DIR)
  csv_is_sample <- isTRUE(attr(csv_df, "is_sample"))
  csv_source <- attr(csv_df, "source")

  csv_df <- csv_df %>%
    dplyr::mutate(Source = csv_source) %>%
    normalize_types()

  api_df <- NULL
  if (file.exists(PROCESSED_PATH)) {
    api_df <- readr::read_csv(PROCESSED_PATH, show_col_types = FALSE) %>%
      dplyr::mutate(Source = "api") %>%
      normalize_types()
  }

  if (!is.null(api_df) && nrow(api_df) > 0) {
    combined <- dplyr::bind_rows(
      if (csv_is_sample) NULL else csv_df,
      api_df
    )
  } else {
    combined <- csv_df
  }

  if (is.null(combined) || nrow(combined) == 0) {
    combined <- sample_data() %>% dplyr::mutate(Source = "sample")
  }

  combined %>%
    dplyr::distinct(Id, Season, LineProvider, .keep_all = TRUE)
}

ui <- bslib::page_sidebar(
  title = "Oscar Sports Dashboard",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    base_font = font_google("IBM Plex Sans"),
    heading_font = font_google("Space Grotesk"),
    code_font = font_google("IBM Plex Mono"),
    bg = "#F7F8FA",
    fg = "#111827",
    primary = "#0F766E",
    secondary = "#0EA5A5"
  ),
  sidebar = bslib::sidebar(
    width = 320,
    h5("Filters"),
    selectizeInput("season", "Season", choices = NULL, multiple = TRUE),
    selectizeInput("team", "Team", choices = NULL, multiple = TRUE),
    selectInput("home_away", "Location", choices = c("All", "Home", "Away")),
    sliderInput("min_games", "Min Games", min = 1, max = 30, value = MIN_GAMES_DEFAULT, step = 1),
    checkboxInput("include_missing_odds", "Include Missing Moneyline", value = FALSE),
    numericInput("stake", "Stake (per bet)", value = 10, min = 1, step = 1),
    sliderInput(
      "certainty_thresholds",
      "Certainty Thresholds (Games)",
      min = 5,
      max = 60,
      value = c(25, 40),
      step = 1
    ),
    hr(),
    h5("Provider"),
    selectInput(
      "provider_mode",
      "Provider Mode",
      choices = c("Selected", "Auto-dedupe", "All"),
      selected = "Selected"
    ),
    selectizeInput("provider_select", "Provider", choices = NULL, multiple = TRUE),
    selectizeInput("provider_rank", "Provider Rank (priority order)", choices = NULL, multiple = TRUE),
    hr(),
    h5("API Sync"),
    passwordInput("odds_api_key", "ODDS API Key (optional)", value = Sys.getenv("ODDS_API_KEY")),
    actionButton("api_sync", "Sync API Now", class = "btn btn-primary w-100"),
    helpText("Uses ODDS_API_KEY env var."),
    textOutput("sync_status")
  ),
  tags$style(HTML("
    .bslib-page-sidebar { padding: 1rem 1.25rem; }
    .card { border: 1px solid rgba(15, 23, 42, 0.08); box-shadow: 0 10px 25px rgba(15, 23, 42, 0.04); overflow: visible; }
    .card-header { font-weight: 600; }
    .card-body { padding: 1rem 1.25rem; overflow: visible; }
    .nav-link { font-weight: 600; }
    .dataTables_wrapper .dataTables_filter input { border-radius: 8px; }
  ")),
  uiOutput("data_banner"),
  bslib::navset_underline(
    bslib::nav_panel(
      "Overview",
      bslib::layout_column_wrap(
        width = 1 / 2,
        gap = "1rem",
        bslib::card(
          bslib::card_header("Top Win % Teams"),
          DTOutput("top_win_table")
        ),
        bslib::card(
          bslib::card_header("Top ROI Teams"),
          DTOutput("top_roi_table")
        )
      ),
      bslib::layout_column_wrap(
        width = 1 / 2,
        gap = "1rem",
        bslib::card(
          bslib::card_header("Total Profit by Season"),
          plotlyOutput("profit_by_season", height = 360)
        ),
        bslib::card(
          bslib::card_header("Edge vs Win %"),
          plotlyOutput("edge_scatter", height = 360)
        )
      ),
      bslib::card(
        bslib::card_header("Upsets & Outliers"),
        DTOutput("ups_table")
      )
    ),
    bslib::nav_panel(
      "Teams",
      bslib::layout_column_wrap(
        width = 1 / 2,
        gap = "1rem",
        bslib::card(
          bslib::card_header("Team Summary"),
          DTOutput("team_table")
        ),
        bslib::card(
          bslib::card_header("ML Correct % by Team"),
          plotlyOutput("ml_chart", height = 520)
        )
      )
    ),
    bslib::nav_panel(
      "Recommendations",
      bslib::card(
        bslib::card_header("Straight Bet Recommendations"),
        p("Based on historical ROI, edge, win rate, and stability. This is directional, not a guarantee."),
        plotlyOutput("recommend_scatter", height = 360),
        DTOutput("recommend_table")
      )
    ),
    bslib::nav_panel(
      "Team Spotlight",
      bslib::card(
        bslib::card_header("Spotlight"),
        selectizeInput("spotlight_team", "Spotlight Team", choices = NULL, multiple = FALSE),
        radioButtons(
          "spotlight_profit_view",
          "Profit View",
          choices = c("Cumulative Profit", "Per-Game Profit"),
          selected = "Cumulative Profit",
          inline = TRUE
        ),
        plotlyOutput("spotlight_profit_chart", height = 360),
        DTOutput("spotlight_table")
      )
    ),
    bslib::nav_panel(
      "Games",
      bslib::card(
        bslib::card_header("Game-Level Data"),
        DTOutput("games_table")
      )
    ),
    bslib::nav_panel(
      "Providers",
      bslib::card(
        bslib::card_header("Provider Summary"),
        DTOutput("provider_table")
      )
    ),
    bslib::nav_panel(
      "Exports",
      bslib::card(
        bslib::card_header("Download Tables"),
        downloadButton("download_team", "Team Summary CSV"),
        downloadButton("download_games", "Games CSV"),
        downloadButton("download_kpis", "KPI Summary CSV")
      )
    )
  )
)

server <- function(input, output, session) {
  sync_status <- reactiveVal("")

  raw_data <- reactiveVal(load_all_data())

  observeEvent(input$api_sync, {
    sync_status("Syncing...")
    api_key <- if (nzchar(input$odds_api_key)) input$odds_api_key else Sys.getenv("ODDS_API_KEY")
    if (api_key == "") {
      sync_status("Missing ODDS_API_KEY env var or input.")
      return()
    }
    tryCatch({
      dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)
      dir.create(dirname(PROCESSED_PATH), recursive = TRUE, showWarnings = FALSE)
      sync_api_data(
        api_key = api_key,
        raw_dir = RAW_DIR,
        processed_path = PROCESSED_PATH,
        sport_key = SPORT_KEY,
        markets = MARKETS
      )
      raw_data(load_all_data())
      sync_status("Sync complete.")
    }, error = function(err) {
      sync_status(paste("Sync failed:", err$message))
    })
  })

  output$sync_status <- renderText({
    sync_status()
  })

  validation <- reactive({
    validate_required_columns(raw_data())
  })

  output$data_banner <- renderUI({
    res <- validation()
    df <- raw_data()
    is_sample <- isTRUE(attr(df, "is_sample")) || ("Source" %in% names(df) && all(df$Source == "sample"))

    if (!res$valid) {
      div(
        class = "alert alert-danger",
        sprintf("Missing required columns: %s", paste(res$missing, collapse = ", "))
      )
    } else if (is_sample) {
      div(class = "alert alert-warning", "Using sample data. Add CSVs to data/ for real results.")
    } else {
      NULL
    }
  })

  observe({
    df <- raw_data()
    seasons <- sort(unique(df$Season))
    seasons <- seasons[!is.na(seasons)]
    teams <- sort(unique(c(df$HomeTeam, df$AwayTeam)))
    teams <- teams[!is.na(teams)]
    providers <- sort(unique(df$LineProvider))
    providers <- providers[!is.na(providers)]
    default_rank <- c(DEFAULT_PROVIDER, setdiff(providers, DEFAULT_PROVIDER))
    default_rank <- default_rank[default_rank %in% providers]

    updateSelectizeInput(session, "season", choices = seasons, selected = seasons)
    updateSelectizeInput(session, "team", choices = teams, selected = character(0))
    updateSelectizeInput(session, "provider_select", choices = providers, selected = if (DEFAULT_PROVIDER %in% providers) DEFAULT_PROVIDER else providers[1])
    updateSelectizeInput(session, "provider_rank", choices = providers, selected = if (length(default_rank) > 0) default_rank else providers)
    updateSelectizeInput(session, "spotlight_team", choices = teams, selected = if (length(teams) > 0) teams[1] else NULL)
  })

  filtered_games <- reactive({
    df <- raw_data() %>% normalize_types()

    if (!validation()$valid) {
      return(df[0, ])
    }

    df <- apply_provider_policy(
      df,
      provider_mode = input$provider_mode,
      provider_select = if (length(input$provider_select) == 0) DEFAULT_PROVIDER else input$provider_select,
      provider_rank = if (length(input$provider_rank) == 0) DEFAULT_PROVIDER else input$provider_rank
    )

    if (length(input$season) > 0) {
      df <- df %>% dplyr::filter(Season %in% input$season)
    }

    if (length(input$team) > 0) {
      df <- df %>% dplyr::filter(HomeTeam %in% input$team | AwayTeam %in% input$team)
    }

    df
  })

  team_games <- reactive({
    df <- build_team_game_results(
      filtered_games(),
      include_missing_odds = input$include_missing_odds,
      stake = input$stake
    )
    if (input$home_away != "All") {
      df <- df %>% dplyr::filter(Location == input$home_away)
    }
    df
  })

  team_summary_tbl <- reactive({
    thresholds <- input$certainty_thresholds
    team_summary(
      team_games(),
      min_games = input$min_games,
      certainty_medium = thresholds[1],
      certainty_high = thresholds[2]
    )
  })

  season_summary_tbl <- reactive({
    season_summary(team_games())
  })

  recommend_tbl <- reactive({
    df <- team_summary_tbl()
    if (nrow(df) == 0) {
      return(tibble::tibble())
    }
    thresholds <- input$certainty_thresholds
    df %>%
      dplyr::mutate(
        Stability = 1 / (1 + Consistency),
        Score = round((ROI * 0.45) + (Edge * 0.25) + (WinPct * 0.2) + (Stability * 0.1), 3),
        Signal = dplyr::case_when(
          Score >= 0.35 & Games >= thresholds[2] ~ "Strong",
          Score >= 0.25 & Games >= thresholds[1] ~ "Moderate",
          TRUE ~ "Speculative"
        ),
        Rationale = paste0(
          "ROI ", round(ROI * 100, 1), "%, Edge ", round(Edge * 100, 1),
          "%, Games ", Games, ", Consistency ", round(Consistency, 1)
        )
      ) %>%
      dplyr::arrange(dplyr::desc(Score)) %>%
      dplyr::slice_head(n = 25)
  })

  provider_summary_tbl <- reactive({
    if (!validation()$valid) {
      return(tibble::tibble())
    }
    provider_summary(
      raw_data() %>%
        normalize_types() %>%
        dplyr::filter(if (length(input$season) > 0) Season %in% input$season else TRUE) %>%
        dplyr::filter(if (length(input$team) > 0) HomeTeam %in% input$team | AwayTeam %in% input$team else TRUE)
    )
  })

  output$recommend_table <- renderDT({
    df <- recommend_tbl() %>%
      dplyr::select(Team, Games, Certainty, WinPct, ROI, Edge, Consistency, Score, Signal, Rationale)
    datatable(df, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE) %>%
      formatPercentage(c("WinPct", "ROI", "Edge"), 1) %>%
      formatRound(c("Consistency", "Score"), 3) %>%
      formatStyle(
        "Signal",
        backgroundColor = styleEqual(
          c("Strong", "Moderate", "Speculative"),
          c("#DCFCE7", "#FEF3C7", "#FEE2E2")
        )
      ) %>%
      formatStyle(
        "Certainty",
        backgroundColor = styleEqual(
          c("High", "Medium", "Low"),
          c("#DCFCE7", "#FEF3C7", "#FEE2E2")
        )
      )
  })

  output$recommend_scatter <- renderPlotly({
    df <- recommend_tbl()
    if (nrow(df) == 0) {
      return(NULL)
    }
    p <- ggplot(
      df,
      aes(
        x = ROI,
        y = Edge,
        size = Games,
        color = Signal,
        text = paste0(
          "Team: ", Team,
          "<br>ROI: ", round(ROI * 100, 1), "%",
          "<br>Edge: ", round(Edge * 100, 1), "%",
          "<br>Win %: ", round(WinPct * 100, 1), "%",
          "<br>Games: ", Games,
          "<br>Certainty: ", Certainty,
          "<br>Score: ", Score
        )
      )
    ) +
      geom_point(alpha = 0.75) +
      scale_color_manual(values = c("Strong" = "#0F766E", "Moderate" = "#D97706", "Speculative" = "#DC2626")) +
      labs(title = "ROI vs Edge (Recommendation Signal)", x = "ROI", y = "Edge") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })

  output$top_win_table <- renderDT({
    df <- team_summary_tbl() %>%
      dplyr::arrange(dplyr::desc(WinPct), dplyr::desc(AvgMargin)) %>%
      dplyr::slice_head(n = 10) %>%
      dplyr::select(Team, Games, Certainty, Wins, Losses, WinPct, AvgMargin, Consistency, MLcorrect_Pct, ROI)
    datatable(df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatPercentage(c("WinPct", "MLcorrect_Pct", "ROI"), 1) %>%
      formatRound(c("AvgMargin", "Consistency"), 1) %>%
      formatStyle(
        "Certainty",
        backgroundColor = styleEqual(
          c("High", "Medium", "Low"),
          c("#DCFCE7", "#FEF3C7", "#FEE2E2")
        )
      )
  })

  output$top_roi_table <- renderDT({
    df <- team_summary_tbl() %>%
      dplyr::arrange(dplyr::desc(ROI), dplyr::desc(TotalProfit)) %>%
      dplyr::slice_head(n = 10) %>%
      dplyr::select(Team, Games, Certainty, WinPct, AvgMargin, MLcorrect_Pct, TotalProfit, ROI)
    datatable(df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatPercentage(c("WinPct", "MLcorrect_Pct", "ROI"), 1) %>%
      formatRound(c("AvgMargin", "TotalProfit"), 1) %>%
      formatStyle(
        "Certainty",
        backgroundColor = styleEqual(
          c("High", "Medium", "Low"),
          c("#DCFCE7", "#FEF3C7", "#FEE2E2")
        )
      )
  })

  output$profit_by_season <- renderPlotly({
    df <- season_summary_tbl()
    if (nrow(df) == 0) {
      return(NULL)
    }
    p <- ggplot(
      df,
      aes(
        x = as.factor(Season),
        y = TotalProfit,
        text = paste0(
          "Season: ", Season,
          "<br>Total Profit: ", round(TotalProfit, 2),
          "<br>Win %: ", round(WinPct * 100, 1), "%",
          "<br>ML Correct %: ", round(MLcorrect_Pct * 100, 1), "%"
        )
      )
    ) +
      geom_col(fill = "#2C7FB8", width = 0.7) +
      labs(title = "Total Profit by Season", x = "Season", y = "Total Profit") +
      theme_minimal(base_size = 12)
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })

  output$edge_scatter <- renderPlotly({
    df <- team_summary_tbl()
    if (nrow(df) == 0) {
      return(NULL)
    }
    p <- ggplot(
      df,
      aes(
        x = WinPct,
        y = Edge,
        size = Games,
        text = paste0(
          "Team: ", Team,
          "<br>Win %: ", round(WinPct * 100, 1), "%",
          "<br>Edge: ", round(Edge * 100, 1), "%",
          "<br>Games: ", Games,
          "<br>ROI: ", round(ROI * 100, 1), "%"
        )
      )
    ) +
      geom_point(alpha = 0.7, color = "#DA6016") +
      labs(title = "Edge vs Win %", x = "Win %", y = "Edge") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none")
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })

  output$ups_table <- renderDT({
    df <- ups_and_outliers(team_games(), upset_threshold = UPSET_THRESHOLD)
    datatable(df, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })

  output$team_table <- renderDT({
    datatable(team_summary_tbl(), options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE) %>%
      formatPercentage(c("WinPct", "MLcorrect_Pct", "ROI", "AvgImpliedProb", "Edge"), 1) %>%
      formatRound(c("AvgMargin", "Consistency", "TotalProfit", "TotalBet"), 1) %>%
      formatStyle(
        "Certainty",
        backgroundColor = styleEqual(
          c("High", "Medium", "Low"),
          c("#DCFCE7", "#FEF3C7", "#FEE2E2")
        )
      )
  })

  output$ml_chart <- renderPlotly({
    df <- team_summary_tbl() %>%
      dplyr::arrange(dplyr::desc(MLcorrect_Pct)) %>%
      dplyr::slice(seq(1, dplyr::n(), by = 5))

    if (nrow(df) == 0) {
      return(NULL)
    }

    df <- df %>% dplyr::mutate(Team = reorder(Team, MLcorrect_Pct))

    p <- ggplot(
      df,
      aes(
        x = Team,
        y = MLcorrect_Pct,
        text = paste0(
          "Team: ", Team,
          "<br>ML Correct %: ", round(MLcorrect_Pct * 100, 1), "%",
          "<br>Games: ", Games
        )
      )
    ) +
      geom_col(fill = "#DA6016", width = 0.7) +
      coord_flip() +
      labs(
        title = "ML Correct % by Team (Every 5th Team)",
        x = "Team",
        y = "ML Correct %"
      ) +
      theme_minimal(base_size = 12) +
      theme(panel.grid.major.y = element_blank())
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })

  spotlight_games <- reactive({
    df <- team_games()
    if (is.null(input$spotlight_team) || input$spotlight_team == "") {
      return(df[0, ])
    }
    df %>% dplyr::filter(Team == input$spotlight_team)
  })

  output$spotlight_profit_chart <- renderPlotly({
    df <- spotlight_games()
    if (nrow(df) == 0) {
      return(NULL)
    }
    df <- df %>%
      dplyr::arrange(Season, Id) %>%
      dplyr::mutate(
        GameIndex = dplyr::row_number(),
        CumProfit = cumsum(Profit),
        Hover = paste0(
          "Game: ", GameIndex,
          "<br>Opponent: ", Opponent,
          "<br>Result: ", Result,
          "<br>Moneyline: ", Moneyline,
          "<br>Profit: ", round(Profit, 2)
        )
      )

    season_bounds <- df %>%
      dplyr::group_by(Season) %>%
      dplyr::summarise(
        Start = min(GameIndex),
        End = max(GameIndex),
        .groups = "drop"
      ) %>%
      dplyr::arrange(Season)

    split_points <- season_bounds$End[-nrow(season_bounds)] + 0.5
    season_shapes <- lapply(split_points, function(xpos) {
      list(
        type = "line",
        x0 = xpos,
        x1 = xpos,
        y0 = 0,
        y1 = 1,
        xref = "x",
        yref = "paper",
        line = list(color = "rgba(15, 23, 42, 0.25)", width = 1, dash = "dot")
      )
    })

    season_labels <- lapply(seq_len(nrow(season_bounds)), function(i) {
      midpoint <- (season_bounds$Start[i] + season_bounds$End[i]) / 2
      list(
        x = midpoint,
        y = 1.02,
        xref = "x",
        yref = "paper",
        text = as.character(season_bounds$Season[i]),
        showarrow = FALSE,
        font = list(size = 11, color = "rgba(15, 23, 42, 0.6)")
      )
    })

    if (input$spotlight_profit_view == "Per-Game Profit") {
      p <- ggplot(df, aes(x = GameIndex, y = Profit, fill = Profit >= 0, text = Hover)) +
        geom_col(width = 0.7, show.legend = FALSE) +
        scale_fill_manual(values = c("#C94C4C", "#2C7FB8")) +
        labs(title = "Per-Game Profit", x = "Game #", y = "Profit") +
        theme_minimal(base_size = 12)
    } else {
      p <- ggplot(df, aes(x = GameIndex, y = CumProfit, text = Hover)) +
        geom_line(color = "#2C7FB8", linewidth = 1) +
        geom_point(color = "#2C7FB8", size = 2) +
        labs(title = "Cumulative Profit", x = "Game #", y = "Profit") +
        theme_minimal(base_size = 12)
    }
    ggplotly(p, tooltip = "text") %>%
      layout(shapes = season_shapes, annotations = season_labels) %>%
      config(displayModeBar = FALSE)
  })

  output$spotlight_table <- renderDT({
    datatable(spotlight_games(), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })

  output$games_table <- renderDT({
    datatable(filtered_games(), options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE)
  })

  output$provider_table <- renderDT({
    datatable(provider_summary_tbl(), options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE)
  })

  output$download_team <- downloadHandler(
    filename = function() {
      paste0("team_summary_", Sys.Date(), ".csv")
    },
    content = function(file) {
      readr::write_csv(team_summary_tbl(), file)
    }
  )

  output$download_games <- downloadHandler(
    filename = function() {
      paste0("games_", Sys.Date(), ".csv")
    },
    content = function(file) {
      readr::write_csv(filtered_games(), file)
    }
  )

  output$download_kpis <- downloadHandler(
    filename = function() {
      paste0("kpis_", Sys.Date(), ".csv")
    },
    content = function(file) {
      df <- team_games()
      kpis <- tibble::tibble(
        TotalGames = nrow(df),
        WinPct = round(mean(df$Result == "Win", na.rm = TRUE), 3),
        AvgMargin = round(mean(df$Margin, na.rm = TRUE), 2),
        MLcorrectPct = round(mean(df$MLcorrect == "Yes", na.rm = TRUE), 3),
        ROI = {
          total_profit <- sum(df$Profit, na.rm = TRUE)
          total_bet <- sum(df$Stake, na.rm = TRUE)
          ifelse(total_bet == 0, 0, round(total_profit / total_bet, 3))
        }
      )
      readr::write_csv(kpis, file)
    }
  )
}

shinyApp(ui, server)
