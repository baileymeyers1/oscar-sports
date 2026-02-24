build_team_game_results <- function(df, include_missing_odds = FALSE, stake = 10) {
  team_rows <- df %>%
    dplyr::transmute(
      Id,
      Season,
      Team = HomeTeam,
      Opponent = AwayTeam,
      Location = "Home",
      PointsFor = HomeScore,
      PointsAgainst = AwayScore,
      Moneyline = HomeMoneyline,
      Result = dplyr::case_when(
        HomeScore > AwayScore ~ "Win",
        HomeScore < AwayScore ~ "Loss",
        TRUE ~ "Push"
      )
    ) %>%
    dplyr::bind_rows(
      df %>%
        dplyr::transmute(
          Id,
          Season,
          Team = AwayTeam,
          Opponent = HomeTeam,
          Location = "Away",
          PointsFor = AwayScore,
          PointsAgainst = HomeScore,
          Moneyline = AwayMoneyline,
          Result = dplyr::case_when(
            AwayScore > HomeScore ~ "Win",
            AwayScore < HomeScore ~ "Loss",
            TRUE ~ "Push"
          )
        )
    ) %>%
    dplyr::mutate(
      Margin = PointsFor - PointsAgainst
    )

  team_rows <- team_rows %>%
    dplyr::filter(!is.na(PointsFor), !is.na(PointsAgainst))

  if (!include_missing_odds) {
    team_rows <- team_rows %>% dplyr::filter(!is.na(Moneyline))
  }

  team_rows %>%
    add_betting_columns(stake = stake)
}

certainty_from_games <- function(games, medium_threshold = 25, high_threshold = 40) {
  dplyr::case_when(
    games >= high_threshold ~ "High",
    games >= medium_threshold ~ "Medium",
    TRUE ~ "Low"
  )
}

team_summary <- function(team_games,
                         min_games = 15,
                         certainty_medium = 25,
                         certainty_high = 40) {
  team_games %>%
    dplyr::group_by(Team) %>%
    dplyr::summarise(
      Games = dplyr::n(),
      Wins = sum(Result == "Win", na.rm = TRUE),
      Losses = sum(Result == "Loss", na.rm = TRUE),
      Pushes = sum(Result == "Push", na.rm = TRUE),
      WinPct = round(Wins / Games, 3),
      AvgMargin = round(mean(Margin, na.rm = TRUE), 2),
      Consistency = round(stats::sd(Margin, na.rm = TRUE), 2),
      MLcorrect_Pct = round(mean(MLcorrect == "Yes", na.rm = TRUE), 3),
      AvgImpliedProb = round(mean(ImpliedProb, na.rm = TRUE), 3),
      Edge = round(WinPct - AvgImpliedProb, 3),
      TotalProfit = round(sum(Profit, na.rm = TRUE), 2),
      TotalBet = Games * dplyr::first(Stake),
      ROI = round(dplyr::if_else(TotalBet == 0, 0, TotalProfit / TotalBet), 3),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Certainty = certainty_from_games(Games, certainty_medium, certainty_high)
    ) %>%
    dplyr::filter(Games >= min_games) %>%
    dplyr::arrange(dplyr::desc(WinPct))
}

season_summary <- function(team_games) {
  team_games %>%
    dplyr::group_by(Season) %>%
    dplyr::summarise(
      Games = dplyr::n(),
      Wins = sum(Result == "Win", na.rm = TRUE),
      WinPct = round(Wins / Games, 3),
      AvgMargin = round(mean(Margin, na.rm = TRUE), 2),
      MLcorrect_Pct = round(mean(MLcorrect == "Yes", na.rm = TRUE), 3),
      AvgImpliedProb = round(mean(ImpliedProb, na.rm = TRUE), 3),
      Edge = round(WinPct - AvgImpliedProb, 3),
      TotalProfit = round(sum(Profit, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    dplyr::arrange(Season)
}

provider_summary <- function(df) {
  df %>%
    dplyr::group_by(LineProvider) %>%
    dplyr::summarise(
      Games = dplyr::n(),
      AvgHomeML = round(mean(HomeMoneyline, na.rm = TRUE), 1),
      AvgAwayML = round(mean(AwayMoneyline, na.rm = TRUE), 1),
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(Games))
}

ups_and_outliers <- function(team_games, upset_threshold = 0.40, margin_threshold = 20) {
  team_games %>%
    dplyr::mutate(
      Upset = ImpliedProb < upset_threshold & Result == "Win",
      Blowout = abs(Margin) >= margin_threshold,
      Flag = dplyr::case_when(
        Upset & Blowout ~ "Upset + Blowout",
        Upset ~ "Upset",
        Blowout ~ "Blowout",
        TRUE ~ ""
      )
    ) %>%
    dplyr::filter(Upset | Blowout) %>%
    dplyr::arrange(dplyr::desc(Upset), dplyr::desc(Blowout), dplyr::desc(abs(Margin)))
}
