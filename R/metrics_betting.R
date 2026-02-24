compute_implied_prob <- function(odds) {
  odds <- as.numeric(odds)
  dplyr::if_else(
    odds < 0,
    abs(odds) / (abs(odds) + 100),
    100 / (odds + 100)
  )
}

compute_profit <- function(odds, result, stake) {
  odds <- as.numeric(odds)
  win_profit <- dplyr::if_else(
    odds < 0,
    stake / (abs(odds) / 100),
    stake * (odds / 100)
  )
  dplyr::case_when(
    result == "Win" ~ win_profit,
    result == "Push" ~ 0,
    TRUE ~ -stake
  )
}

add_betting_columns <- function(df, stake = 10) {
  df %>%
    dplyr::mutate(
      Stake = stake,
      ImpliedProb = compute_implied_prob(Moneyline),
      MLcorrect = dplyr::case_when(
        Result == "Push" ~ "Push",
        (Moneyline < 0 & Result == "Win") | (Moneyline > 0 & Result == "Loss") ~ "Yes",
        TRUE ~ "No"
      ),
      Profit = compute_profit(Moneyline, Result, stake)
    )
}
