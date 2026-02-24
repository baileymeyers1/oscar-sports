normalize_types <- function(df) {
  df %>%
    dplyr::mutate(
      Id = as.character(Id),
      Season = as.integer(Season),
      HomeScore = as.numeric(HomeScore),
      AwayScore = as.numeric(AwayScore),
      HomeMoneyline = as.numeric(HomeMoneyline),
      AwayMoneyline = as.numeric(AwayMoneyline),
      LineProvider = as.character(LineProvider),
      HomeTeam = as.character(HomeTeam),
      AwayTeam = as.character(AwayTeam)
    )
}

provider_rank_map <- function(providers) {
  tibble::tibble(
    LineProvider = providers,
    provider_rank = seq_along(providers)
  )
}

apply_provider_policy <- function(df,
                                  provider_mode = c("Selected", "Auto-dedupe", "All"),
                                  provider_select = "Bovada",
                                  provider_rank = c("Bovada", "DraftKings", "ESPN Bet")) {
  provider_mode <- match.arg(provider_mode)

  if (provider_mode == "Selected") {
    df <- df %>% dplyr::filter(LineProvider %in% provider_select)
    return(df)
  }

  if (provider_mode == "Auto-dedupe") {
    rank_tbl <- provider_rank_map(provider_rank)
    max_rank <- max(rank_tbl$provider_rank, na.rm = TRUE)
    df <- df %>%
      dplyr::left_join(rank_tbl, by = "LineProvider") %>%
      dplyr::mutate(provider_rank = dplyr::if_else(is.na(provider_rank), max_rank + 1L, provider_rank)) %>%
      dplyr::arrange(Id, provider_rank) %>%
      dplyr::group_by(Id) %>%
      dplyr::slice(1) %>%
      dplyr::ungroup() %>%
      dplyr::select(-provider_rank)
    return(df)
  }

  df
}
