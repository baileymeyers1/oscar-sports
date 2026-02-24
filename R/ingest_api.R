fetch_odds_api <- function(api_key,
                           sport_key = "americanfootball_ncaaf",
                           markets = "h2h",
                           regions = "us",
                           odds_format = "american",
                           date_format = "iso") {
  if (is.null(api_key) || api_key == "") {
    stop("Missing ODDS_API_KEY", call. = FALSE)
  }

  url <- sprintf("https://api.the-odds-api.com/v4/sports/%s/odds", sport_key)

  resp <- httr2::request(url) %>%
    httr2::req_url_query(
      apiKey = api_key,
      regions = regions,
      markets = markets,
      oddsFormat = odds_format,
      dateFormat = date_format
    ) %>%
    httr2::req_timeout(30) %>%
    httr2::req_perform()

  data <- httr2::resp_body_json(resp)

  events <- purrr::map_dfr(data, function(evt) {
    if (is.null(evt$bookmakers) || length(evt$bookmakers) == 0) {
      return(NULL)
    }

    purrr::map_dfr(evt$bookmakers, function(book) {
      markets <- book$markets
      if (is.null(markets) || length(markets) == 0) {
        return(NULL)
      }

      h2h <- purrr::keep(markets, ~ .x$key == "h2h")
      if (length(h2h) == 0) {
        return(NULL)
      }

      outcomes <- h2h[[1]]$outcomes
      if (is.null(outcomes) || length(outcomes) == 0) {
        return(NULL)
      }

      home_odds <- NA_real_
      away_odds <- NA_real_
      for (outcome in outcomes) {
        if (!is.null(outcome$name) && outcome$name == evt$home_team) {
          home_odds <- outcome$price
        }
        if (!is.null(outcome$name) && outcome$name == evt$away_team) {
          away_odds <- outcome$price
        }
      }

      tibble::tibble(
        Id = evt$id,
        Season = as.integer(substr(evt$commence_time, 1, 4)),
        HomeTeam = evt$home_team,
        AwayTeam = evt$away_team,
        HomeScore = NA_real_,
        AwayScore = NA_real_,
        HomeMoneyline = home_odds,
        AwayMoneyline = away_odds,
        LineProvider = book$key
      )
    })
  })

  events
}

cache_api_payload <- function(data, raw_dir) {
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  path <- file.path(raw_dir, paste0("odds_api_", timestamp, ".csv"))
  readr::write_csv(data, path)
  path
}

sync_api_data <- function(api_key,
                          raw_dir,
                          processed_path,
                          sport_key = "americanfootball_ncaaf",
                          markets = "h2h") {
  data <- fetch_odds_api(
    api_key = api_key,
    sport_key = sport_key,
    markets = markets
  )

  if (nrow(data) == 0) {
    stop("No data returned from API", call. = FALSE)
  }

  cache_api_payload(data, raw_dir)
  readr::write_csv(data, processed_path)
  processed_path
}
