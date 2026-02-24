extract_season_from_filename <- function(path) {
  name <- basename(path)
  match <- regmatches(name, regexpr("(19|20)\\d{2}", name))
  if (length(match) == 0 || is.na(match) || match == "") {
    return(NA_integer_)
  }
  as.integer(match)
}

sample_data <- function() {
  tibble::tibble(
    Id = c("SAMPLE-1", "SAMPLE-2"),
    Season = c(2024L, 2024L),
    HomeTeam = c("Penn State", "Oregon"),
    AwayTeam = c("Temple", "Boise State"),
    HomeScore = c(28L, 21L),
    AwayScore = c(10L, 24L),
    HomeMoneyline = c(-350, -120),
    AwayMoneyline = c(280, 100),
    LineProvider = c("Bovada", "Bovada")
  )
}

load_csv_data <- function(data_dir) {
  candidates <- c(
    data_dir,
    file.path(data_dir, "raw")
  )
  files <- unlist(lapply(candidates, function(dir) {
    if (!dir.exists(dir)) {
      return(character(0))
    }
    list.files(dir, pattern = "^All.*\\.csv$", full.names = TRUE)
  }))
  if (length(files) == 0) {
    df <- sample_data()
    attr(df, "is_sample") <- TRUE
    attr(df, "source") <- "sample"
    return(df)
  }

  df <- purrr::map_dfr(files, function(path) {
    season <- extract_season_from_filename(path)
    data <- readr::read_csv(path, show_col_types = FALSE)
    if (!"Season" %in% names(data)) {
      data <- data %>% dplyr::mutate(Season = season)
    } else {
      data <- data %>% dplyr::mutate(Season = ifelse(is.na(season), Season, season))
    }
    data
  })

  attr(df, "is_sample") <- FALSE
  attr(df, "source") <- "csv"
  df
}
