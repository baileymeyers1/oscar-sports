# Code Evaluation: FINAL.Rmd

## Summary
The existing `FINAL.Rmd` successfully combines multiple seasons of data, deduplicates by provider preference, generates team-level moneyline accuracy metrics, and performs basic profit/ROI analysis. It provides useful exploratory outputs but has several correctness and reproducibility gaps that would cause errors or misleading results in a production dashboard.

## Key Findings

### Correctness and Logic Issues
- **Incorrect summary statement**: `total_games <- team_game_results %>% str(TotalGames = n_distinct(Id))` does not compute a summary; it prints structure. This likely intended to compute total games but never actually does.
- **Undefined object**: `penn_state_profit_perfect` is referenced but never created, which would error if run.
- **Loss calculation inconsistency**: The "PSU Straights Betting 100% Conforming" block treats losses using odds-based formulas. This diverges from standard betting profit/loss conventions and yields misleading results.
- **Push/tie handling**: Results are defined only as Win/Loss. Ties or missing scores aren’t handled and may silently become Losses.

### Data Assumptions and Fragility
- **File paths**: The Rmd assumes the CSVs are in the working directory. There is no structured project layout.
- **Schema validation**: No checks for required columns or data types before calculations.
- **Provider selection**: Provider ranking is hard-coded and not adjustable.
- **Missing odds**: Handling of missing moneyline values happens mid-stream and isn’t surfaced to the user.

## Fixes Implemented in the Shiny Pipeline
- **Structured ingestion** with a `data/` folder and CSV discovery via filename pattern.
- **Schema validation** that halts analysis if required columns are missing and shows a UI error.
- **Provider controls** allowing selection, auto-dedupe by ranking, or using all providers.
- **Standardized profit math** (flat stake, standard moneyline payout).
- **Push handling** (if scores are tied, profit is 0 and MLcorrect is “Push”).
- **Implied probability and edge metrics** (actual win % vs implied odds).
- **Team consistency metric** using margin variance.
- **Upset/outlier detection** based on implied probability threshold and blowout margin.
- **Exportable summaries** for team and game-level data.

## Additional Recommendations
- Add explicit game date if the source data includes it to improve time-based charts.
- Add ATS and totals once spread/total columns are confirmed in the dataset.
- Validate that `Id` is unique across seasons; if not, incorporate Season into composite keys.
