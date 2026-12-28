# College Football Wide Receiver Forecast: 2027

**Which wide receivers are likely to produce the most next season?**

This project collects college football data from 2013 to 2026, combines it into one dataset, and uses a machine learning model to rank receivers for 2027.

## Top 10 for 2027 (preliminary)

| Rank | Player | 2026 school | Note |
|---|---|---|---|
| 1 | Malachi Toney | Miami |  |
| 2 | Jeremiah Smith | Ohio State | Draft decision pending as of Dec. 28, 2026 |
| 3 | Carlos Hernandez | Wake Forest |  |
| 4 | Charlie Becker | Indiana | Declared for the 2027 NFL Draft |
| 5 | Jackson Harris | LSU |  |
| 6 | Cooper Barkate | Miami |  |
| 7 | Reed Harris | Arizona State | Reported to be declaring for the draft |
| 8 | Collin Dixon | Illinois |  |
| 9 | Amare Thomas | Houston |  |
| 10 | Rasean Jones | Boise State |  |

The full ranking of 904 players is in [WR_production_forecast_2027_total_ppa.csv](WR_production_forecast_2027_total_ppa.csv).

**Read this first:**
- The ranking was built before the 2026 postseason ended.
- Players leaving for the NFL Draft have not been removed, and there may be others besides those noted above.
- Transfers after the 2026 season are not included yet. The transfer window runs January 4 to February 8, 2027.

## What is being predicted?

The model predicts each receiver's **total PPA (Predicted Points Added)**: how much the plays he was involved in added to his team's expected points. It rewards players who are both efficient and heavily used. Each player is compared with other receivers from the same season.

## How well does it work?

The model was tested by using 2025 information to predict 2026 results for 473 receivers. Those outcomes were not used to train or tune it for the test.

![Predicted and actual results for the 2026 test](model_test_results.png)

The right-hand chart is the easiest to read. Receivers are split into ten equal groups by predicted score. **The group the model ranked highest also produced the most in 2026.** (A z-score of 0 is average. Higher is better.)

It is much less precise for individual players, as the left-hand chart shows. Use it as a ranking aid, not as an exact projection.

| Method | R² (share of the differences between players explained; higher is better) |
|---|---|
| Ridge regression (a simpler model) | 0.199 |
| XGBoost (used for the forecast) | 0.190 |
| Assume each player repeats last season | -0.090 |

XGBoost and the simpler model perform about the same. Both do clearly better than assuming players repeat last season. A negative score means that guess did worse than predicting everyone to be average.

## How it was built

### 1. Receiver ratings (`wr_elo.R`)

Each game is treated as a matchup between a receiver and the opposing defense, and scored with an Elo rating, the system used to rank chess players. Ratings cover 2021 to 2026.

### 2. Master dataset (`build_master_dataset.R`)

One row for each player in each season, combining:

- **Player performance:** receiving and other stats, PPA and how often the player was used
- **Background:** high school recruiting rating, transfers and NFL Draft results
- **Team context:** record, schedule strength, roster talent and ratings I calculated that adjust for opponent strength
- **Receiver rating:** the Elo score from step 1

The main challenges were joining sources that identify players differently (the transfer data has names but no player ID) and keeping one row per player per season.

### 3. Prediction model (`wr_production_predictor.ipynb`)

An XGBoost model, which combines many small decision trees, learned from 5,343 cases where a receiver's season could be matched to his following season. It uses 107 pieces of information.

The most important was **receiving yards in the current season**. The next was the change in roster talent for players moving to a new school.

## Files

| File | What it is |
|---|---|
| `wr_elo.R` | Builds the receiver ratings |
| `wr_elo.csv` | The ratings |
| `build_master_dataset.R` | Builds the master, training and test datasets |
| `wr_production_predictor.ipynb` | The model, its tests and charts |
| `WR_production_forecast_2027_total_ppa.csv` | The 2027 ranking |
| `requirements.txt` | Python packages needed |

## Running it yourself

1. Get a free API key from [CollegeFootballData](https://collegefootballdata.com) and add `CFBD_API_KEY=your_key_here` to your `~/.Renviron` file.
2. Install the R packages: `install.packages(c("cfbfastR", "dplyr", "purrr", "stringr", "tidyr"))`
3. Run `wr_elo.R`, then `build_master_dataset.R`.
4. Install the Python packages: `pip install -r requirements.txt`
5. Run all cells in `wr_production_predictor.ipynb`.

The large datasets are not stored here; step 3 recreates them. Source data can change over time, so results may differ slightly.

## Data source

[CollegeFootballData](https://collegefootballdata.com), accessed with the [cfbfastR](https://cfbfastr.sportsdataverse.org) R package.
