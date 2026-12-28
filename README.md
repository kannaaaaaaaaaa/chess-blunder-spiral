# Down a Queen, But We're Cortisol Maxxing
**Applied econometrics | R | Sequential decisions in online chess**

Can one bad decision make the next one worse? This completed academic project analyzes engine-evaluated rated Lichess games. The reported estimation sample contains 8,960,687 player-moves across 253,101 games.

## Findings
The paper reports a raw 11.79 percentage-point association between a prior own blunder and the next blunder. In the controlled player-game fixed-effects specification the first lag is 1.00 percentage point and the second lag 0.77 points. These associations do not establish that psychological tilt causes blunders.

## Method and pipeline
Source: Lichess Open Database, September 2026 standard rated games. Thirty approximately 200 MB windows are sampled across the archive; evaluated games are parsed, then filtered into a common lag-regression sample. A blunder is a moving player's win-probability loss of at least 15 percentage points. Lags are constructed within games before exclusion filters. Models control for player-game fixed effects, position, time and opponent blunders, among other specifications.

The six archived R scripts have been restored with machine-specific paths removed. Run from the repository root in order. Install required packages:

```r
install.packages(c("data.table", "stringi", "ggplot2", "modelsummary", "fixest"))
```

Obtain the September 2026 PGN archive from the Lichess Open Database under its applicable terms, decompress it to the expected path below (the original uncompressed archive is approximately 208 GB), then run locally:

```text
lichess_db_standard_rated_2026-09.pgn/
  lichess_db_standard_rated_2026-09.pgn
```

```sh
Rscript 01_sample_games.R
Rscript 02_parse_moves.R
Rscript 03_build_variables.R
Rscript 04_sample.R
Rscript 05_descriptives.R
Rscript 06_lag_regressions.R
```

Data and generated outputs are excluded. Do not commit player identifiers, raw datasets, or generated tables containing player-level information. Consult the source's terms before redistributing data. Full paper remains private.

## Validation status
Script sequence and source paths were reviewed; R is unavailable in the review environment and the original archive is absent, so the end-to-end analysis and exact package versions have not been verified here. Reported estimates are from the author's paper, not a new run. Reconcile outputs against the original paper before claiming reproduction.
