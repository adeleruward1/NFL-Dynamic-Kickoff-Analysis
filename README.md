# Did the NFL's Dynamic Kickoff Work?

R analysis of NFL play-by-play data testing whether the 2024 dynamic kickoff rule change achieved its goals. I compared regular-season kickoffs from 2018-2023 (old rules) with 2024-2026 (dynamic kickoff), looking at touchback and return rates, starting field position, and expected points.

## Key findings

- The receiving team now starts its drive about 5 yards further up the field (30.5 vs. 25.7 yards; 95% CI: 4.6 to 5.1 yards).
- That is worth roughly 0.17 to 0.20 additional expected points per kickoff (1.09 vs. 0.90). Both differences are statistically significant (p < 0.001).
- The change in returns came mostly in 2025, when the touchback spot moved to the 35. The return rate rose from about 33% in 2024 to about 75% in 2025.

## Full report

[Read the full analysis](NFL.Project.md)

## Tools

R, R Markdown, nflreadr, tidyverse (ggplot2)

## Data

NFL play-by-play data from the nflverse project, loaded with `nflreadr::load_pbp()`. 2026 is a partial season.
