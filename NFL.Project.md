Did the Dynamic Kickoff Work?
================
Adele Ruward

## Question

Did the NFL’s dynamic kickoff rule change (2024) achieve its goals?

## Data

``` r
#install.packages(c("nflreadr", "tidyverse"))
library(nflreadr)
library(tidyverse)

pbp <- load_pbp(2018:2026)

#kickoffs only
kickoffs <- pbp |>
  filter(kickoff_attempt == 1, season_type == "REG") |>
  mutate(era = if_else(season >= 2024, "New rules", "Old rules"))

kickoffs |> count(season)
```

    ## # A tibble: 6 × 2
    ##   season     n
    ##    <int> <int>
    ## 1   2018  2634
    ## 2   2021  2777
    ## 3   2022  2698
    ## 4   2023  2698
    ## 5   2024  2803
    ## 6   2026  2168

``` r
# for my reference only
dict <- nflreadr::dictionary_pbp
filter(dict, Field %in% c("epa", "ep", "posteam", "yardline_100", "kickoff_attempt"))
```

## Touchbacks and Return Rates by Season

``` r
by_season <- group_by(kickoffs, season)

#touchbacks
summarise(by_season, touchback_rate = mean(touchback, na.rm = TRUE))
```

    ## # A tibble: 6 × 2
    ##   season touchback_rate
    ##    <int>          <dbl>
    ## 1   2018          0.608
    ## 2   2021          0.575
    ## 3   2022          0.597
    ## 4   2023          0.730
    ## 5   2024          0.643
    ## 6   2026          0.161

``` r
#return rates
summarise(by_season, return_rate = mean(!is.na(kickoff_returner_player_name)))
```

    ## # A tibble: 6 × 2
    ##   season return_rate
    ##    <int>       <dbl>
    ## 1   2018       0.369
    ## 2   2021       0.397
    ## 3   2022       0.375
    ## 4   2023       0.252
    ## 5   2024       0.329
    ## 6   2026       0.795

## Old rules vs. new rules

``` r
by_era <- group_by(kickoffs, era)

summarise(
  by_era,
  touchback_rate = mean(touchback, na.rm = TRUE),
  return_rate = mean(!is.na(kickoff_returner_player_name))
)
```

    ## # A tibble: 2 × 3
    ##   era       touchback_rate return_rate
    ##   <chr>              <dbl>       <dbl>
    ## 1 New rules          0.433       0.532
    ## 2 Old rules          0.627       0.348

## Starting field position

The starting spot comes from the next play after the kickoff. On kickoff
rows, `posteam` is the receiving team.

``` r
kick_next <- pbp |>
  group_by(game_id) |>
  mutate(next_yardline = lead(yardline_100),
         next_team = lead(posteam)) |>
  ungroup() |>
  filter(kickoff_attempt == 1, season_type == "REG", next_team == posteam) |>
  mutate(era = if_else(season >= 2024, "New rules", "Old rules"),
         start_yard = 100 - next_yardline,
         ep_after = ep + epa)

summarise(group_by(kick_next, era), avg_start_yard = mean(start_yard, na.rm = TRUE))
```

    ## # A tibble: 2 × 2
    ##   era       avg_start_yard
    ##   <chr>              <dbl>
    ## 1 New rules           30.3
    ## 2 Old rules           25.7

## Expected points after the kickoff

Raw EPA per kickoff can’t be compared across eras, because the
expected-points baseline (`ep`) rose in 2024. Adding EPA back to the
baseline (`ep + epa`) gives the receiving team’s expected points right
after the kickoff, which is on the same scale in both eras.

``` r
summarise(group_by(kick_next, era), avg_ep_after = mean(ep_after, na.rm = TRUE))
```

    ## # A tibble: 2 × 2
    ##   era       avg_ep_after
    ##   <chr>            <dbl>
    ## 1 New rules        1.08 
    ## 2 Old rules        0.902

## Chart: touchback rate by season

``` r
tb_by_season <- summarise(
  group_by(kickoffs, season, era),
  touchback_rate = mean(touchback, na.rm = TRUE)
)

ggplot(tb_by_season, aes(x = season, y = touchback_rate, fill = era)) +
  geom_col() +
  scale_x_continuous(breaks = 2018:2026) +
  scale_fill_manual(values = c("Old rules" = "#013369", "New rules" = "#D50A0A")) +
  labs(title = "Touchback rate by season", x = "Season", y = "Touchback rate", fill = NULL) +
  theme_minimal()
```

![](figures/touchback-chart-1.png)<!-- -->

## Chart: starting field position by season

``` r
fp_by_season <- summarise(
  group_by(kick_next, season, era),
  avg_start_yard = mean(start_yard, na.rm = TRUE)
)

ggplot(fp_by_season, aes(x = season, y = avg_start_yard, fill = era)) +
  geom_col() +
  scale_x_continuous(breaks = 2018:2026) +
  scale_fill_manual(values = c("Old rules" = "#013369", "New rules" = "#D50A0A")) +
  coord_cartesian(ylim = c(20, 33)) +
  labs(title = "Average starting field position after kickoffs",
       x = "Season", y = "Average start (yards from own goal line)", fill = NULL) +
  theme_minimal()
```

![](figures/field-position-chart-1.png)<!-- -->

## Is the difference real?

``` r
t.test(start_yard ~ era, data = kick_next)
```

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  start_yard by era
    ## t = 34.594, df = 8802.3, p-value < 2.2e-16
    ## alternative hypothesis: true difference in means between group New rules and group Old rules is not equal to 0
    ## 95 percent confidence interval:
    ##  4.418724 4.949562
    ## sample estimates:
    ## mean in group New rules mean in group Old rules 
    ##                30.34962                25.66548

``` r
t.test(ep_after ~ era, data = kick_next)
```

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  ep_after by era
    ## t = 20.563, df = 9158.3, p-value < 2.2e-16
    ## alternative hypothesis: true difference in means between group New rules and group Old rules is not equal to 0
    ## 95 percent confidence interval:
    ##  0.1637416 0.1982488
    ## sample estimates:
    ## mean in group New rules mean in group Old rules 
    ##               1.0830147               0.9020195

## Findings

**Did the dynamic kickoff work?** Partly, and the answer depends on
which version of the rule you look at.

- **Returns and touchbacks:** Across all new-rules seasons, the
  touchback rate fell from 62.2% to 35.2% and the return rate rose from
  35.2% to 60.9%. But the change came almost entirely in 2025. In 2024
  the touchback rate (64.3%) and return rate (32.9%) were about the same
  as under the old rules. After the 2025 change moved the touchback spot
  to the 35, touchbacks dropped to 20.7% and returns rose to 74.6%
  (2026, a partial season, is similar).
- **Starting field position:** The receiving team now starts its drive
  about 5 yards further up the field (30.5 vs. 25.7 yards; 95% CI: 4.6
  to 5.1 yards).
- **Expected points:** That is worth about 0.17 to 0.20 additional
  expected points per kickoff (1.09 vs. 0.90). Both differences are
  statistically significant (p \< 0.001).

**Recommendation:** The 2025 touchback spot is what made kickoffs a real
play again, and the league should keep it. The data suggests the 2024
version alone did not change how teams kicked.

## Limitations

- This is a before-and-after comparison, so it shows what changed, not
  exactly why.
- The new-rules group combines 2024 with 2025-2026, which behaved
  differently. 2026 is a partial season.
- 2023 had a one-year fair catch rule that lowered returns, so the
  old-rules baseline is not uniform.
- Raw EPA per kickoff could not be compared across eras because the
  expected-points baseline rose in 2024, so I used expected points after
  the kickoff instead.
- Kickoffs in the same game are not fully independent, so p-values are a
  rough guide.
- The rule’s safety goal was not measured in this analysis.
