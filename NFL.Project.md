Did the Dynamic Kickoff Work?
================
Adele Ruward

## Question

Did the NFL’s dynamic kickoff rule change (2024) achieve its goals?

## Background: What Changed?

**Why the NFL changed the kickoff.** The kickoff had become a play with
a predictable outcome. Most kicks were touchbacks, so few were returned,
and the returns that did happen involved players running at full speed
toward each other. The league wanted a safer play and more returns. The
league reported a 43% drop in concussions on kickoff plays after the
2024 change.

**The old rules (2018-2023).** The kicker kicked from his own 35-yard
line. A touchback put the ball at the 25. Since 2018, the kicking team
had not been allowed a running start. In 2023 only, a fair catch inside
the 25 also put the ball at the 25.

**The dynamic kickoff (2024 onward).** The kicker still kicks from his
own 35, but the other ten kicking-team players now line up with a front
foot on the receiving team’s 40-yard line, and they can’t move until the
ball hits the ground or is touched by a returner. The receiving team
sets up in a “setup zone” between its 35 and 30, with at least nine
players there. The area between the goal line and the 20 is the “landing
zone,” and the place where the kick lands decides what happens:

- A kick that lands short of the landing zone is spotted at the
  receiving team’s 40.
- A kick that lands in the landing zone must be returned.
- A kick that lands in the landing zone and then goes into the end zone
  can be returned or downed, and if it’s downed, the ball goes to the
  20.

**The rule changed again after 2024:**

| Season | Touchback spot | Other changes |
|----|----|----|
| 2018-2022 | 25-yard line | No running start for the kicking team |
| 2023 | 25-yard line | One-year rule: a fair catch inside the 25 also put the ball at the 25 |
| 2024 | 30-yard line (kick reaching the end zone in the air) | Dynamic kickoff introduced |
| 2025 | 35-yard line | Adjusted setup zone alignment; a trailing team can declare an onside kick at any point |
| 2026 | 35-yard line | Any team can declare an onside kick at any time; fewer receiving players required on the setup line (5 instead of 6); a touchback on a kick from the 50 goes to the 20 |

**What this means for the analysis.** The “new rules” group covers three
slightly different versions of the rule, and the “old rules” group
includes the unusual 2023 season. I keep the two-era comparison to keep
the results simple, and I show season-by-season numbers to show where
the changes actually happened.

## Key Terms

- **Touchback:** the kick goes into the end zone and is not returned, so
  the ball is placed at a set spot.
- **Return rate:** the share of kickoffs where the receiving team
  brought the ball out.
- **Starting field position:** where the receiving team’s first play
  begins, measured in yards from its own goal line.
- **Expected points (EP):** the average number of points a team is
  expected to score from a given situation, based on past games.
- **EPA (expected points added):** how much a play changed that
  expectation.
- **Expected points after the kickoff:** the expected points the
  receiving team has right after the kickoff. This is what I use to
  compare eras (see the section below on why raw EPA can’t).

## Data & Method

I used NFL play-by-play data from the nflverse project, loaded in R with
`nflreadr::load_pbp()`. I kept regular-season kickoffs and compared
2018-2023 (old rules) with 2024-2026 (dynamic kickoff). For each kickoff
I measured touchback rate, return rate, the receiving team’s starting
field position, and the expected points the receiving team has right
after the kick, then tested the differences between the two eras with
t-tests. 2026 is a partial season.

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

    ## # A tibble: 9 × 2
    ##   season     n
    ##    <int> <int>
    ## 1   2018  2634
    ## 2   2019  2602
    ## 3   2020  2757
    ## 4   2021  2777
    ## 5   2022  2698
    ## 6   2023  2698
    ## 7   2024  2803
    ## 8   2025  2785
    ## 9   2026  2168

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

    ## # A tibble: 9 × 2
    ##   season touchback_rate
    ##    <int>          <dbl>
    ## 1   2018          0.608
    ## 2   2019          0.609
    ## 3   2020          0.612
    ## 4   2021          0.575
    ## 5   2022          0.597
    ## 6   2023          0.730
    ## 7   2024          0.643
    ## 8   2025          0.207
    ## 9   2026          0.161

``` r
#return rates
summarise(by_season, return_rate = mean(!is.na(kickoff_returner_player_name)))
```

    ## # A tibble: 9 × 2
    ##   season return_rate
    ##    <int>       <dbl>
    ## 1   2018       0.369
    ## 2   2019       0.362
    ## 3   2020       0.360
    ## 4   2021       0.397
    ## 5   2022       0.375
    ## 6   2023       0.252
    ## 7   2024       0.329
    ## 8   2025       0.746
    ## 9   2026       0.795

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
    ## 1 New rules          0.352       0.609
    ## 2 Old rules          0.622       0.352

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
    ## 1 New rules           30.5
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
    ## 1 New rules        1.09 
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
    ## t = 42.92, df = 13724, p-value < 2.2e-16
    ## alternative hypothesis: true difference in means between group New rules and group Old rules is not equal to 0
    ## 95 percent confidence interval:
    ##  4.633712 5.077203
    ## sample estimates:
    ## mean in group New rules mean in group Old rules 
    ##                30.54470                25.68925

``` r
t.test(ep_after ~ era, data = kick_next)
```

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  ep_after by era
    ## t = 25.725, df = 14624, p-value < 2.2e-16
    ## alternative hypothesis: true difference in means between group New rules and group Old rules is not equal to 0
    ## 95 percent confidence interval:
    ##  0.1722937 0.2007150
    ## sample estimates:
    ## mean in group New rules mean in group Old rules 
    ##               1.0888488               0.9023444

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

## Sources

- NFL Football Operations, Dynamic Kickoff Rule Explainer:
  <https://operations.nfl.com/updates/football-ops/new-nfl-kickoff-rule/>
- Play-by-play data: nflverse (<https://nflverse.nflverse.com>)
