# Venue Strength Ratings trial

Walk-forward 1X2 forecasts from CC0 openfootball scores only.
Venue Strength Ratings keep four ratings per team: home attack, home defence,
away attack, and away defence. Attack is goals scored in that venue.
Defence is goals conceded in that venue. This model is not GAP.

## Protocol

- History used to start ratings: 1992/93 through 2014/15.
- Hyperparameters chosen on validation seasons: 2015/16, 2016/17, 2017/18.
- Held-out test seasons: 2018/19, 2019/20, 2020/21, 2021/22, 2022/23, 2023/24, 2024/25, 2025/26, 2026/27.
- 2026/27 is scored only through 12 October 2026 (60 matches). Later fixtures stay unscored.
- No random split. A match is predicted from earlier results only.
- Same-day leakage rule: if any kick-off that day is missing, the whole day is predicted before any of that day's results are used. If every kick-off is present, ratings update after each kick-off.
- Dixon-Coles, Elo, and the frequency baseline are the existing results-only forecasts on the same 3,100 held-out matches.

## Rating rule

- Predicted home goals = mean(home team's home attack, away team's away defence).
- Predicted away goals = mean(away team's away attack, home team's home defence).
- After the result, ratings move toward the observed goals and are floored at zero.
- Returning teams carry ratings across seasons, shrunk toward the previous league mean.
- Promoted teams start from the previous season's relegated-team average ratings.

## Chosen hyperparameters

- Learning rate=0.15, home weight=0.5, away weight=0.65, season carry=0.9.
- Mapping from predicted goals to 1X2: ordinal.

## Held-out metrics

Primary ranking metric: three-outcome RPS. Log loss is the second strictly proper score.
Multiclass Brier is the mean of sum_k (p_k - o_k)^2 (range 0 to 2). Accuracy is reported but is a weak primary metric.

| Model | n | Log loss | RPS | Brier | Accuracy |
| --- | ---: | ---: | ---: | ---: | ---: |
| Dixon-Coles | 3100 | 0.9732 | 0.2007 | 0.5778 | 0.5335 |
| Venue Strength Ratings | 3100 | 0.9776 | 0.2021 | 0.5811 | 0.5323 |
| Elo | 3100 | 0.9811 | 0.2032 | 0.5833 | 0.5335 |
| Frequency baseline | 3100 | 1.0724 | 0.2350 | 0.6490 | 0.4384 |

Venue Strength Ratings lose to Dixon-Coles on held-out RPS (0.2021 vs 0.2007 on 3100 matches).
On the held-out seasons, **Dixon-Coles** has the lowest RPS (0.2007 on 3100 matches).

