# Results-only Premier League model trial

Walk-forward 1X2 forecasts from CC0 openfootball scores only.
GAP was not fit: goals alone cannot identify GAP attacking-performance ratings.

## Protocol

- History used to start ratings and frequencies: 1992/93 through 2014/15.
- Hyperparameters chosen on validation seasons: 2015/16, 2016/17, 2017/18.
- Held-out test seasons: 2018/19, 2019/20, 2020/21, 2021/22, 2022/23, 2023/24, 2024/25, 2025/26, 2026/27.
- 2026/27 is scored only through 12 October 2026 (60 matches). Later fixtures stay unscored.
- No random split. A match is predicted from earlier results only.
- Same-day leakage rule: if any kick-off that day is missing, the whole day is predicted before any of that day's results are used. If every kick-off is present, Elo and the frequency baseline update after each kick-off. Dixon-Coles is refit once per match date from earlier dates only.

## Chosen hyperparameters

- Elo: K=12.0, home advantage=100.0, season carry=0.85, promoted rating=1450.0.
- Elo mapped to 1X2 with an ordinal logit refit at each season start on earlier matches.
- Dixon-Coles: 8-year fitting window, time-decay xi=0.003 per day; rho and team strengths re-estimated at each match date from earlier scores. Clubs with no match in the window use a promoted-team prior.

## Held-out metrics

Primary ranking metric: three-outcome RPS. Log loss is the second strictly proper score.
Multiclass Brier is the mean of sum_k (p_k - o_k)^2 (range 0 to 2). Accuracy is reported but is a weak primary metric.

| Model | n | Log loss | RPS | Brier | Accuracy |
| --- | ---: | ---: | ---: | ---: | ---: |
| dixon_coles | 3100 | 0.9732 | 0.2007 | 0.5778 | 0.5335 |
| elo | 3100 | 0.9811 | 0.2032 | 0.5833 | 0.5335 |
| frequency | 3100 | 1.0724 | 0.2350 | 0.6490 | 0.4384 |

On the held-out seasons, **dixon_coles** has the lowest RPS (0.2007 on 3100 matches).

