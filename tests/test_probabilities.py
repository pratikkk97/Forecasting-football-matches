import numpy as np

from results_models import (
    DixonColesModel,
    EloConfig,
    EloRatings,
    FrequencyBaseline,
    OrdinalLogit,
    score_grid_1x2,
)
from venue_strength import VenueStrengthConfig, VenueStrengthForecaster, poisson_1x2


def _assert_simplex(probs: np.ndarray) -> None:
    probs = np.asarray(probs, dtype=float)
    assert probs.shape[-1] == 3
    assert np.all(probs >= -1e-12)
    assert np.all(probs <= 1.0 + 1e-12)
    np.testing.assert_allclose(probs.sum(axis=-1), 1.0, atol=1e-9)


def test_frequency_baseline_starts_uniform_and_stays_normalised() -> None:
    model = FrequencyBaseline()
    _assert_simplex(model.predict())
    model.update(0)
    model.update(0)
    model.update(1)
    probs = model.predict()
    _assert_simplex(probs)
    np.testing.assert_allclose(probs, [2 / 3, 1 / 3, 0.0])


def test_ordinal_logit_probabilities_sum_to_one() -> None:
    mapper = OrdinalLogit()
    grid = mapper.predict(np.array([-200.0, -20.0, 0.0, 40.0, 250.0]))
    _assert_simplex(grid)
    assert grid[0, 2] > grid[0, 0]
    assert grid[-1, 0] > grid[-1, 2]


def test_dixon_coles_score_grid_is_a_probability_distribution() -> None:
    _assert_simplex(score_grid_1x2(1.6, 1.1, rho=-0.08))
    _assert_simplex(score_grid_1x2(0.4, 2.4, rho=0.05))
    stronger_home = score_grid_1x2(2.2, 0.7, rho=-0.05)
    assert stronger_home[0] > stronger_home[2]


def test_elo_and_dixon_coles_match_forecasts_sum_to_one() -> None:
    elo = EloRatings(EloConfig(k=20.0, home_advantage=60.0, season_carry=0.85, promoted_rating=1450.0))
    elo.start_season_if_needed("2018/19", {"Arsenal", "Chelsea"})
    mapper = OrdinalLogit()
    _assert_simplex(mapper.predict_one(elo.elo_diff("Arsenal", "Chelsea")))

    model = DixonColesModel(xi=0.003)
    fit = model.fit(
        history=__import__("pandas").DataFrame(
            {
                "match_date": [],
                "home_team": [],
                "away_team": [],
                "home_score": [],
                "away_score": [],
            }
        ),
        as_of=__import__("pandas").Timestamp("2018-08-10"),
        extra_teams={"Arsenal", "Chelsea"},
    )
    _assert_simplex(model.predict_match(fit, "Arsenal", "Chelsea"))


def test_venue_strength_forecasts_sum_to_one() -> None:
    config = VenueStrengthConfig(
        learning_rate=0.15,
        home_weight=0.5,
        away_weight=0.65,
        season_carry=0.9,
        mapping="ordinal",
    )
    model = VenueStrengthForecaster(config)
    model.start_season("2018/19", {"Arsenal", "Chelsea"})
    probs, home_goals, away_goals, _ = model.predict_match("Arsenal", "Chelsea")
    _assert_simplex(probs)
    assert home_goals > 0
    assert away_goals > 0
    _assert_simplex(poisson_1x2(home_goals, away_goals))
