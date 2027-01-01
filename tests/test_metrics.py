import numpy as np
import pytest

from metrics import (
    accuracy,
    brier_multiclass,
    log_loss,
    outcomes_from_scores,
    rps_1x2,
    score_forecasts,
)


def test_outcomes_from_scores() -> None:
    outcomes = outcomes_from_scores(np.array([2, 1, 0]), np.array([1, 1, 3]))
    assert outcomes.tolist() == [0, 1, 2]


def test_perfect_forecasts_have_zero_rps_and_near_zero_log_loss() -> None:
    probs = np.array([[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]])
    outcomes = np.array([0, 1, 2])
    assert rps_1x2(probs, outcomes) == pytest.approx(0.0)
    assert log_loss(probs, outcomes) == pytest.approx(0.0, abs=1e-12)
    assert brier_multiclass(probs, outcomes) == pytest.approx(0.0)
    assert accuracy(probs, outcomes) == pytest.approx(1.0)


def test_rps_known_three_outcome_example() -> None:
    # Home win, forecast (0.5, 0.3, 0.2):
    # cumulative forecast (0.5, 0.8), observed (1, 1)
    # RPS = 0.5 * ((0.5-1)^2 + (0.8-1)^2) = 0.145
    probs = np.array([[0.5, 0.3, 0.2]])
    outcomes = np.array([0])
    assert rps_1x2(probs, outcomes) == pytest.approx(0.145)


def test_log_loss_matches_negative_mean_log_probability() -> None:
    probs = np.array([[0.7, 0.2, 0.1], [0.2, 0.5, 0.3]])
    outcomes = np.array([0, 2])
    expected = -0.5 * (np.log(0.7) + np.log(0.3))
    assert log_loss(probs, outcomes) == pytest.approx(expected)


def test_score_forecasts_rejects_probabilities_that_do_not_sum_to_one() -> None:
    probs = np.array([[0.5, 0.5, 0.5]])
    with pytest.raises(ValueError, match="sum to 1"):
        score_forecasts(probs, np.array([0]))
