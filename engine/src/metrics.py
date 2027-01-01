"""Scoring rules for Premier League 1X2 probability forecasts."""

from __future__ import annotations

import numpy as np

OUTCOME_HOME = 0
OUTCOME_DRAW = 1
OUTCOME_AWAY = 2
OUTCOME_LABELS = ("H", "D", "A")

# Floor used only inside logarithms so a zero assigned to the true class
# cannot produce an infinite log loss. Reported probabilities are unclipped.
LOG_LOSS_EPS = 1e-15


def outcomes_from_scores(home_score: np.ndarray, away_score: np.ndarray) -> np.ndarray:
    home_score = np.asarray(home_score)
    away_score = np.asarray(away_score)
    out = np.full(home_score.shape, OUTCOME_DRAW, dtype=np.int8)
    out[home_score > away_score] = OUTCOME_HOME
    out[home_score < away_score] = OUTCOME_AWAY
    return out


def one_hot(outcomes: np.ndarray) -> np.ndarray:
    outcomes = np.asarray(outcomes, dtype=int)
    encoded = np.zeros((len(outcomes), 3), dtype=float)
    encoded[np.arange(len(outcomes)), outcomes] = 1.0
    return encoded


def log_loss(probs: np.ndarray, outcomes: np.ndarray) -> float:
    probs = np.asarray(probs, dtype=float)
    outcomes = np.asarray(outcomes, dtype=int)
    chosen = np.clip(probs[np.arange(len(outcomes)), outcomes], LOG_LOSS_EPS, 1.0)
    return float(-np.mean(np.log(chosen)))


def rps_1x2(probs: np.ndarray, outcomes: np.ndarray) -> float:
    """Three-outcome ranked probability score on the ordered scale H, D, A.

    Constantinou and Fenton (2012): RPS = 1/(r-1) * sum_{i=1}^{r-1} (F_i - O_i)^2
    with r = 3. Lower is better.
    """
    probs = np.asarray(probs, dtype=float)
    observed = one_hot(outcomes)
    cum_p = np.cumsum(probs, axis=1)[:, :2]
    cum_o = np.cumsum(observed, axis=1)[:, :2]
    return float(np.mean(0.5 * np.sum((cum_p - cum_o) ** 2, axis=1)))


def brier_multiclass(probs: np.ndarray, outcomes: np.ndarray) -> float:
    """Multiclass Brier score: mean over matches of sum_k (p_k - o_k)^2.

    Range is 0 to 2. Lower is better.
    """
    probs = np.asarray(probs, dtype=float)
    observed = one_hot(outcomes)
    return float(np.mean(np.sum((probs - observed) ** 2, axis=1)))


def accuracy(probs: np.ndarray, outcomes: np.ndarray) -> float:
    probs = np.asarray(probs, dtype=float)
    outcomes = np.asarray(outcomes, dtype=int)
    predicted = np.argmax(probs, axis=1)
    return float(np.mean(predicted == outcomes))


def score_forecasts(probs: np.ndarray, outcomes: np.ndarray) -> dict[str, float | int]:
    probs = np.asarray(probs, dtype=float)
    outcomes = np.asarray(outcomes, dtype=int)
    if len(probs) == 0:
        raise ValueError("cannot score an empty forecast set")
    if probs.shape != (len(outcomes), 3):
        raise ValueError(f"expected probabilities of shape (n, 3), got {probs.shape}")
    row_sums = probs.sum(axis=1)
    if not np.allclose(row_sums, 1.0, atol=1e-6):
        raise ValueError("1X2 probabilities must sum to 1")
    if np.any(probs < -1e-12) or np.any(probs > 1.0 + 1e-12):
        raise ValueError("1X2 probabilities must lie in [0, 1]")
    return {
        "n": int(len(outcomes)),
        "log_loss": log_loss(probs, outcomes),
        "rps": rps_1x2(probs, outcomes),
        "brier": brier_multiclass(probs, outcomes),
        "accuracy": accuracy(probs, outcomes),
    }
