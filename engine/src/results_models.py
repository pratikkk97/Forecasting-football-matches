"""Results-only Premier League models: frequency, Elo, and Dixon-Coles."""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
import pandas as pd
from scipy.optimize import minimize
from scipy.special import gammaln

MAX_GOALS = 10
ELO_SCALE = 400.0
ELO_MEAN = 1500.0
DC_WINDOW_DAYS = 365 * 8
PROMOTED_ATTACK_PRIOR = -0.20
PROMOTED_DEFENCE_PRIOR = 0.20


def kickoff_minutes(value: object) -> float:
    if value is None or (isinstance(value, float) and np.isnan(value)):
        return np.nan
    text = str(value).strip()
    if not text or text.lower() == "nan":
        return np.nan
    hours, minutes = text.split(":")
    return int(hours) * 60 + int(minutes)


def prepare_matches(fixtures: pd.DataFrame) -> pd.DataFrame:
    matches = fixtures.copy()
    matches["match_date"] = pd.to_datetime(matches["match_date"])
    matches["kickoff_minutes"] = matches["kickoff"].map(kickoff_minutes)
    matches["has_kickoff"] = matches["kickoff_minutes"].notna()
    matches = matches.sort_values(
        ["match_date", "kickoff_minutes", "source_order"],
        kind="mergesort",
    ).reset_index(drop=True)
    return matches


def scored_history_before(matches: pd.DataFrame, as_of: pd.Timestamp) -> pd.DataFrame:
    scored = matches["scored"].to_numpy()
    dates = matches["match_date"]
    return matches.loc[scored & (dates < as_of)].copy()


class FrequencyBaseline:
    """Expanding historical home/draw/away frequencies."""

    def __init__(self) -> None:
        self.counts = np.zeros(3, dtype=float)

    def predict(self) -> np.ndarray:
        total = self.counts.sum()
        if total <= 0:
            return np.array([1.0 / 3.0, 1.0 / 3.0, 1.0 / 3.0])
        return self.counts / total

    def update(self, outcome: int) -> None:
        self.counts[int(outcome)] += 1.0


@dataclass
class EloConfig:
    k: float
    home_advantage: float
    season_carry: float
    promoted_rating: float


class EloRatings:
    def __init__(self, config: EloConfig) -> None:
        self.config = config
        self.ratings: dict[str, float] = {}
        self.current_season: str | None = None
        self.season_teams: dict[str, set[str]] = {}

    def _ensure_team(self, team: str, season: str) -> None:
        if team in self.ratings:
            return
        previous_teams = set()
        if self.current_season is not None:
            previous_teams = self.season_teams.get(self.current_season, set())
        if previous_teams and team not in previous_teams:
            self.ratings[team] = self.config.promoted_rating
        else:
            self.ratings[team] = ELO_MEAN

    def start_season_if_needed(self, season: str, teams_in_season: set[str]) -> None:
        if self.current_season == season:
            return
        if self.current_season is not None:
            carry = self.config.season_carry
            for team, rating in list(self.ratings.items()):
                self.ratings[team] = ELO_MEAN + carry * (rating - ELO_MEAN)
        self.current_season = season
        self.season_teams[season] = set(teams_in_season)
        for team in teams_in_season:
            self._ensure_team(team, season)

    def rating(self, team: str) -> float:
        return self.ratings.get(team, ELO_MEAN)

    def elo_diff(self, home: str, away: str) -> float:
        return self.rating(home) + self.config.home_advantage - self.rating(away)

    def update(self, home: str, away: str, home_score: int, away_score: int) -> None:
        expected_home = 1.0 / (1.0 + 10.0 ** (-self.elo_diff(home, away) / ELO_SCALE))
        if home_score > away_score:
            actual_home = 1.0
        elif home_score == away_score:
            actual_home = 0.5
        else:
            actual_home = 0.0
        delta = self.config.k * (actual_home - expected_home)
        self.ratings[home] = self.rating(home) + delta
        self.ratings[away] = self.rating(away) - delta


class OrdinalLogit:
    """Ordered logit mapping a scalar strength difference to 1X2.

    Categories are ordered away < draw < home. The linear predictor is
    intercept-free; cut-points absorb the average home advantage remaining
    after the Elo home term.
    """

    def __init__(self) -> None:
        self.cut_away = -0.4
        self.cut_home = 0.4
        self.beta = 0.004
        self.fitted = False

    def predict_one(self, x: float) -> np.ndarray:
        return self.predict(np.array([x], dtype=float))[0]

    def predict(self, x: np.ndarray) -> np.ndarray:
        x = np.asarray(x, dtype=float)
        eta = self.beta * x
        cdf_away = _logistic(self.cut_away - eta)
        cdf_draw = _logistic(self.cut_home - eta)
        p_away = cdf_away
        p_draw = np.clip(cdf_draw - cdf_away, 1e-12, 1.0)
        p_home = np.clip(1.0 - cdf_draw, 1e-12, 1.0)
        probs = np.column_stack([p_home, p_draw, p_away])
        probs = np.clip(probs, 1e-12, 1.0)
        probs /= probs.sum(axis=1, keepdims=True)
        return probs

    def fit(self, x: np.ndarray, outcomes: np.ndarray) -> None:
        x = np.asarray(x, dtype=float)
        outcomes = np.asarray(outcomes, dtype=int)
        if len(x) < 50:
            return

        def unpack(params: np.ndarray) -> tuple[float, float, float]:
            cut_away = params[0]
            gap = np.log1p(np.exp(params[1]))  # positive gap, softplus
            cut_home = cut_away + gap
            beta = params[2]
            return cut_away, cut_home, beta

        def nll(params: np.ndarray) -> float:
            cut_away, cut_home, beta = unpack(params)
            eta = beta * x
            cdf_away = _logistic(cut_away - eta)
            cdf_draw = _logistic(cut_home - eta)
            p_away = np.clip(cdf_away, 1e-12, 1.0)
            p_home = np.clip(1.0 - cdf_draw, 1e-12, 1.0)
            p_draw = np.clip(cdf_draw - cdf_away, 1e-12, 1.0)
            chosen = np.where(
                outcomes == 0,
                p_home,
                np.where(outcomes == 1, p_draw, p_away),
            )
            return float(-np.mean(np.log(chosen)))

        start = np.array([self.cut_away, 0.0, self.beta], dtype=float)
        result = minimize(nll, start, method="L-BFGS-B")
        if result.success or result.fun < nll(start):
            cut_away, cut_home, beta = unpack(result.x)
            self.cut_away = float(cut_away)
            self.cut_home = float(cut_home)
            self.beta = float(beta)
            self.fitted = True


def _logistic(z: np.ndarray | float) -> np.ndarray | float:
    z = np.clip(z, -60.0, 60.0)
    return 1.0 / (1.0 + np.exp(-z))


def dixon_coles_tau(
    home_goals: np.ndarray,
    away_goals: np.ndarray,
    lam: np.ndarray,
    mu: np.ndarray,
    rho: float,
) -> np.ndarray:
    tau = np.ones_like(lam, dtype=float)
    m00 = (home_goals == 0) & (away_goals == 0)
    m01 = (home_goals == 0) & (away_goals == 1)
    m10 = (home_goals == 1) & (away_goals == 0)
    m11 = (home_goals == 1) & (away_goals == 1)
    tau[m00] = 1.0 - lam[m00] * mu[m00] * rho
    tau[m01] = 1.0 + lam[m01] * rho
    tau[m10] = 1.0 + mu[m10] * rho
    tau[m11] = 1.0 - rho
    return tau


def score_grid_1x2(lam: float, mu: float, rho: float, max_goals: int = MAX_GOALS) -> np.ndarray:
    goals = np.arange(max_goals + 1)
    home_pmf = np.exp(goals * np.log(max(lam, 1e-12)) - lam - gammaln(goals + 1.0))
    away_pmf = np.exp(goals * np.log(max(mu, 1e-12)) - mu - gammaln(goals + 1.0))
    grid = np.outer(home_pmf, away_pmf)
    grid[0, 0] *= 1.0 - lam * mu * rho
    grid[0, 1] *= 1.0 + lam * rho
    grid[1, 0] *= 1.0 + mu * rho
    grid[1, 1] *= 1.0 - rho
    grid = np.clip(grid, 0.0, None)
    total = grid.sum()
    if total <= 0:
        return np.array([1.0 / 3.0, 1.0 / 3.0, 1.0 / 3.0])
    grid /= total
    p_home = float(np.tril(grid, k=-1).sum())
    p_away = float(np.triu(grid, k=1).sum())
    p_draw = float(np.trace(grid))
    probs = np.array([p_home, p_draw, p_away], dtype=float)
    probs = np.clip(probs, 1e-12, 1.0)
    return probs / probs.sum()


@dataclass
class DixonColesFit:
    teams: list[str]
    attack: dict[str, float]
    defence: dict[str, float]
    home_advantage: float
    rho: float
    xi: float
    success: bool
    n_matches: int


class DixonColesModel:
    def __init__(self, xi: float) -> None:
        self.xi = float(xi)
        self.last_fit: DixonColesFit | None = None

    def fit(self, history: pd.DataFrame, as_of: pd.Timestamp, extra_teams: set[str]) -> DixonColesFit:
        as_of = pd.Timestamp(as_of)
        if not history.empty:
            age = (as_of - pd.to_datetime(history["match_date"])).dt.days
            history = history.loc[age <= DC_WINDOW_DAYS].copy()

        if history.empty:
            teams = sorted(extra_teams)
            fit = DixonColesFit(
                teams=teams,
                attack={team: PROMOTED_ATTACK_PRIOR for team in teams},
                defence={team: PROMOTED_DEFENCE_PRIOR for team in teams},
                home_advantage=0.25,
                rho=-0.05,
                xi=self.xi,
                success=False,
                n_matches=0,
            )
            self.last_fit = fit
            return fit

        observed_teams = set(history["home_team"]).union(history["away_team"])
        teams = sorted(observed_teams)
        prior_attack, prior_defence = self._promoted_prior(observed_teams)
        index = {team: i for i, team in enumerate(teams)}
        n_teams = len(teams)
        home_idx = history["home_team"].map(index).to_numpy()
        away_idx = history["away_team"].map(index).to_numpy()
        home_goals = history["home_score"].astype(int).to_numpy()
        away_goals = history["away_score"].astype(int).to_numpy()
        log_fact_home = gammaln(home_goals + 1.0)
        log_fact_away = gammaln(away_goals + 1.0)
        age_days = (as_of - pd.to_datetime(history["match_date"])).dt.days.to_numpy(dtype=float)
        weights = np.exp(-self.xi * np.maximum(age_days, 0.0))
        weight_sum = float(weights.sum())
        match_counts = (
            np.bincount(home_idx, minlength=n_teams) + np.bincount(away_idx, minlength=n_teams)
        ).astype(float)
        ridge = 6.0 / (match_counts + 6.0)
        prior_att = np.zeros(n_teams)
        prior_def = np.zeros(n_teams)
        previous = self.last_fit
        for i, team in enumerate(teams):
            if match_counts[i] < 20:
                prior_att[i] = prior_attack
                prior_def[i] = prior_defence
            elif previous is not None and team in previous.attack:
                prior_att[i] = previous.attack[team]
                prior_def[i] = previous.defence[team]
        m00 = (home_goals == 0) & (away_goals == 0)
        m01 = (home_goals == 0) & (away_goals == 1)
        m10 = (home_goals == 1) & (away_goals == 0)
        m11 = (home_goals == 1) & (away_goals == 1)

        def objective(params: np.ndarray) -> tuple[float, np.ndarray]:
            attack = params[:n_teams]
            defence = params[n_teams : 2 * n_teams]
            home_adv = params[2 * n_teams]
            rho = params[2 * n_teams + 1]
            lam = np.exp(np.clip(home_adv + attack[home_idx] + defence[away_idx], -8.0, 4.0))
            mu = np.exp(np.clip(attack[away_idx] + defence[home_idx], -8.0, 4.0))
            tau = dixon_coles_tau(home_goals, away_goals, lam, mu, rho)
            tau = np.clip(tau, 1e-12, None)
            log_lik = (
                home_goals * np.log(lam)
                - lam
                - log_fact_home
                + away_goals * np.log(mu)
                - mu
                - log_fact_away
                + np.log(tau)
            )
            nll = float(
                -(weights * log_lik).sum() / weight_sum
                + 5.0 * attack.mean() ** 2
                + np.sum(ridge * ((attack - prior_att) ** 2 + (defence - prior_def) ** 2)) / n_teams
            )

            d_eta_lam = home_goals - lam
            d_eta_mu = away_goals - mu
            dlogtau_dlam = np.zeros_like(lam)
            dlogtau_dmu = np.zeros_like(mu)
            dlogtau_drho = np.zeros_like(lam)
            dlogtau_dlam[m00] = -mu[m00] * rho / tau[m00]
            dlogtau_dmu[m00] = -lam[m00] * rho / tau[m00]
            dlogtau_drho[m00] = -lam[m00] * mu[m00] / tau[m00]
            dlogtau_dlam[m01] = rho / tau[m01]
            dlogtau_drho[m01] = lam[m01] / tau[m01]
            dlogtau_dmu[m10] = rho / tau[m10]
            dlogtau_drho[m10] = mu[m10] / tau[m10]
            dlogtau_drho[m11] = -1.0 / tau[m11]
            d_eta_lam = d_eta_lam + lam * dlogtau_dlam
            d_eta_mu = d_eta_mu + mu * dlogtau_dmu

            grad_attack = (
                -(
                    np.bincount(home_idx, weights=weights * d_eta_lam, minlength=n_teams)
                    + np.bincount(away_idx, weights=weights * d_eta_mu, minlength=n_teams)
                )
                / weight_sum
            )
            grad_defence = (
                -(
                    np.bincount(away_idx, weights=weights * d_eta_lam, minlength=n_teams)
                    + np.bincount(home_idx, weights=weights * d_eta_mu, minlength=n_teams)
                )
                / weight_sum
            )
            grad_attack = grad_attack + 10.0 * attack.mean() / n_teams
            grad_attack = grad_attack + 2.0 * ridge * (attack - prior_att) / n_teams
            grad_defence = grad_defence + 2.0 * ridge * (defence - prior_def) / n_teams
            grad_home = float(-(weights * d_eta_lam).sum() / weight_sum)
            grad_rho = float(-(weights * dlogtau_drho).sum() / weight_sum)
            gradient = np.concatenate([grad_attack, grad_defence, [grad_home, grad_rho]])
            return nll, gradient

        x0 = self._initial_params(teams, history)
        bounds = [(-4.0, 4.0)] * (2 * n_teams) + [(-1.0, 1.0), (-0.2, 0.2)]
        result = minimize(
            lambda p: objective(p)[0],
            x0,
            jac=lambda p: objective(p)[1],
            method="L-BFGS-B",
            bounds=bounds,
            options={"maxiter": 400},
        )
        if not result.success:
            retry = minimize(
                lambda p: objective(p)[0],
                self._cold_start(n_teams),
                jac=lambda p: objective(p)[1],
                method="L-BFGS-B",
                bounds=bounds,
                options={"maxiter": 500},
            )
            if retry.fun <= result.fun:
                result = retry

        attack_values = result.x[:n_teams] - result.x[:n_teams].mean()
        defence_values = result.x[n_teams : 2 * n_teams] + result.x[:n_teams].mean()
        attack = {team: float(attack_values[i]) for i, team in enumerate(teams)}
        defence = {team: float(defence_values[i]) for i, team in enumerate(teams)}
        for team in extra_teams:
            if team not in attack:
                attack[team] = prior_attack
                defence[team] = prior_defence
        fit = DixonColesFit(
            teams=sorted(set(teams).union(extra_teams)),
            attack=attack,
            defence=defence,
            home_advantage=float(result.x[2 * n_teams]),
            rho=float(result.x[2 * n_teams + 1]),
            xi=self.xi,
            success=bool(result.success),
            n_matches=int(len(history)),
        )
        self.last_fit = fit
        return fit

    def _promoted_prior(self, observed_teams: set[str]) -> tuple[float, float]:
        previous = self.last_fit
        if previous is None:
            return PROMOTED_ATTACK_PRIOR, PROMOTED_DEFENCE_PRIOR
        departed = [team for team in previous.teams if team not in observed_teams and team in previous.attack]
        if not departed:
            return PROMOTED_ATTACK_PRIOR, PROMOTED_DEFENCE_PRIOR
        return (
            float(np.mean([previous.attack[team] for team in departed])),
            float(np.mean([previous.defence[team] for team in departed])),
        )

    def predict_match(self, fit: DixonColesFit, home: str, away: str) -> np.ndarray:
        lam = float(
            np.exp(fit.home_advantage + fit.attack.get(home, 0.0) + fit.defence.get(away, 0.0))
        )
        mu = float(np.exp(fit.attack.get(away, 0.0) + fit.defence.get(home, 0.0)))
        return score_grid_1x2(lam, mu, fit.rho)

    def _cold_start(self, n_teams: int) -> np.ndarray:
        x0 = np.zeros(2 * n_teams + 2)
        x0[2 * n_teams] = 0.25
        x0[2 * n_teams + 1] = -0.05
        return x0

    def _initial_params(self, teams: list[str], history: pd.DataFrame) -> np.ndarray:
        n_teams = len(teams)
        x0 = self._cold_start(n_teams)
        previous = self.last_fit
        promoted_attack = 0.0
        promoted_defence = 0.0
        if previous is not None:
            current_season_teams = set(teams)
            previous_teams = set(previous.teams)
            relegated = [team for team in previous.teams if team not in current_season_teams]
            if relegated:
                promoted_attack = float(np.mean([previous.attack[team] for team in relegated]))
                promoted_defence = float(np.mean([previous.defence[team] for team in relegated]))
            for i, team in enumerate(teams):
                if team in previous.attack:
                    x0[i] = previous.attack[team]
                    x0[n_teams + i] = previous.defence[team]
                elif team not in previous_teams:
                    x0[i] = promoted_attack
                    x0[n_teams + i] = promoted_defence
            x0[2 * n_teams] = previous.home_advantage
            x0[2 * n_teams + 1] = previous.rho
        history_teams = set(history["home_team"]).union(history["away_team"])
        for i, team in enumerate(teams):
            if team not in history_teams and previous is None:
                x0[i] = promoted_attack
                x0[n_teams + i] = promoted_defence
        return x0
