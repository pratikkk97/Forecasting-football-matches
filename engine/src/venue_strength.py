"""Venue Strength Ratings for Premier League 1X2 forecasts.

Each team keeps four ratings, updated only from earlier matches:
home attack, home defence, away attack, and away defence.
Attack is goals scored in that venue. Defence is goals conceded in that venue.

A match is predicted from the home team's home ratings and the away team's
away ratings. The prediction is written before the ratings are updated.
This model is not GAP: the rating input is goals, not attacking-performance
statistics.
"""

from __future__ import annotations

from dataclasses import dataclass, field

import numpy as np
import pandas as pd

from results_models import OrdinalLogit, score_grid_1x2

DEFAULT_HOME_ATTACK = 1.50
DEFAULT_HOME_DEFENCE = 1.15
DEFAULT_AWAY_ATTACK = 1.15
DEFAULT_AWAY_DEFENCE = 1.50
RATING_FLOOR = 0.0


@dataclass
class VenueStrengthConfig:
    learning_rate: float
    home_weight: float
    away_weight: float
    season_carry: float
    mapping: str  # "poisson" or "ordinal"


@dataclass
class TeamVenueRatings:
    home_attack: float
    home_defence: float
    away_attack: float
    away_defence: float

    def as_array(self) -> np.ndarray:
        return np.array(
            [self.home_attack, self.home_defence, self.away_attack, self.away_defence],
            dtype=float,
        )

    @classmethod
    def from_array(cls, values: np.ndarray) -> "TeamVenueRatings":
        return cls(
            home_attack=float(values[0]),
            home_defence=float(values[1]),
            away_attack=float(values[2]),
            away_defence=float(values[3]),
        )

    def floored(self) -> "TeamVenueRatings":
        return TeamVenueRatings.from_array(np.maximum(self.as_array(), RATING_FLOOR))


def default_ratings() -> TeamVenueRatings:
    return TeamVenueRatings(
        home_attack=DEFAULT_HOME_ATTACK,
        home_defence=DEFAULT_HOME_DEFENCE,
        away_attack=DEFAULT_AWAY_ATTACK,
        away_defence=DEFAULT_AWAY_DEFENCE,
    )


def mean_ratings(ratings: list[TeamVenueRatings]) -> TeamVenueRatings:
    if not ratings:
        return default_ratings()
    stacked = np.vstack([item.as_array() for item in ratings])
    return TeamVenueRatings.from_array(stacked.mean(axis=0))


@dataclass
class VenueStrengthRatings:
    config: VenueStrengthConfig
    ratings: dict[str, TeamVenueRatings] = field(default_factory=dict)
    current_season: str | None = None
    season_teams: dict[str, set[str]] = field(default_factory=dict)

    def _promoted_prior(self, previous_season: str, current_teams: set[str]) -> TeamVenueRatings:
        previous_teams = self.season_teams.get(previous_season, set())
        departed = [
            self.ratings[team]
            for team in previous_teams
            if team not in current_teams and team in self.ratings
        ]
        if departed:
            return mean_ratings(departed)
        remaining = [self.ratings[team] for team in previous_teams if team in self.ratings]
        if remaining:
            return mean_ratings(remaining)
        return default_ratings()

    def start_season_if_needed(self, season: str, teams_in_season: set[str]) -> None:
        if self.current_season == season:
            return
        previous_season = self.current_season
        if previous_season is not None:
            league_mean = mean_ratings(
                [self.ratings[team] for team in self.season_teams[previous_season] if team in self.ratings]
            )
            carry = self.config.season_carry
            for team, rating in list(self.ratings.items()):
                shrunk = league_mean.as_array() + carry * (rating.as_array() - league_mean.as_array())
                self.ratings[team] = TeamVenueRatings.from_array(shrunk).floored()
            prior = self._promoted_prior(previous_season, teams_in_season)
            for team in teams_in_season:
                if team not in self.season_teams[previous_season]:
                    self.ratings[team] = TeamVenueRatings.from_array(prior.as_array())
        else:
            for team in teams_in_season:
                self.ratings.setdefault(team, default_ratings())
        self.current_season = season
        self.season_teams[season] = set(teams_in_season)
        for team in teams_in_season:
            self.ratings.setdefault(team, default_ratings())

    def team(self, name: str) -> TeamVenueRatings:
        if name not in self.ratings:
            self.ratings[name] = default_ratings()
        return self.ratings[name]

    def predict_goals(self, home: str, away: str) -> tuple[float, float]:
        home_ratings = self.team(home)
        away_ratings = self.team(away)
        home_goals = 0.5 * (home_ratings.home_attack + away_ratings.away_defence)
        away_goals = 0.5 * (away_ratings.away_attack + home_ratings.home_defence)
        return float(max(home_goals, 1e-6)), float(max(away_goals, 1e-6))

    def update(
        self,
        home: str,
        away: str,
        home_goals: int,
        away_goals: int,
        home_pred: float | None = None,
        away_pred: float | None = None,
    ) -> None:
        if home_pred is None or away_pred is None:
            home_pred, away_pred = self.predict_goals(home, away)
        home_error = float(home_goals) - home_pred
        away_error = float(away_goals) - away_pred
        rate = self.config.learning_rate
        phi_home = self.config.home_weight
        phi_away = self.config.away_weight

        home_ratings = self.team(home)
        away_ratings = self.team(away)

        home_ratings.home_attack = max(
            RATING_FLOOR, home_ratings.home_attack + phi_home * rate * home_error
        )
        home_ratings.away_attack = max(
            RATING_FLOOR, home_ratings.away_attack + (1.0 - phi_home) * rate * home_error
        )
        away_ratings.away_defence = max(
            RATING_FLOOR, away_ratings.away_defence + phi_away * rate * home_error
        )
        away_ratings.home_defence = max(
            RATING_FLOOR, away_ratings.home_defence + (1.0 - phi_away) * rate * home_error
        )

        away_ratings.away_attack = max(
            RATING_FLOOR, away_ratings.away_attack + phi_away * rate * away_error
        )
        away_ratings.home_attack = max(
            RATING_FLOOR, away_ratings.home_attack + (1.0 - phi_away) * rate * away_error
        )
        home_ratings.home_defence = max(
            RATING_FLOOR, home_ratings.home_defence + phi_home * rate * away_error
        )
        home_ratings.away_defence = max(
            RATING_FLOOR, home_ratings.away_defence + (1.0 - phi_home) * rate * away_error
        )


def poisson_1x2(home_goals: float, away_goals: float) -> np.ndarray:
    return score_grid_1x2(home_goals, away_goals, rho=0.0)


class VenueStrengthForecaster:
    """Walk-forward Venue Strength Ratings with a chosen 1X2 mapping."""

    def __init__(self, config: VenueStrengthConfig) -> None:
        self.config = config
        self.ratings = VenueStrengthRatings(config)
        self.mapper = OrdinalLogit()
        self.history_x: list[float] = []
        self.history_y: list[int] = []
        self.last_fit_season: str | None = None

    def start_season(self, season: str, teams_in_season: set[str]) -> None:
        self.ratings.start_season_if_needed(season, teams_in_season)
        if self.config.mapping == "ordinal" and season != self.last_fit_season:
            self.mapper.fit(
                np.array(self.history_x, dtype=float),
                np.array(self.history_y, dtype=int),
            )
            self.last_fit_season = season

    def predict_match(self, home: str, away: str) -> tuple[np.ndarray, float, float, float]:
        home_goals, away_goals = self.ratings.predict_goals(home, away)
        goal_diff = home_goals - away_goals
        if self.config.mapping == "ordinal":
            probs = self.mapper.predict_one(goal_diff)
        elif self.config.mapping == "poisson":
            probs = poisson_1x2(home_goals, away_goals)
        else:
            raise ValueError(f"unknown mapping: {self.config.mapping}")
        return probs, home_goals, away_goals, goal_diff

    def observe_result(
        self,
        home: str,
        away: str,
        home_goals: int,
        away_goals: int,
        home_pred: float,
        away_pred: float,
        outcome: int,
    ) -> None:
        self.ratings.update(
            home,
            away,
            home_goals,
            away_goals,
            home_pred=home_pred,
            away_pred=away_pred,
        )
        if self.config.mapping == "ordinal":
            self.history_x.append(home_pred - away_pred)
            self.history_y.append(outcome)


def config_grid() -> list[VenueStrengthConfig]:
    configs: list[VenueStrengthConfig] = []
    for mapping in ("poisson", "ordinal"):
        for learning_rate in (0.05, 0.10, 0.15, 0.20, 0.30, 0.40):
            for home_weight in (0.20, 0.35, 0.50, 0.65, 0.80, 0.95):
                for away_weight in (0.35, 0.50, 0.65, 0.80, 0.95):
                    for season_carry in (0.75, 0.90, 1.00):
                        configs.append(
                            VenueStrengthConfig(
                                learning_rate=learning_rate,
                                home_weight=home_weight,
                                away_weight=away_weight,
                                season_carry=season_carry,
                                mapping=mapping,
                            )
                        )
    return configs


def ratings_frame(model: VenueStrengthRatings, season: str) -> pd.DataFrame:
    rows = []
    teams = sorted(model.season_teams.get(season, model.ratings.keys()))
    for team in teams:
        rating = model.team(team)
        rows.append(
            {
                "season": season,
                "team": team,
                "home_attack": rating.home_attack,
                "home_defence": rating.home_defence,
                "away_attack": rating.away_attack,
                "away_defence": rating.away_defence,
            }
        )
    return pd.DataFrame(rows)
