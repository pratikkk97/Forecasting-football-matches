from results_models import EloConfig, EloRatings
from venue_strength import VenueStrengthConfig, VenueStrengthRatings, default_ratings


def test_elo_winner_gains_rating_and_loser_drops() -> None:
    ratings = EloRatings(
        EloConfig(k=20.0, home_advantage=60.0, season_carry=1.0, promoted_rating=1450.0)
    )
    ratings.start_season_if_needed("2018/19", {"Arsenal", "Chelsea"})
    before_home = ratings.rating("Arsenal")
    before_away = ratings.rating("Chelsea")
    ratings.update("Arsenal", "Chelsea", 2, 0)
    assert ratings.rating("Arsenal") > before_home
    assert ratings.rating("Chelsea") < before_away


def test_elo_season_carry_regresses_towards_the_mean() -> None:
    ratings = EloRatings(
        EloConfig(k=20.0, home_advantage=0.0, season_carry=0.5, promoted_rating=1450.0)
    )
    ratings.start_season_if_needed("2017/18", {"Arsenal", "Chelsea"})
    ratings.ratings["Arsenal"] = 1600.0
    ratings.start_season_if_needed("2018/19", {"Arsenal", "Chelsea"})
    assert ratings.rating("Arsenal") == 1550.0


def test_venue_strength_update_moves_ratings_towards_observed_goals() -> None:
    model = VenueStrengthRatings(
        VenueStrengthConfig(
            learning_rate=0.20,
            home_weight=0.60,
            away_weight=0.70,
            season_carry=1.0,
            mapping="poisson",
        )
    )
    model.start_season_if_needed("2018/19", {"Arsenal", "Chelsea"})
    home_pred, away_pred = model.predict_goals("Arsenal", "Chelsea")
    before = model.team("Arsenal").home_attack
    model.update("Arsenal", "Chelsea", home_goals=4, away_goals=0, home_pred=home_pred, away_pred=away_pred)
    assert model.team("Arsenal").home_attack > before
    assert model.team("Chelsea").away_defence > default_ratings().away_defence


def test_venue_strength_ratings_are_floored_at_zero() -> None:
    model = VenueStrengthRatings(
        VenueStrengthConfig(
            learning_rate=5.0,
            home_weight=1.0,
            away_weight=1.0,
            season_carry=1.0,
            mapping="poisson",
        )
    )
    model.start_season_if_needed("2018/19", {"Arsenal", "Chelsea"})
    model.team("Arsenal").home_attack = 0.05
    home_pred, away_pred = model.predict_goals("Arsenal", "Chelsea")
    model.update("Arsenal", "Chelsea", home_goals=0, away_goals=5, home_pred=home_pred, away_pred=away_pred)
    rating = model.team("Arsenal")
    assert rating.home_attack >= 0.0
    assert rating.home_defence >= 0.0
    assert rating.away_attack >= 0.0
    assert rating.away_defence >= 0.0
