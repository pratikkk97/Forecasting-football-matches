import pandas as pd

from results_models import EloConfig, prepare_matches, scored_history_before
from train_results_only import iter_prediction_blocks, run_dixon_coles, run_elo, run_frequency
from train_venue_strength import run_venue_strength
from venue_strength import VenueStrengthConfig


def _fixture_frame() -> pd.DataFrame:
    return pd.DataFrame(
        [
            {
                "season": "2018/19",
                "match_date": "2018-08-11",
                "kickoff": "12:30",
                "home_team": "A",
                "away_team": "B",
                "home_score": 1,
                "away_score": 0,
                "scored": True,
                "source_order": 1,
            },
            {
                "season": "2018/19",
                "match_date": "2018-08-11",
                "kickoff": "15:00",
                "home_team": "C",
                "away_team": "D",
                "home_score": 0,
                "away_score": 0,
                "scored": True,
                "source_order": 2,
            },
            {
                "season": "2018/19",
                "match_date": "2018-08-11",
                "kickoff": "17:30",
                "home_team": "A",
                "away_team": "E",
                "home_score": 2,
                "away_score": 2,
                "scored": True,
                "source_order": 3,
            },
            {
                "season": "2018/19",
                "match_date": "2018-08-12",
                "kickoff": None,
                "home_team": "A",
                "away_team": "C",
                "home_score": 2,
                "away_score": 1,
                "scored": True,
                "source_order": 4,
            },
            {
                "season": "2018/19",
                "match_date": "2018-08-12",
                "kickoff": "16:00",
                "home_team": "B",
                "away_team": "D",
                "home_score": 0,
                "away_score": 1,
                "scored": True,
                "source_order": 5,
            },
            {
                "season": "2018/19",
                "match_date": "2018-08-18",
                "kickoff": "15:00",
                "home_team": "D",
                "away_team": "A",
                "home_score": 1,
                "away_score": 1,
                "scored": True,
                "source_order": 6,
            },
        ]
    )


def _probs(pred: pd.DataFrame) -> pd.DataFrame:
    return pred[["p_home", "p_draw", "p_away"]].reset_index(drop=True)


def _flip_first_same_day_result(matches: pd.DataFrame) -> pd.DataFrame:
    flipped = matches.copy()
    mask = (flipped["match_date"] == pd.Timestamp("2018-08-11")) & (flipped["home_team"] == "A")
    mask = mask & (flipped["away_team"] == "B")
    flipped.loc[mask, "home_score"] = 0
    flipped.loc[mask, "away_score"] = 2
    return flipped


def test_known_kickoffs_still_keep_the_whole_day_in_one_block() -> None:
    matches = prepare_matches(_fixture_frame())
    day = matches[matches["match_date"] == pd.Timestamp("2018-08-11")]
    blocks = iter_prediction_blocks(day)
    assert len(blocks) == 1
    assert list(blocks[0]["home_team"]) == ["A", "C", "A"]


def test_missing_kickoff_keeps_the_whole_day_in_one_block() -> None:
    matches = prepare_matches(_fixture_frame())
    day = matches[matches["match_date"] == pd.Timestamp("2018-08-12")]
    blocks = iter_prediction_blocks(day)
    assert len(blocks) == 1
    assert len(blocks[0]) == 2


def test_scored_history_before_excludes_the_as_of_date() -> None:
    matches = prepare_matches(_fixture_frame())
    history = scored_history_before(matches, pd.Timestamp("2018-08-12"))
    assert set(history["match_date"].dt.strftime("%Y-%m-%d")) == {"2018-08-11"}
    later = scored_history_before(matches, pd.Timestamp("2018-08-18"))
    assert later["match_date"].max() < pd.Timestamp("2018-08-18")


def test_frequency_baseline_does_not_use_same_day_results() -> None:
    matches = prepare_matches(_fixture_frame())
    pred, _ = run_frequency(matches, {"2018/19"}, "test")
    same_day = pred.iloc[0:3]
    assert (same_day["p_home"] == same_day["p_home"].iloc[0]).all()
    assert (same_day["p_draw"] == same_day["p_draw"].iloc[0]).all()
    assert (same_day["p_away"] == same_day["p_away"].iloc[0]).all()
    flipped, _ = run_frequency(_flip_first_same_day_result(matches), {"2018/19"}, "test")
    pd.testing.assert_frame_equal(_probs(pred.iloc[0:3]), _probs(flipped.iloc[0:3]))
    assert not _probs(pred.iloc[3:]).equals(_probs(flipped.iloc[3:]))


def test_elo_predictions_ignore_same_day_and_future_scores() -> None:
    matches = prepare_matches(_fixture_frame())
    config = EloConfig(k=20.0, home_advantage=60.0, season_carry=1.0, promoted_rating=1500.0)
    pred, _, _ = run_elo(matches, config, {"2018/19"}, "test")
    flipped, _, _ = run_elo(_flip_first_same_day_result(matches), config, {"2018/19"}, "test")
    pd.testing.assert_frame_equal(_probs(pred.iloc[0:3]), _probs(flipped.iloc[0:3]))
    assert not _probs(pred.iloc[3:]).equals(_probs(flipped.iloc[3:]))
    later = matches.copy()
    later.loc[later["match_date"] == pd.Timestamp("2018-08-18"), "home_score"] = 4
    later.loc[later["match_date"] == pd.Timestamp("2018-08-18"), "away_score"] = 0
    pred_later, _, _ = run_elo(later, config, {"2018/19"}, "test")
    pd.testing.assert_frame_equal(_probs(pred.iloc[:-1]), _probs(pred_later.iloc[:-1]))


def test_venue_strength_predictions_ignore_same_day_and_future_scores() -> None:
    matches = prepare_matches(_fixture_frame())
    config = VenueStrengthConfig(
        learning_rate=0.15,
        home_weight=0.5,
        away_weight=0.65,
        season_carry=0.9,
        mapping="ordinal",
    )
    pred, _, model = run_venue_strength(matches, config, {"2018/19"}, "test")
    flipped, _, _ = run_venue_strength(
        _flip_first_same_day_result(matches), config, {"2018/19"}, "test"
    )
    pd.testing.assert_frame_equal(_probs(pred.iloc[0:3]), _probs(flipped.iloc[0:3]))
    assert not _probs(pred.iloc[3:]).equals(_probs(flipped.iloc[3:]))
    later = matches.copy()
    later.loc[later["match_date"] == pd.Timestamp("2018-08-18"), "home_score"] = 4
    later.loc[later["match_date"] == pd.Timestamp("2018-08-18"), "away_score"] = 0
    pred_later, _, _ = run_venue_strength(later, config, {"2018/19"}, "test")
    pd.testing.assert_frame_equal(_probs(pred.iloc[:-1]), _probs(pred_later.iloc[:-1]))
    assert model.history_x


def test_dixon_coles_predictions_ignore_same_day_and_future_scores() -> None:
    matches = prepare_matches(_fixture_frame())
    pred = run_dixon_coles(matches, xi=0.0, score_seasons={"2018/19"}, split_name="test")
    assert len(pred) == 6
    flipped = _flip_first_same_day_result(matches)
    pred_flipped = run_dixon_coles(flipped, xi=0.0, score_seasons={"2018/19"}, split_name="test")
    pd.testing.assert_frame_equal(_probs(pred.iloc[0:3]), _probs(pred_flipped.iloc[0:3]))
    assert not _probs(pred.iloc[3:]).equals(_probs(pred_flipped.iloc[3:]))
    later = matches.copy()
    later.loc[later["match_date"] == pd.Timestamp("2018-08-18"), "home_score"] = 4
    later.loc[later["match_date"] == pd.Timestamp("2018-08-18"), "away_score"] = 0
    pred_later = run_dixon_coles(later, xi=0.0, score_seasons={"2018/19"}, split_name="test")
    pd.testing.assert_frame_equal(_probs(pred.iloc[:-1]), _probs(pred_later.iloc[:-1]))
