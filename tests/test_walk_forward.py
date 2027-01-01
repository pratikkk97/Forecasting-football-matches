import pandas as pd

from results_models import prepare_matches, scored_history_before
from train_results_only import iter_prediction_blocks, run_dixon_coles, run_frequency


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
                "match_date": "2018-08-12",
                "kickoff": None,
                "home_team": "A",
                "away_team": "C",
                "home_score": 2,
                "away_score": 1,
                "scored": True,
                "source_order": 3,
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
                "source_order": 4,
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
                "source_order": 5,
            },
        ]
    )


def test_missing_kickoff_keeps_the_whole_day_in_one_block() -> None:
    matches = prepare_matches(_fixture_frame())
    day = matches[matches["match_date"] == pd.Timestamp("2018-08-12")]
    blocks = iter_prediction_blocks(day)
    assert len(blocks) == 1
    assert len(blocks[0]) == 2


def test_known_kickoffs_split_a_day_into_ordered_blocks() -> None:
    matches = prepare_matches(_fixture_frame())
    day = matches[matches["match_date"] == pd.Timestamp("2018-08-11")]
    blocks = iter_prediction_blocks(day)
    assert len(blocks) == 2
    assert list(blocks[0]["home_team"]) == ["A"]
    assert list(blocks[1]["home_team"]) == ["C"]


def test_scored_history_before_excludes_the_as_of_date() -> None:
    matches = prepare_matches(_fixture_frame())
    history = scored_history_before(matches, pd.Timestamp("2018-08-12"))
    assert set(history["match_date"].dt.strftime("%Y-%m-%d")) == {"2018-08-11"}
    later = scored_history_before(matches, pd.Timestamp("2018-08-18"))
    assert later["match_date"].max() < pd.Timestamp("2018-08-18")


def test_frequency_baseline_does_not_use_same_block_results() -> None:
    matches = prepare_matches(_fixture_frame())
    pred, _ = run_frequency(matches, {"2018/19"}, "test")
    # The first scored match has no history, so the forecast is uniform.
    first = pred.iloc[0]
    assert first["p_home"] == first["p_draw"] == first["p_away"]


def test_dixon_coles_predictions_ignore_same_day_and_future_scores() -> None:
    matches = prepare_matches(_fixture_frame())
    pred = run_dixon_coles(matches, xi=0.0, score_seasons={"2018/19"}, split_name="test")
    assert len(pred) == 5
    # Re-running after flipping a later result must not change earlier forecasts.
    flipped = matches.copy()
    flipped.loc[flipped["match_date"] == pd.Timestamp("2018-08-18"), "home_score"] = 4
    flipped.loc[flipped["match_date"] == pd.Timestamp("2018-08-18"), "away_score"] = 0
    pred_flipped = run_dixon_coles(flipped, xi=0.0, score_seasons={"2018/19"}, split_name="test")
    earlier = pred.iloc[:-1][["p_home", "p_draw", "p_away"]].to_numpy()
    earlier_flipped = pred_flipped.iloc[:-1][["p_home", "p_draw", "p_away"]].to_numpy()
    assert (earlier == earlier_flipped).all()
