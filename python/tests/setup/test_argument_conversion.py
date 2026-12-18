"""
Tests for the conversion of Python arguments to R, and for the natively supported model types.
"""

import warnings

import numpy as np
import pandas as pd
import pytest
import xgboost as xgb
from sklearn.datasets import load_iris
from sklearn.ensemble import RandomForestClassifier
from sklearn.linear_model import LinearRegression

from pyshapr import explain


@pytest.fixture(scope="module")
def linear_setup():
    """A small linear regression model with four features."""
    rng = np.random.default_rng(1)
    x = pd.DataFrame(rng.normal(size=(120, 4)), columns=["a", "b", "c", "d"])
    y = x["a"] + 2 * x["b"] - x["c"] + 0.5 * x["d"] + rng.normal(scale=0.1, size=120)
    model = LinearRegression().fit(x, y)
    return {
        "model": model,
        "x_train": x.iloc[:100],
        "x_explain": x.iloc[100:103],
        "phi0": float(y.mean()),
        "seed": 1,
        "verbose": None,
    }


def shapley_values(explanation):
    """The estimated Shapley values without the id and `none` columns."""
    return explanation._explanation_dict["shapley_values_est"][["a", "b", "c", "d"]].to_numpy()


class TestArgumentConversion:
    """Lists, numpy arrays and scalars in arguments are converted to R vectors and matrices."""

    def test_list_in_iterative_args(self, linear_setup):
        explanation = explain(
            **linear_setup,
            approach="independence",
            iterative=True,
            max_n_coalitions=14,
            iterative_args={"initial_n_coalitions": 6, "n_coal_next_iter_factor_vec": [0.5, 1.0]},
        )
        assert np.all(np.isfinite(shapley_values(explanation)))

    def test_numpy_arrays_and_lists_in_approach_arguments(self, linear_setup):
        mu = linear_setup["x_train"].mean().to_numpy()
        cov_mat = linear_setup["x_train"].cov().to_numpy()
        from_default = explain(**linear_setup, approach="gaussian")
        from_array = explain(
            **linear_setup, approach="gaussian", gaussian_mu=mu, gaussian_cov_mat=cov_mat
        )
        from_list = explain(
            **linear_setup, approach="gaussian", gaussian_mu=mu.tolist(), gaussian_cov_mat=cov_mat
        )
        # The default mu and cov_mat are estimated from x_train, so the results are the same
        assert np.allclose(shapley_values(from_array), shapley_values(from_default))
        assert np.allclose(shapley_values(from_list), shapley_values(from_default))

    def test_causal_ordering_forms_give_the_same_values(self, linear_setup):
        args = dict(**linear_setup, approach="gaussian", asymmetric=True)
        by_name = explain(**args, causal_ordering=[["a"], ["b", "c"], ["d"]])
        by_index = explain(**args, causal_ordering=[[1], [2, 3], [4]])
        as_dict = explain(**args, causal_ordering={"x": [1], "y": [2, 3], "z": [4]})
        assert np.allclose(shapley_values(by_index), shapley_values(by_name))
        assert np.allclose(shapley_values(as_dict), shapley_values(by_name))

    def test_causal_ordering_mixed_component_raises_error(self, linear_setup):
        with pytest.raises(TypeError, match="causal_ordering"):
            explain(**linear_setup, approach="gaussian", causal_ordering=[["a", 2], ["c", "d"]])

    def test_scalar_confounding_applies_to_all_components(self, linear_setup):
        args = dict(**linear_setup, approach="gaussian", causal_ordering=[["a"], ["b", "c"], ["d"]])
        scalar = explain(**args, confounding=True)
        vector = explain(**args, confounding=[True, True, True])
        as_ints = explain(**args, confounding=[1, 1, 1])
        assert np.allclose(shapley_values(scalar), shapley_values(vector))
        assert np.allclose(shapley_values(as_ints), shapley_values(vector))

    def test_arrays_with_more_than_two_dimensions_raise_error(self, linear_setup):
        with pytest.raises(ValueError, match="more than 2 dimensions"):
            explain(**linear_setup, approach="gaussian", gaussian_cov_mat=np.zeros((4, 4, 1)))


class TestPrebuiltPredictModel:
    """Predictions for the natively supported sklearn and xgboost models."""

    def test_columns_in_other_order_than_the_model(self, linear_setup):
        columns = ["b", "a", "c", "d"]
        explanation = explain(
            **{
                **linear_setup,
                "x_train": linear_setup["x_train"][columns],
                "x_explain": linear_setup["x_explain"][columns],
            },
            approach="independence",
        )
        expected = linear_setup["model"].predict(linear_setup["x_explain"])
        assert np.allclose(explanation._explanation_dict["pred_explain"], expected)

    def test_xgboost_booster_with_columns_in_other_order_than_the_model(self, linear_setup):
        x_train, x_explain = linear_setup["x_train"], linear_setup["x_explain"]
        label = linear_setup["model"].predict(x_train)
        booster = xgb.train({"seed": 1}, xgb.DMatrix(x_train, label=label), num_boost_round=5)
        columns = ["b", "a", "c", "d"]
        explanation = explain(
            **{
                **linear_setup,
                "model": booster,
                "x_train": x_train[columns],
                "x_explain": x_explain[columns],
            },
            approach="independence",
        )
        expected = booster.predict(xgb.DMatrix(x_explain))
        assert np.allclose(explanation._explanation_dict["pred_explain"], expected)

    def test_multiclass_classifier_raises_error(self):
        iris = load_iris(as_frame=True)
        model = RandomForestClassifier(n_estimators=5, random_state=1).fit(iris.data, iris.target)
        with pytest.raises(ValueError, match="3 classes"):
            explain(
                model=model,
                x_train=iris.data.iloc[:140],
                x_explain=iris.data.iloc[140:142],
                phi0=0.3,
                approach="independence",
                seed=1,
                verbose=None,
            )


def test_vS_batching_method_other_than_forloop_warns(linear_setup):
    with pytest.warns(UserWarning, match="vS_batching_method"):
        explain(
            **linear_setup,
            approach="independence",
            extra_computation_args={"vS_batching_method": "future"},
        )
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        explain(
            **linear_setup,
            approach="independence",
            extra_computation_args={"vS_batching_method": "forloop"},
        )


def test_timing_summary_has_datetimes(linear_setup):
    summary = explain(**linear_setup, approach="independence")._explanation_dict["timing"][
        "summary"
    ]
    assert pd.api.types.is_datetime64_any_dtype(summary["init_time"])
    assert pd.api.types.is_datetime64_any_dtype(summary["end_time"])
