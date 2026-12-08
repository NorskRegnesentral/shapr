"""
Output tests for causal ordering and asymmetric Shapley values.

These tests ensure that Shapley value computations with causal ordering
produce consistent results across different approaches, with and without
asymmetric mode and confounding.
"""

import pytest
from rpy2.rinterface_lib.embedded import RRuntimeError

from pyshapr import explain


def test_asymmetric_exact_policy(
    california_housing_data, trained_rf_regressor, causal_ordering_config
):
    """Asymmetric explanations with several components require and use all valid coalitions, with zero SDs."""
    x_train, x_explain, y_train, _ = california_housing_data
    kwargs = {
        "model": trained_rf_regressor,
        "x_train": x_train,
        "x_explain": x_explain.iloc[:1],
        "phi0": y_train.mean().item(),
        "approach": "gaussian",
        "asymmetric": True,
        "causal_ordering": causal_ordering_config,
        "n_MC_samples": 5,
        "seed": 1,
        "verbose": None,
    }
    for limit in ({"max_n_coalitions": 35}, {"iterative_args": {"max_n_coalitions": 35}}):
        with pytest.raises(RRuntimeError, match="at least 36"):
            explain(**kwargs, **limit)
    result = explain(**kwargs).get_r_object()
    internal = result.rx2("internal")
    assert len(internal.rx2("iter_list")) == 1
    assert internal.rx2("objects").rx2("X").nrow == 36
    assert all(value == 0 for column in result.rx2("shapley_values_sd")[1:] for value in column)


def test_unrestricted_asymmetric_matches_symmetric(
    california_housing_data, trained_rf_regressor, extract_shapley_outputs
):
    """Asymmetric explanations with a single component (no causal ordering) equal symmetric ones."""
    x_train, x_explain, y_train, _ = california_housing_data
    kwargs = {
        "model": trained_rf_regressor,
        "x_train": x_train,
        "x_explain": x_explain.iloc[:1],
        "phi0": y_train.mean().item(),
        "approach": "gaussian",
        "max_n_coalitions": 32,
        "iterative": False,
        "n_MC_samples": 5,
        "seed": 1,
        "verbose": None,
    }
    assert extract_shapley_outputs(explain(**kwargs, asymmetric=True)) == extract_shapley_outputs(
        explain(**kwargs, asymmetric=False)
    )


class TestCausalOrderingOutputs:
    """Output tests for causal ordering with various configurations."""

    @pytest.mark.snapshot
    def test_rf_regressor_gaussian_causal_symmetric(
        self,
        california_housing_data,
        trained_rf_regressor,
        causal_ordering_config,
        extract_shapley_outputs,
        snapshot,
    ):
        """Test RandomForest regressor with gaussian approach - symmetric with causal ordering."""
        dfx_train, dfx_explain, dfy_train, dfy_explain = california_housing_data

        explanation = explain(
            model=trained_rf_regressor,
            x_train=dfx_train,
            x_explain=dfx_explain,
            approach="gaussian",
            phi0=dfy_train.mean().item(),
            asymmetric=False,
            causal_ordering=causal_ordering_config,
            max_n_coalitions=50,
            seed=1,
        )

        result = extract_shapley_outputs(explanation)

        # Use syrupy for snapshot testing
        assert result == snapshot

    @pytest.mark.snapshot
    def test_rf_regressor_gaussian_causal_asymmetric(
        self,
        california_housing_data,
        trained_rf_regressor,
        causal_ordering_config,
        extract_shapley_outputs,
        snapshot,
    ):
        """Test RandomForest regressor with gaussian approach - asymmetric with causal ordering, no confounding."""
        dfx_train, dfx_explain, dfy_train, dfy_explain = california_housing_data

        explanation = explain(
            model=trained_rf_regressor,
            x_train=dfx_train,
            x_explain=dfx_explain,
            approach="gaussian",
            phi0=dfy_train.mean().item(),
            asymmetric=True,
            causal_ordering=causal_ordering_config,
            max_n_coalitions=50,
            seed=1,
        )

        result = extract_shapley_outputs(explanation)

        # Use syrupy for snapshot testing
        assert result == snapshot

    @pytest.mark.snapshot
    def test_rf_regressor_copula_causal_asymmetric_confounding(
        self,
        california_housing_data,
        trained_rf_regressor,
        causal_ordering_config,
        extract_shapley_outputs,
        snapshot,
    ):
        """Test RandomForest regressor with copula approach - asymmetric with causal ordering and confounding."""
        dfx_train, dfx_explain, dfy_train, dfy_explain = california_housing_data

        explanation = explain(
            model=trained_rf_regressor,
            x_train=dfx_train,
            x_explain=dfx_explain,
            approach="copula",
            phi0=dfy_train.mean().item(),
            asymmetric=True,
            causal_ordering=causal_ordering_config,
            confounding=[True, False, True],  # Confounding for components A, B, C
            max_n_coalitions=50,
            seed=1,
        )

        result = extract_shapley_outputs(explanation)

        # Use syrupy for snapshot testing
        assert result == snapshot

    @pytest.mark.snapshot
    def test_rf_regressor_ctree_causal_symmetric(
        self,
        california_housing_data,
        trained_rf_regressor,
        causal_ordering_config,
        extract_shapley_outputs,
        snapshot,
    ):
        """Test RandomForest regressor with ctree approach - symmetric with causal ordering."""
        dfx_train, dfx_explain, dfy_train, dfy_explain = california_housing_data

        explanation = explain(
            model=trained_rf_regressor,
            x_train=dfx_train,
            x_explain=dfx_explain,
            approach="ctree",
            phi0=dfy_train.mean().item(),
            asymmetric=False,
            causal_ordering=causal_ordering_config,
            max_n_coalitions=50,
            seed=1,
        )

        result = extract_shapley_outputs(explanation)

        # Use syrupy for snapshot testing
        assert result == snapshot
