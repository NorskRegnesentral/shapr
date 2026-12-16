import warnings
from collections.abc import Callable
from datetime import datetime
from typing import Any

import numpy as np
import pandas as pd
import rpy2.rinterface as ri
import rpy2.robjects as ro
from rpy2.rinterface import NA, NULL
from rpy2.robjects.vectors import FloatVector, ListVector, StrVector

from pyshapr._rutils import _check_shapr_feature_support, _importr
from pyshapr.explanation import Shapr
from pyshapr.utils import py2r, py2r_arg, r2py, recurse_r_tree

data_table = _importr("data.table")
shapr = _importr("shapr")
utils = _importr("utils")
base = _importr("base")
stats = _importr("stats")

# R closure factory that gives a Python loss function explicit two-argument formals,
# so it passes shapr's `check_extra_computation_args()` validation (which requires exactly two arguments).
_make_loss_wrapper = ro.r("function(py_fn) function(y, pred) py_fn(y, pred)")


def maybe_null(val: Any) -> Any:
    """Convert Python None to R NULL, otherwise return value as-is."""
    return val if val is not None else NULL


def _wrap_loss_func(loss_func: Callable) -> tuple[Any, Any]:
    """
    Wrap a Python loss function so it can be called from R during the SAGE computation.

    The function is first turned into an R-callable object via ``rpy2.rinterface.rternalize`` and then
    embedded in an R closure with explicit ``y`` and ``pred`` arguments. The explicit two-argument signature
    is required by shapr's ``check_extra_computation_args()`` validation.

    Parameters
    ----------
    loss_func : Callable
        A Python callable taking two arguments (the true response and the model prediction) and returning a
        single numeric loss value.

    Returns
    -------
    tuple of (Any, Any)
        The R function suitable for passing as ``extra_computation_args$global_loss_func`` and the underlying
        rternalized object. The caller must keep a reference to the latter alive for the whole computation,
        otherwise rpy2 may garbage-collect the Python callable while R still holds a reference to it.
    """

    @ri.rternalize
    def r_loss(y: Any, pred: Any) -> FloatVector:
        return FloatVector([float(loss_func(np.asarray(y), np.asarray(pred)))])

    return _make_loss_wrapper(r_loss), r_loss


def _build_extra_computation_args(
    extra_computation_args: dict[str, Any] | None,
) -> tuple[Any, list[Any]]:
    """
    Convert the Python ``extra_computation_args`` dict into an R list, wrapping ``global_loss_func`` if provided.

    Parameters
    ----------
    extra_computation_args : dict or None
        The user-supplied extra computation arguments. May contain the key ``"global_loss_func"`` with a Python
        callable used to measure the model loss when computing SAGE values (``scope="global"``).

    Returns
    -------
    tuple of (Any, list)
        An R ``ListVector`` mirroring ``extra_computation_args``, and a list of Python-side objects that must be
        kept alive for the duration of the computation (the rternalized loss callback, if any).
    """
    if extra_computation_args is None:
        return ro.ListVector({}), []

    converted = dict(extra_computation_args)
    keepalive: list[Any] = []
    loss_func = converted.get("global_loss_func")
    if callable(loss_func):
        wrapped, raw = _wrap_loss_func(loss_func)
        converted["global_loss_func"] = wrapped
        keepalive.append(raw)

    return py2r_arg(converted), keepalive


def explain(
    model: Any,
    x_explain: pd.DataFrame,
    x_train: pd.DataFrame,
    approach: str | list[str],
    phi0: float,
    iterative: bool | None = None,
    max_n_coalitions: int | None = None,
    group: dict[str, list[str]] | None = None,
    n_MC_samples: int = 1000,
    seed: int | None = None,
    verbose: str | list[str] | None = "basic",
    predict_model: Callable | None = None,
    get_model_specs: Callable | None = None,
    asymmetric: bool = False,
    causal_ordering: dict[str, list[str] | list[int]] | list[list[str] | list[int]] | None = None,
    confounding: bool | list[bool] | None = None,
    extra_computation_args: dict[str, Any] | None = None,
    iterative_args: dict[str, Any] | None = None,
    output_args: dict[str, Any] | None = None,
    scope: str = "local",
    y_explain: np.ndarray | pd.Series | None = None,
    **kwargs: Any,
) -> Shapr:
    """
    Explain the output of machine learning models with more accurately estimated Shapley values.

    Computes dependence-aware Shapley values for observations in `x_explain` from the specified
    `model` by using the method specified in `approach` to estimate the conditional expectation.

    Parameters
    ----------
    model: The model whose predictions we want to explain.
      `pyshapr` natively supports `sklearn`, `xgboost` and `keras` models.
      Unsupported models can still be explained by passing `predict_model` and (optionally) `get_model_specs`.
    x_explain: pd.DataFrame
      Contains the features whose predictions ought to be explained.
    x_train: pd.DataFrame
      Contains the data used to estimate the (conditional) distributions for the features
      needed to properly estimate the conditional expectations in the Shapley formula.
    approach: str or list[str]
      The method(s) to estimate the conditional expectation. All elements should
      either be `"arf"`, `"categorical"`, `"copula"`, `"ctree"`, `"empirical"`, `"gaussian"`,
      `"independence"`, `"regression_separate"`, `"regression_surrogate"`, `"timeseries"`, or `"vaeac"`.
    phi0: float
      The prediction value for unseen data, i.e. an estimate of the expected prediction without conditioning on any
      features. Typically we set this value equal to the mean of the response variable in our training data, but other
      choices such as the mean of the predictions in the training data are also reasonable.
    iterative: bool or None, optional
      If `None` (default), the argument is set to `True` if there are more than 5 features/groups, and `False` otherwise.
      The `"vaeac"` and `"regression_surrogate"` approaches do not support iterative estimation and always use direct
      (non-iterative) estimation: if `approach` contains either of them, `iterative` is set to `False`,
      with a warning if `iterative = True`.
      Asymmetric explanations also use direct estimation, warning if `iterative = True`.
      If `True`, the Shapley values are estimated iteratively in an iterative manner.
    max_n_coalitions: int or None, optional
      The upper limit on the number of unique feature/group coalitions to use in the iterative procedure
      (if `iterative = True`). If `iterative = False` it represents the number of feature/group coalitions to use directly.
      `max_n_coalitions = None` corresponds to `max_n_coalitions=2^n_features`.
      Asymmetric explanations require all valid coalitions.
      `None` uses that count, smaller limits raise an error, and larger limits are capped.
      This also applies to `iterative_args["max_n_coalitions"]`.
    group: dict or None, optional
      If `None` regular feature wise Shapley values are computed.
      If provided, group wise Shapley values are computed. `group` then contains lists of unique feature names with the
      features included in each of the different groups.
    n_MC_samples: int, optional
      Indicating the maximum number of samples to use in the Monte Carlo integration for every conditional expectation.
    seed: int or None, optional
      Specifies the seed before any randomness based code is being run.
      If `None` (default) the seed will be inherited from the calling environment.
    verbose: str or list[str] or None, optional
      Specifies the verbosity (printout detail level) through one or more of the strings `"basic"`, `"progress"`,
      `"convergence"`, `"shapley"`  and `"vS_details"`. `None` means no printout.
    predict_model: Callable, optional
      The prediction function used when `model` is not natively supported. The function must have two arguments, `model` and `newdata`
      which specify, respectively, the model and a pandas.DataFrame to compute predictions for. The function must give the prediction as a numpy.Array.
    get_model_specs: Callable, optional
      An optional function for checking model/data consistency when `model` is not natively supported. The function takes `model` as argument
      and provides a `dict` with 3 elements: `labels`, `classes`, and `factor_levels`.
    asymmetric: bool, optional
      If `False` (default), `explain` computes regular symmetric Shapley values. If `True`, then `explain` computes asymmetric Shapley values
      based on the (partial) causal ordering given by `causal_ordering`.
      With one component (including `causal_ordering = None`), the ordering is unrestricted, so regular symmetric
      Shapley values are computed with the usual sampling options, and the effective `asymmetric` flag is `False`.
      Otherwise, all valid coalitions are used with exact marginal-contribution weights.
      Coalition subsampling and iterative estimation are not supported. Coalition-sampling standard deviations
      are returned as zero; these do not quantify uncertainty in estimated coalition values.
    causal_ordering: list or dict or None, optional
      The components of the partial causal ordering that the coalitions must respect, as a list of lists (or a dict
      of lists, whose keys are ignored). Each component holds feature names (or group names), or feature indices
      counted from 1 as in R, e.g. `[["a"], ["b", "c"]]` or `[[1], [2, 3]]`.
    confounding: bool or list[bool] or None, optional
      Whether confounding is assumed for each component in `causal_ordering`, as a list of logicals, or a single
      logical that applies to all components.
    extra_computation_args: dict or None, optional
      Specifies extra arguments related to the computation of the Shapley values. Any argument accepted by
      shapr's `get_extra_comp_args_default()` may be passed as a dict key, e.g. `"paired_shap_sampling"`,
      `"semi_deterministic_sampling"`, `"kernelSHAP_reweighting"`, `"compute_sd"`, `"n_boot_samps"`,
      `"vS_batching_method"`, `"max_batch_size"`, `"min_n_batches"` and `"max_batch_cube_size"`; see the R help
      file for descriptions and default values. Lists and numpy arrays are converted to R vectors and matrices.
      pyshapr always computes the batches one by one in Python, as with `vS_batching_method = "forloop"` in R, so
      use that value in R to reproduce results from Python with the same seed. Other values give a warning.
      When `scope = "global"`, the key `"global_loss_func"` may be
      supplied with a Python callable taking two arguments (the true response and the model prediction, in that
      order) and returning a single numeric loss. If omitted, logistic (cross-entropy) loss is used for binary
      responses (values in 0/1) and mean squared error loss otherwise.
      For asymmetric explanations, `"compute_sd"` is forced to `False` (warning if `True` is requested),
      paired/semi-deterministic sampling is not supported, and reweighting and bootstrap counts have no effect.
    iterative_args: dict or None, optional
      Specifies the arguments for the iterative procedure. Any argument accepted by shapr's
      `get_iterative_args_default()` may be passed as a dict key, i.e. `"initial_n_coalitions"`,
      `"fixed_n_coalitions_per_iter"`, `"max_iter"`, `"convergence_tol"` and
      `"n_coal_next_iter_factor_vec"`; see the R help file for descriptions and default values.
    output_args: dict or None, optional
      Specifies certain arguments related to the output of the function. Any argument accepted by shapr's
      `get_output_args_default()` may be passed as a dict key, i.e. `"keep_samp_for_vS"`,
      `"MSEv_uniform_comb_weights"` and `"saving_path"`; see the R help file for descriptions and default values.
    scope: str, optional
      Either `"local"` (default) or `"global"`. If `"local"`, `explain` computes Shapley value explanations of
      individual predictions. If `"global"`, `explain` instead computes SAGE values (Shapley Additive Global
      importancE), which explain the global model loss over the observations in `x_explain` rather than
      individual predictions.
    y_explain: numpy.ndarray or pandas.Series or None, optional
      Only used (and required) when `scope = "global"`. The true response/outcome values corresponding to the
      observations in `x_explain`, used to evaluate the model loss when computing the SAGE values. Must be numeric
      and have the same number of elements as there are rows in `x_explain`.
    **kwargs: Further arguments passed to specific approaches.

    Returns
    -------
    Shapr
      A Shapr object containing the explanation with the following accessible components:
      - "shapley_values_est": pd.DataFrame with the estimated Shapley values.
      - "shapley_values_sd": pd.DataFrame with the standard deviation of the Shapley values.
      - "pred_explain": numpy.Array with the predictions for the explained observations.
      - "MSEv": dict with the values of the MSEv evaluation criterion.
      - "iterative_results": dict with the results of the iterative estimation.
      - "saving_path": str with the path where intermediate results are stored.
      - "internal": dict with the different parameters, data, functions and other output used internally.
      - "timing": dict containing timing information for the different parts of the computation.
    """

    # Without this check, it would be passed on to R as the unknown argument `prev.shapr_object` and ignored
    if kwargs.get("prev_shapr_object") is not None:
        raise ValueError(
            "`prev_shapr_object` is not supported in pyshapr. "
            "Use shapr's `explain()` in R to continue an earlier estimation."
        )

    _check_shapr_feature_support(shapr, scope)

    init_time = base.Sys_time()  # datetime.now()

    if seed is not None:
        base.set_seed(seed)

    # Gets and check feature specs from the model
    rfeature_specs = get_feature_specs(get_model_specs, model)

    # Fixes the conversion from dict to a named list of vectors in R
    r_group = (
        NULL
        if group is None
        else ListVector({key: StrVector(value) for key, value in group.items()})
    )

    r_causal_ordering = _causal_ordering_to_r(causal_ordering)

    # A single logical applies to all components, as in R
    r_confounding = (
        NULL
        if confounding is None
        else ro.BoolVector([bool(v) for v in np.atleast_1d(np.asarray(confounding))])
    )

    # Fixes method specific argument names by replacing first occurrence of "_" with "." and converts the values,
    # e.g. lists and numpy arrays to R vectors and matrices, and dicts to named lists
    if len(kwargs) > 0:
        kwargs = {
            key: py2r_arg(value) for key, value in change_first_underscore_to_dot(kwargs).items()
        }

    # Convert from None or dict to a named list in R
    iterative_args = ro.ListVector({}) if iterative_args is None else py2r_arg(iterative_args)

    output_args = ro.ListVector({}) if output_args is None else py2r_arg(output_args)

    _warn_vS_batching_method(extra_computation_args)

    if extra_computation_args is None:
        extra_computation_args = ro.ListVector({})
    else:
        extra_computation_args, _loss_keepalive = _build_extra_computation_args(
            extra_computation_args
        )

    # Convert the SAGE response vector to R
    r_y_explain = (
        NULL if y_explain is None else FloatVector(np.asarray(y_explain, dtype=float).ravel())
    )

    model_class = f"{type(model).__module__}.{type(model).__name__}"

    # Sets up and organizes input parameters
    # Checks the input parameters and their compatability
    # Checks data/model compatability

    if isinstance(approach, str):
        approach = [approach]

    if isinstance(verbose, str):
        verbose = [verbose]
    verbose = StrVector(verbose) if isinstance(verbose, list) else maybe_null(verbose)

    rinternal = shapr.setup(
        x_train=py2r(x_train),
        x_explain=py2r(x_explain),
        approach=StrVector(approach),
        phi0=phi0,
        max_n_coalitions=maybe_null(max_n_coalitions),
        group=r_group,
        n_MC_samples=n_MC_samples,
        seed=maybe_null(seed),
        feature_specs=rfeature_specs,
        verbose=verbose,
        iterative=maybe_null(iterative),
        iterative_args=iterative_args,
        asymmetric=asymmetric,
        causal_ordering=r_causal_ordering,
        confounding=r_confounding,
        output_args=output_args,
        extra_computation_args=extra_computation_args,
        scope=scope,
        y_explain=r_y_explain,
        init_time=init_time,
        is_python=True,
        model_class=model_class,
        **kwargs,
    )

    # Gets predict_model (if not passed to explain) and checks that predict_model gives correct format
    predict_model = get_predict_model(
        x_test=x_train.head(2), predict_model=predict_model, model=model
    )

    # Rebuild the list, as assigning into the nested rx2() element does not update rinternal
    rinternal.rx2["timing_list"] = ro.ListVector(
        {**dict(rinternal.rx2["timing_list"].items()), "test_prediction": base.Sys_time()}
    )

    rinternal = additional_regression_setup(rinternal, model, predict_model, x_train, x_explain)

    # Not called for approach %in% c("regression_surrogate","vaeac")
    rinternal = shapr.setup_approach(
        internal=rinternal
    )  # model and predict_model are not supported in Python

    # Set here, as setup_approach() returns from UseMethod() and cannot record its own timing
    rinternal.rx2["timing_list"] = ro.ListVector(
        {**dict(rinternal.rx2["timing_list"].items()), "setup_approach": base.Sys_time()}
    )

    rinternal.rx2["main_timing_list"] = rinternal.rx2["timing_list"]

    converged = False
    iter = len(rinternal.rx2("iter_list"))

    if seed is not None:
        base.set_seed(seed)

    shapr.cli_startup(rinternal, verbose)

    rinternal.rx2["iter_timing_list"] = ro.ListVector({})

    while not converged:
        shapr.cli_iter(verbose, rinternal, iter)

        rinternal.rx2["timing_list"] = ro.ListVector({"init": base.Sys_time()})

        # Setup the Shapley framework
        rinternal = shapr.shapley_setup(rinternal)

        # Only actually called for approach in ["regression_surrogate", "vaeac"]
        rinternal = shapr.setup_approach(rinternal)

        # Compute the vS
        vS_list = compute_vS(rinternal, model, predict_model)

        # Compute Shapley value estimates and bootstrapped standard deviations
        rinternal = shapr.compute_estimates(rinternal, vS_list)

        # Check convergence based on estimates and standard deviations (and thresholds)
        rinternal = shapr.check_convergence(rinternal)

        # Save intermediate results
        shapr.save_results(rinternal)

        # Preparing parameters for next iteration (does not do anything if already converged)
        rinternal = shapr.prepare_next_iteration(rinternal)

        # Printing iteration information
        shapr.print_iter(rinternal)

        # Setting globals to simplify the loop
        converged = rinternal.rx2("iter_list")[iter - 1].rx2("converged")[0]

        rinternal.rx2["timing_list"] = ro.ListVector(
            {**dict(rinternal.rx2["timing_list"].items()), "postprocess_res": base.Sys_time()}
        )

        # Add the current timing_list to the iter_timing_list
        rinternal.rx2["iter_timing_list"] = ro.ListVector(
            {
                **dict(rinternal.rx2["iter_timing_list"].items()),
                f"element_{iter}": rinternal.rx2["timing_list"],
            }
        )

        iter += 1

    rinternal.rx2["main_timing_list"] = ro.ListVector(
        {**dict(rinternal.rx2["main_timing_list"].items()), "main_computation": base.Sys_time()}
    )

    # Rerun after convergence to get the same output format as for the non-iterative approach
    routput = shapr.finalize_explanation(rinternal)

    rinternal.rx2["main_timing_list"] = ro.ListVector(
        {**dict(rinternal.rx2["main_timing_list"].items()), "finalize_explanation": base.Sys_time()}
    )

    routput.rx2["timing"] = shapr.compute_time(rinternal)

    if hasattr(shapr, "cli_finish"):
        shapr.cli_finish(rinternal, routput.rx2("timing"))

    # Some cleanup when doing testing
    testing = rinternal.rx2("parameters").rx2("testing")[0]
    if testing:
        routput = shapr.testing_cleanup(routput)

    # Convert R objects to Python objects
    shapley_values_est = recurse_r_tree(routput.rx2("shapley_values_est"))
    shapley_values_sd = recurse_r_tree(routput.rx2("shapley_values_sd"))
    pred_explain = recurse_r_tree(routput.rx2("pred_explain"))
    MSEv = recurse_r_tree(routput.rx2("MSEv"))
    iterative_results = recurse_r_tree(routput.rx2("iterative_results"))
    saving_path = recurse_r_tree(routput.rx2("saving_path"))
    internal = recurse_r_tree(routput.rx2("internal"))
    timing = recurse_r_tree(routput.rx2("timing"))

    explanation_dict = {
        "shapley_values_est": shapley_values_est,
        "shapley_values_sd": shapley_values_sd,
        "pred_explain": pred_explain,
        "MSEv": MSEv,
        "iterative_results": iterative_results,
        "saving_path": saving_path,
        "internal": internal,
        "timing": timing,
    }

    # Return the new Shapr class instance with both Python dict and R object
    return Shapr(explanation_dict, r_object=routput)


def _causal_ordering_to_r(causal_ordering: Any) -> Any:
    """
    Convert `causal_ordering` to an R list of feature names or (1-based) feature indices.

    Parameters
    ----------
    causal_ordering : list or dict or None
        A list of lists, or a dict of lists whose keys are ignored.

    Returns
    -------
    Any
        R `NULL` or an unnamed R list with one vector per component.
    """
    if causal_ordering is None:
        return NULL
    components = (
        list(causal_ordering.values())
        if isinstance(causal_ordering, dict)
        else list(causal_ordering)
    )
    r_components = []
    for component in components:
        values = [component] if isinstance(component, (str, int, np.integer)) else list(component)
        if all(isinstance(v, (int, np.integer)) and not isinstance(v, bool) for v in values):
            r_components.append(ro.IntVector([int(v) for v in values]))
        elif all(isinstance(v, str) for v in values):
            r_components.append(StrVector(values))
        else:
            raise TypeError(
                "Each component of `causal_ordering` must contain only feature names (str) or only feature "
                f"indices (int), got {component!r}."
            )
    return ro.r.list(*r_components)


def _warn_vS_batching_method(extra_computation_args: dict[str, Any] | None) -> None:
    """
    Warn that pyshapr ignores `vS_batching_method` values other than "forloop".

    Parameters
    ----------
    extra_computation_args : dict or None
        The user-supplied extra computation arguments.
    """
    method = (
        None if extra_computation_args is None else extra_computation_args.get("vS_batching_method")
    )
    if method is not None and method != "forloop":
        warnings.warn(
            f'`vS_batching_method = "{method}"` is ignored: pyshapr always computes the batches one by one, as with '
            '`vS_batching_method = "forloop"` in R.',
            UserWarning,
            stacklevel=3,
        )


def compute_vS(rinternal: Any, model: Any, predict_model: Callable) -> Any:
    iter = len(rinternal.rx2("iter_list"))

    S_batch = rinternal.rx2("iter_list")[iter - 1].rx2("S_batch")

    # verbose
    shapr.cli_compute_vS(rinternal)

    stats.rnorm(
        1
    )  # Perform a single sample to forward the RNG state one step. This is done to ensurie consistency with
    # future.apply::future_lapply in R which does this to to guarantee consistency for parallellization.
    # See ?future.apply::future_lapply for details

    vS_list = ro.ListVector({})
    for i, S in enumerate(S_batch):
        vS_list.rx2[i + 1] = batch_compute_vS(
            S=S, rinternal=rinternal, model=model, predict_model=predict_model
        )

    #### Adds v_S output above to any vS_list already computed ####
    vS_list = shapr.append_vS_list(vS_list, rinternal)

    return vS_list


def batch_compute_vS(S: Any, rinternal: Any, model: Any, predict_model: Callable) -> Any:
    regression = rinternal.rx2("parameters").rx2("regression")[0]

    # Check if we are to use regression or Monte Carlo integration to compute the contribution function values
    if regression:
        dt_vS = shapr.batch_prepare_vS_regression(S=S, internal=rinternal)
    else:
        # dt_vS is either only dt_vS or a list containing dt_vS and dt if internal$parameters$output_args$keep_samp_for_vS = TRUE
        dt_vS = batch_prepare_vS_MC(
            S=S, rinternal=rinternal, model=model, predict_model=predict_model
        )

    return dt_vS


def batch_prepare_vS_MC(S: Any, rinternal: Any, model: Any, predict_model: Callable) -> Any:
    feature_names = list(rinternal.rx2("parameters").rx2("feature_names"))
    keep_samp_for_vS = rinternal.rx2("parameters").rx2("output_args").rx2("keep_samp_for_vS")[0]
    causal_sampling = rinternal.rx2("parameters").rx2("causal_sampling")[0]

    dt = shapr.batch_prepare_vS_MC_auxiliary(
        S=S, internal=rinternal, causal_sampling=causal_sampling
    )

    dt = compute_preds(
        dt=dt,
        feature_names=feature_names,
        predict_model=predict_model,
        model=model,
    )

    dt_vS = shapr.compute_MCint(dt)

    if keep_samp_for_vS:
        return ro.ListVector({"dt_vS": dt_vS, "dt_samp_for_vS": dt})
    else:
        return dt_vS


def compute_preds(
    dt: Any,
    feature_names: list[str],
    predict_model: Callable,
    model: Any,
) -> Any:
    preds = predict_model(model, r2py(dt).loc[:, feature_names])

    return ro.r.cbind(dt, p_hat=ro.FloatVector(preds.tolist()))


def get_feature_specs(get_model_specs: Callable | None, model: Any) -> Any:
    model_class0 = type(model)

    if (get_model_specs is not None) and (not callable(get_model_specs)):
        raise ValueError("`get_model_specs` must be None or callable.")

    if get_model_specs is None:
        get_model_specs = prebuilt_get_model_specs(model)
        if get_model_specs is None:
            # R will issue a warning about this.
            return NULL

    if callable(get_model_specs):
        try:
            feature_specs = get_model_specs(model)
        except Exception as e:
            raise RuntimeError(
                f"The get_model_specs function of class `{model_class0}` is invalid.\nA basic function test threw the following error:\n{e}"
            ) from e

    if not isinstance(feature_specs, dict):
        raise ValueError(
            f"`get_model_specs` returned an object of type `{type(feature_specs)}`, but it should be of type `dict`"
        )
    if set(feature_specs.keys()) != {"labels", "classes", "factor_levels"}:
        raise ValueError(
            f'`get_model_specs` should return a `dict` with keys ["labels","classes","factor_levels"], but found keys {list(feature_specs.keys())}'
        )

    if feature_specs is None:
        rfeature_specs = NULL
    else:

        def py2r_or_na(v):
            return py2r(v) if v is not None else NA

        def strvec_or_na(v):
            if v is None:
                return NA
            strvec = StrVector(list(v.values()))
            strvec.names = list(v.keys())
            return strvec

        def listvec_or_na(v):
            if v is None:
                return NA
            return ro.ListVector({k: list(val) for k, val in v.items()})

        rfeature_specs = ro.ListVector(
            {
                "labels": py2r_or_na(feature_specs["labels"]),
                "classes": strvec_or_na(feature_specs["classes"]),
                "factor_levels": listvec_or_na(feature_specs["factor_levels"]),
            }
        )
    return rfeature_specs


def get_predict_model(x_test: pd.DataFrame, predict_model: Callable | None, model: Any) -> Callable:
    model_class0 = type(model)

    if (predict_model is not None) and (not callable(predict_model)):
        raise ValueError(f"predict_model must be callable, got {type(predict_model)}")

    if predict_model is None:
        predict_model = prebuilt_predict_model(model)
        if predict_model is None:
            raise ValueError(
                f"No pre-built predict_model for model of type {type(model)}. Please pass a custom predict_model to pyshapr.explain(...)."
            )

    try:
        tmp = py2r(predict_model(model, x_test))
    except Exception as e:
        raise RuntimeError(
            f"The predict_model function of class `{model_class0}` is invalid.\nA basic function test threw the following error:\n{e}"
        ) from e
    if not all(base.is_numeric(tmp)):
        raise RuntimeError("The output of predict_model is expected to be numeric.")
    if not (len(tmp) == 2):
        raise RuntimeError("The output of predict_model does not match the length of the input.")
    return predict_model


def prebuilt_get_model_specs(model: Any) -> Callable | None:
    # Look for XGBoost sklearn models first (before general sklearn check)
    try:
        import xgboost as xgb

        if isinstance(model, (xgb.XGBRegressor, xgb.XGBClassifier, xgb.XGBRanker)):

            def get_xgb_sklearn_specs(m):
                # Try to get feature names, fall back to None if not available
                try:
                    labels = m.feature_names_in_
                except AttributeError:
                    labels = None
                return {
                    "labels": labels,
                    "classes": None,
                    "factor_levels": None,
                }

            return get_xgb_sklearn_specs
    except (ImportError, AttributeError):
        pass

    # Look for xgboost.core.Booster
    try:
        import xgboost as xgb

        if isinstance(model, xgb.core.Booster):
            return lambda m: {
                "labels": np.array(m.feature_names) if m.feature_names else None,
                "classes": None,  # Not available from model object
                "factor_levels": None,  # Not available from model object
            }
    except (ImportError, AttributeError):
        pass

    # Look for sklearn models (general case)
    try:
        from sklearn.base import BaseEstimator

        if isinstance(model, BaseEstimator):

            def get_sklearn_specs(m):
                # Try to get feature names, fall back to None if not available
                try:
                    labels = m.feature_names_in_
                except AttributeError:
                    labels = None
                return {
                    "labels": labels,
                    "classes": None,
                    "factor_levels": None,
                }

            return get_sklearn_specs
    except (ImportError, AttributeError):
        pass

    return None


def _order_like_model(model: Any, x: pd.DataFrame) -> pd.DataFrame:
    """
    Order the columns of `x` as the model was fitted, as sklearn requires the same column order.

    Parameters
    ----------
    model : Any
        A fitted sklearn-compatible model. Models fitted on a pandas DataFrame have `feature_names_in_`.
    x : pd.DataFrame
        The data to predict on.

    Returns
    -------
    pd.DataFrame
        `x` with the columns in the fitted order, or `x` unchanged if the model has no feature names or they
        differ from the columns of `x`.
    """
    feature_names = getattr(model, "feature_names_in_", None)
    if feature_names is not None and set(feature_names) == set(x.columns):
        return x[list(feature_names)]
    return x


def prebuilt_predict_model(model: Any) -> Callable | None:
    # Look for sklearn
    try:
        from sklearn.base import is_classifier, is_regressor

        if is_classifier(model):
            n_classes = len(getattr(model, "classes_", []))
            if n_classes > 2:
                raise ValueError(
                    f"The classifier has {n_classes} classes, but only binary classifiers are supported natively, "
                    "where the probability of the second class is explained. Pass a `predict_model` that returns "
                    "the probability of the class to explain."
                )
            return lambda m, x: m.predict_proba(_order_like_model(m, x))[:, 1]
        if is_regressor(model):
            return lambda m, x: m.predict(_order_like_model(m, x)).flatten()
    except (ImportError, AttributeError):
        pass

    # Look for xgboost.core.Booster
    try:
        import xgboost as xgb

        if isinstance(model, xgb.core.Booster):
            return lambda m, x: m.predict(xgb.DMatrix(x, feature_names=x.columns.tolist()))
    except (ImportError, AttributeError):
        pass

    # Look for keras
    try:
        from keras.models import Model

        if isinstance(model, Model):

            def predict_fn(m, x):
                pred = m.predict(x)
                return pred.reshape(
                    pred.shape[0],
                )

            return predict_fn
    except Exception:
        pass

    return None


def compute_time(timing_list: dict[str, datetime]) -> dict[str, Any]:
    timing_secs = {
        f"{key}": (timing_list[key] - timing_list[prev_key]).total_seconds()
        for key, prev_key in zip(list(timing_list.keys())[1:], list(timing_list.keys())[:-1])
    }
    timing_output = {
        "init_time": timing_list["init_time"].strftime("%Y-%m-%d %H:%M:%S"),
        "total_time_secs": sum(timing_secs.values()),
        "timing_secs": timing_secs,
    }

    return timing_output


def additional_regression_setup(
    rinternal: Any,
    model: Any,
    predict_model: Callable,
    x_train: pd.DataFrame,
    x_explain: pd.DataFrame,
) -> Any:
    # Add the predicted response of the training and explain data to the internal list for regression-based methods
    regression = rinternal.rx2("parameters").rx2("regression")[0]
    if regression:
        rinternal = regression_get_y_hat(rinternal, model, predict_model, x_train, x_explain)

    return rinternal


def regression_get_y_hat(
    rinternal: Any,
    model: Any,
    predict_model: Callable,
    x_train: pd.DataFrame,
    x_explain: pd.DataFrame,
) -> Any:
    x_train_y_hat = predict_model(model, x_train)
    x_explain_y_hat = predict_model(model, x_explain)

    # Extract data list, add the predicted responses, and then updated rinternal (direct assignment did not work)
    data = rinternal.rx2["data"]
    data.rx2["x_train_y_hat"] = ro.FloatVector(x_train_y_hat.tolist())
    data.rx2["x_explain_y_hat"] = ro.FloatVector(x_explain_y_hat.tolist())
    rinternal.rx2["data"] = data

    return rinternal


def change_first_underscore_to_dot(kwargs: dict[str, Any]) -> dict[str, Any]:
    kwargs_tmp = {}
    for k, v in kwargs.items():
        kwargs_tmp[k.replace("_", ".", 1)] = v
    return kwargs_tmp
