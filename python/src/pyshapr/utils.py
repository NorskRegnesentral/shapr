import warnings
from datetime import datetime
from typing import Any

import numpy as np
import pandas as pd
import rpy2.robjects as ro
from rpy2.rinterface import NULL, Sexp
from rpy2.robjects import Formula, default_converter
from rpy2.robjects.conversion import localconverter
from rpy2.robjects.functions import SignatureTranslatedFunction
from rpy2.robjects.numpy2ri import converter as np_converter
from rpy2.robjects.pandas2ri import _to_pandas_factor
from rpy2.robjects.pandas2ri import converter as pd_converter
from rpy2.robjects.vectors import (
    BoolVector,
    DataFrame,
    FactorVector,
    FloatMatrix,
    FloatVector,
    IntVector,
    ListVector,
    Matrix,
    POSIXct,
    StrVector,
)


@pd_converter.rpy2py.register(FactorVector)
def rpt2py_factorvector(obj: FactorVector) -> pd.Categorical:
    return _to_pandas_factor(obj)


def py2r(obj: Any) -> Any:
    with localconverter(default_converter + np_converter + pd_converter) as converter:
        robj = converter.py2rpy(obj)
    return robj


def _is_scalar_of(values: list[Any], types: tuple[type, ...]) -> bool:
    """
    Check whether all values are scalars of the given types.

    Parameters
    ----------
    values : list
        The values to check.
    types : tuple of type
        The allowed scalar types.

    Returns
    -------
    bool
        `True` if every value is an instance of `types` and not a container.
    """
    return all(
        isinstance(v, types) and not isinstance(v, (list, tuple, dict, np.ndarray)) for v in values
    )


def py2r_arg(obj: Any) -> Any:
    """
    Convert a Python argument value to R, recursing into dicts, lists and numpy arrays.

    Dicts become named R lists, lists and 1D arrays of numbers, logicals or strings become R vectors, and 2D arrays
    become R matrices. Other lists become unnamed R lists. R objects are returned as they are, and pandas objects
    are converted with `py2r()`.

    Parameters
    ----------
    obj : Any
        The value to convert.

    Returns
    -------
    Any
        The R object.

    Raises
    ------
    ValueError
        If `obj` is a numpy array with more than 2 dimensions.
    """
    if obj is None:
        return NULL
    if isinstance(obj, Sexp):
        return obj
    if isinstance(obj, (pd.DataFrame, pd.Series)):
        return py2r(obj)
    if isinstance(obj, dict):
        return ro.ListVector({str(key): py2r_arg(value) for key, value in obj.items()})
    if isinstance(obj, np.ndarray):
        if obj.ndim > 2:
            raise ValueError(
                f"Arrays with more than 2 dimensions are not supported, got {obj.ndim}."
            )
        if obj.ndim == 2:
            return ro.r.matrix(
                py2r_arg(obj.ravel(order="F").tolist()), nrow=obj.shape[0], ncol=obj.shape[1]
            )
        return py2r_arg(obj.ravel().tolist())
    if isinstance(obj, (list, tuple)):
        values = list(obj)
        if len(values) > 0:
            # bool is checked first, as it is a subclass of int
            if _is_scalar_of(values, (bool, np.bool_)):
                return ro.BoolVector([bool(v) for v in values])
            if _is_scalar_of(values, (int, np.integer)) and not any(
                isinstance(v, (bool, np.bool_)) for v in values
            ):
                return ro.IntVector([int(v) for v in values])
            if _is_scalar_of(values, (int, float, np.integer, np.floating)) and not any(
                isinstance(v, (bool, np.bool_)) for v in values
            ):
                return ro.FloatVector([float(v) for v in values])
            if _is_scalar_of(values, (str,)):
                return ro.StrVector(values)
        return ro.r.list(*[py2r_arg(v) for v in values])
    if isinstance(obj, (bool, np.bool_)):
        return ro.BoolVector([bool(obj)])
    if isinstance(obj, (int, np.integer)):
        return ro.IntVector([int(obj)])
    if isinstance(obj, (float, np.floating)):
        return ro.FloatVector([float(obj)])
    if isinstance(obj, str):
        return ro.StrVector([obj])
    return py2r(obj)


def _convert_dataframe_with_factors(robj: DataFrame) -> pd.DataFrame:
    """
    Convert R DataFrame to pandas DataFrame, preserving factor columns as categorical.

    This function efficiently handles DataFrames with factors by:
    1. Identifying which columns are factors
    2. Bulk-converting non-factor columns (fast, no warnings)
    3. Individually converting factor columns to pandas Categorical
    4. Combining and reordering to match original
    """
    # Identify factor and non-factor columns
    factor_cols = []
    non_factor_cols = []

    for col_name in robj.names:
        col_data = robj.rx2(col_name)
        if isinstance(col_data, FactorVector):
            factor_cols.append(col_name)
        else:
            non_factor_cols.append(col_name)

    # Converter for standard columns
    converter = default_converter + np_converter + pd_converter

    # Convert non-factor columns using standard (fast) method
    if non_factor_cols:
        non_factor_df = robj.rx(True, StrVector(non_factor_cols))
        result_df = converter.rpy2py(non_factor_df)
    else:
        result_df = pd.DataFrame(index=robj.rownames)

    # Convert factor columns individually to preserve as categorical
    for col_name in factor_cols:
        col_data = robj.rx2(col_name)
        result_df[col_name] = _to_pandas_factor(col_data)

    # Reorder columns to match original order
    result_df = result_df[list(robj.names)]

    return result_df


def r2py(robj: Any) -> Any:
    # Special handling for DataFrames with factor columns to preserve them as categorical
    if isinstance(robj, DataFrame):
        # Check if any columns are factors
        has_factors = any(isinstance(robj.rx2(col_name), FactorVector) for col_name in robj.names)

        if has_factors:
            result = _convert_dataframe_with_factors(robj)
        else:
            # No factors, use standard DataFrame conversion (faster, no warnings)
            converter = default_converter + np_converter + pd_converter
            result = converter.rpy2py(robj)

        # Date-time columns (e.g. in the timing summary) are otherwise converted to seconds since the epoch
        for col_name in robj.names:
            if isinstance(robj.rx2(col_name), POSIXct):
                # fromtimestamp() uses the local time zone rules, including daylight saving time, per value
                seconds = np.asarray(robj.rx2(col_name), dtype=float)
                result[col_name] = pd.to_datetime(
                    [pd.NaT if np.isnan(v) else datetime.fromtimestamp(v) for v in seconds]
                )
        return result
    else:
        # Not a DataFrame, use standard conversion
        converter = default_converter + np_converter + pd_converter
        obj = converter.rpy2py(robj)
        return obj


def recurse_r_tree(data: Any) -> Any:
    if data == NULL:
        return None
    elif isinstance(data, DataFrame):
        try:
            return r2py(data)
        except Exception:
            # The column "features" in internal$objects$X is known to cause problems
            d = {}
            for col in data.names:
                try:
                    d[col] = r2py(data.rx2(col))
                except Exception:
                    # We manually convert the elements of the column "features" in internal$objects$X
                    d[col] = [r2py(d) for d in data.rx2(col)]
            return pd.DataFrame(d, index=data.rownames)
    elif isinstance(data, (FloatVector, IntVector, BoolVector, FloatMatrix, Matrix)):
        return np.array(data)
    elif isinstance(data, FactorVector):
        return _to_pandas_factor(data)
    elif isinstance(data, POSIXct):
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            tmp = r2py(data).strftime("%Y-%m-%d %H:%M:%S")[0]
        return tmp
    elif isinstance(data, (SignatureTranslatedFunction, Formula)):
        return str(data)
    elif isinstance(data, ListVector):
        if isinstance(data.names, type(NULL)):
            data.names = [f"element_{i + 1}" for i in range(len(data))]
        return dict(zip(data.names, [recurse_r_tree(d) for d in data]))
    elif isinstance(data, StrVector):
        return [recurse_r_tree(d) for d in data]
    else:
        return data  # We reached the end of recursion (if not converted below, return the object as is)
