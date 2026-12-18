# Check the Column Names of y and xreg in a Forecast

The lags, forecasts and groups are named `<column>.<lag>`,
`<column>.F<horizon>` and `<column>.<horizon>`. So the column names must
be distinct, and no name may be another column name followed by `.` and
a number (e.g. `Wind` and `Wind.1`), or the internal names are not
unique.

## Usage

``` r
check_forecast_column_names(column_names)
```

## Arguments

- column_names:

  Character vector. The column names of `y` and `xreg`.

## Value

`NULL`, invisibly. Gives an error if the names may clash.
