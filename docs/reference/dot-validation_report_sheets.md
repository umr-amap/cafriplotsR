# Sheets of the validation report

Sheets of the validation report

## Usage

``` r
.validation_report_sheets(result)
```

## Arguments

- result:

  Result of
  [`validate_individual_data()`](https://umr-amap.github.io/cafriplotsR/reference/validate_individual_data.md)
  or
  [`validate_plot_metadata()`](https://umr-amap.github.io/cafriplotsR/reference/validate_plot_metadata.md).

## Value

Named list of data frames, for
[`writexl::write_xlsx()`](https://docs.ropensci.org/writexl/reference/write_xlsx.html).
Tables without rows are left out, except the summary.
