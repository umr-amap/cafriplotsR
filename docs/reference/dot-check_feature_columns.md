# Feature columns that will not reach the database

Two ways a column meant as measurement metadata is lost without an
error: it is set as features_field but its name (or, in wide format, its
mapped feature) is not in \`traitlist\`, so the insert skips it; or it
is named exactly like a feature yet was left out of features_field, so
it is not imported at all. Both are said before the write, not found
afterwards.

## Usage

``` r
.check_feature_columns(config, con)
```

## Arguments

- config:

  Measurement configuration from step 3.

- con:

  Database connection or pool.

## Value

List with \`missing\` (features_field columns whose feature is not in
traitlist) and \`left_out\` (other columns named like a feature). Both
empty when traitlist cannot be read.
