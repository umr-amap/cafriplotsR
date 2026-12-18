# Read remeasure-form exports into the legacy tree table

Reads the `arbre` and `recrue` workbooks of one or several devices, and
returns one table in the layout the rest of
[`process_openforis_census()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_census.md)
reads: `plot_plot_name`, `arbre` (tag of a tree already tagged),
`label_recrut` (tag of a recruit), `state` and `herbarium_nbe_char`.

## Usage

``` r
.read_openforis_remeasure(
  tree_file,
  recruit_file = NULL,
  recruit_state = "recruted",
  carry_forward = TRUE
)
```

## Arguments

- tree_file, recruit_file:

  Paths to the workbooks.

- recruit_state:

  Value written to `state` for recruits.

- carry_forward:

  Logical, see above.

## Value

List: `trees`, `new_stems` (recruits recorded as a new stem of an
existing tree, or NULL), `dropped_specimens` (or NULL) and
`carried_forward` (counts).

## Details

The form only asks for the light, the observations, the observations on
the diameter measurement and the POM again when they changed. With
`carry_forward = TRUE`, the previous value is written for every live
stem where the answer to "changed?" is not "yes", so that it is recorded
for this census too. A "yes" with no new value means the observation is
gone: nothing is carried.

A specimen number is kept only where `any_voucher` is "1" (yes): a
number left on a stem the team then marked as not collected is dropped
and reported.

Columns named `plot_name` and `tag` are accepted in place of
`plot_plot_name`, `arbre` (trees) and `tag` (recruits), so that tables
corrected by hand can be read too.
