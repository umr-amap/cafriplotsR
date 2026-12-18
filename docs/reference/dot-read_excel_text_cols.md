# Read a workbook with some columns forced to text

Tag columns have to arrive as text: \`22.10\` and \`22.1\` are two
recruits. Formatting an Excel column as Text only changes cells typed
afterwards, so a column is often a mix of text cells and number cells,
and readxl's guessing cannot be relied on to keep it whole. Every other
column is guessed as usual. A cell that was stored as a number still
reads as its number (\`22.1\`) — no reader can recover a zero Excel
never kept.

## Usage

``` r
.read_excel_text_cols(path, text_cols, guess_max = 5000, ...)
```

## Arguments

- path:

  Path to the workbook.

- text_cols:

  Names of the columns to read as text. Names absent from the sheet are
  ignored.

- guess_max:

  Rows used to guess the other columns' types.

- ...:

  Passed to \[readxl::read_excel()\] (e.g. \`sheet\`).

## Value

A data.frame.
