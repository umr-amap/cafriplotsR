# Match Parsed Herbarium References to Specimens (Internal Helper)

Joins the references read from the herbarium columns to the specimens of
the database on collector, collection number and suffix. Suffixes are
compared in lower case, a missing suffix matching only a missing (or
empty) one, so "Dauby 1234" and "Dauby 1234a" are different specimens.

## Usage

``` r
.match_parsed_to_specimens(parsed, specimens)
```

## Arguments

- parsed:

  Parsed references with id_colnam, extracted_number, extracted_suffix
  (optional) and the parser's other columns.

- specimens:

  Specimens with id_specimen, id_colnam, colnbr, suffix, idtax_f and
  colnam.

## Value

One row per reference and matching specimen, with id_specimen,
collector_name, specimen_idtax_n, match_status and match_note

## Details

A reference with no exact match but a specimen of the same collector and
number under another suffix gets \`match_status = "suffix_differs"\` and
the suffixes found in \`match_note\`, rather than a silent "not_found".
