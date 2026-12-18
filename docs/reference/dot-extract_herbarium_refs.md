# Extract Specimen References from a Herbarium String (Internal Helper)

Reads every collector and number written in one herbarium cell. A number
takes the collector written before it, or the previous number's
collector when only separators come in between:

## Usage

``` r
.extract_herbarium_refs(herbarium_string)
```

## Arguments

- herbarium_string:

  Character string

## Value

Data frame with collector, number (integer) and suffix (lower case,
\`NA\` when none); zero rows when nothing could be read

## Details

\- \`"Dauby 1234"\` gives Dauby 1234 - \`"Dauby 1234; 1240"\` and
\`"Dauby 1234 et 1240"\` give Dauby 1234 and Dauby 1240 - \`"Dauby 1234
/ Senterre 55"\` gives Dauby 1234 and Senterre 55 - \`"Dauby 1234a"\`
gives Dauby 1234 with suffix \`"a"\` - \`"Dauby & Senterre 1234"\` gives
\`"Dauby & Senterre"\` 1234: the collector string is matched to a
collector in the next step

Text in parentheses is ignored (herbarium codes, years).
