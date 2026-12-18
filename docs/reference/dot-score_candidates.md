# Score All Candidate Column Matches (Internal Helper)

Evaluates all possible matches across exact, synonym, and fuzzy
strategies for both direct and feature columns. Returns candidates
ranked by final score, except that an exact match on a column name
always ranks first: the direct column multiplier must not let a synonym
hit on a direct column (\`stem\` for \`multi_tiges_id\`) beat a trait
named exactly like the user column (\`stem_diameter\`).

## Usage

``` r
.score_candidates(
  user_col_clean,
  direct_cols,
  feature_cols,
  synonyms,
  required_cols,
  similarity_threshold = 0.6
)
```

## Arguments

- user_col_clean:

  Cleaned user column name

- direct_cols:

  Direct database columns

- feature_cols:

  All feature columns (subplot + trait features)

- synonyms:

  Synonym dictionary (names are target columns, values are synonym
  lists)

- required_cols:

  Required column names

- similarity_threshold:

  Fuzzy match threshold

## Value

List of candidate matches, each with: match, method, category,
base_score, final_score. Exact matches first, then descending by
final_score. Returns NULL if no candidates found.

## Details

Synonyms are searched once across direct and feature targets together,
so the longest matching synonym wins whichever kind of column it points
to.
