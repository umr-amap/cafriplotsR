# Launch Taxonomic Name Standardization App

Launch an interactive Shiny application for standardizing taxonomic
names against the Central African plant taxonomic backbone. The app
provides automatic matching with intelligent fuzzy search, manual review
capabilities, and export functionality.

## Usage

``` r
launch_taxonomic_match_app(
  data = NULL,
  name_column = NULL,
  language = c("fr", "en"),
  max_suggestions = 20,
  mode = c("interactive", "batch"),
  launch.browser = TRUE,
  project_dir = NULL
)
```

## Arguments

- data:

  Optional data.frame containing taxonomic names to standardize. If
  NULL, user will upload an Excel file through the app interface.

- name_column:

  Optional character string specifying the column name containing
  taxonomic names. If NULL, user will select interactively.

- language:

  Character, initial interface language. Options: - "fr" (French,
  default) - "en" (English)

- max_suggestions:

  Integer, most suggestions listed per name in the Review tab. Which
  ones are listed is set by the similarity slider; this only caps a long
  list. At most 50 are fetched. Default: 20

- mode:

  Character, review mode for unmatched names. Options: - "interactive"
  (default): Review names one-by-one - "batch": Review all names in
  table view (not yet implemented)

- launch.browser:

  Logical, whether to launch app in browser. Default: TRUE

- project_dir:

  Character, folder where projects are saved. Default (\`NULL\`): a
  \`taxo_projects\` folder under \`tools::R_user_dir("CafriplotsR",
  "data")\`, which stays the same whatever the working directory, so
  that projects are listed again on the next launch.

## Value

Invisibly returns NULL. The app runs until user closes it.

## Details

\## Workflow

After logging in (within the app), the app takes you through one step at
a time. A step bar at the top shows where you are; Back and Next move
between steps, and Next stays greyed out, with the reason beside it,
until the current step is done. Steps already visited can be reopened
from the step bar.

1\. \*\*Data\*\*: Upload an Excel or CSV file, or paste names. Skipped
when \`data\` is given. 2. \*\*Names\*\*: Choose the column holding the
taxon names (or the genus and epithet columns), with a preview of what
will be looked up. 3. \*\*Settings\*\*: Check the similarity threshold
(a percentage) and, where the database offers more than one, the
backbone whose names appear in the output. A summary lists everything
the run will use, next to the button that starts it. The matching uses a
hierarchical strategy: - Exact match on full name - Genus-constrained
fuzzy match (searches species within matched genera) - Full database
fuzzy match (last resort)

Changing a setting after a run marks its results out of date: the later
steps stay closed until the matching is run again. 4. \*\*Review\*\*:
Manually review unmatched names with suggestions (optional) 5.
\*\*Export\*\*: Download results in Excel, CSV, or RDS format 6.
\*\*Traits\*\*: Optionally add trait data (not offered offline)

\## Projects

Starting the matching creates a project: a single \`.cafritaxo\` file
(an SQLite database) holding the names as loaded, the settings, the
matching results, every review decision, and the checkpoint of a run
that was interrupted. Reopening it puts all of these back and returns to
the step the work was left at; an interrupted run resumes from its
checkpoint when Start is clicked.

\- \*\*Locally\*\*, the project is saved as you work, in
\`project_dir\`, and listed under \*Continue a project\* on the first
step at the next launch. - \*\*On the hosted app\*\*, nothing is kept on
the server: download the project from the bar at the top of the page,
and open the file on the first step to carry on. The bar says when there
are changes not yet downloaded.

A project file can be moved between computers, and between the local and
the hosted app.

\## Match Quality

The app uses the new \`match_taxonomic_names()\` function which
provides: - Intelligent genus-constrained fuzzy matching - Similarity
scoring for match quality assessment - Synonym resolution - Taxonomic
hierarchy information

\## Data Format

Input data should contain: - One column with taxonomic names (genus +
species, optionally with authors) - Other columns with associated data
(plots, measurements, etc.)

Output data includes all original columns plus: - \`idtax_n\`: Matched
taxon ID - \`idtax_good_n\`: Accepted taxon ID (for synonyms) -
\`matched_name\`: Matched name from backbone - \`corrected_name\`: Final
standardized name - \`match_method\`: How name was matched (exact,
genus_constrained, fuzzy) - \`match_score\`: Similarity score (0-1) -
\`is_synonym\`: Whether matched name is a synonym - \`accepted_name\`:
Accepted name if synonym

## See also

\- \[match_taxonomic_names()\] for the underlying matching function -
\[query_taxa()\] for programmatic taxonomic queries -
\[standardize_taxonomic_batch()\] for batch processing without Shiny

## Examples

``` r
if (FALSE) { # \dontrun{
# Launch with file upload interface
launch_taxonomic_match_app()

# Launch with R data
my_data <- read.csv("tree_inventory.csv")
launch_taxonomic_match_app(
  data = my_data,
  name_column = "species_name"
)

# Launch in French
launch_taxonomic_match_app(language = "fr")

# List up to 40 suggestions per name
launch_taxonomic_match_app(max_suggestions = 40)
} # }
```
