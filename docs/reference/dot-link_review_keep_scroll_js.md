# Keep the Scroll Position When the Review Table Redraws (Internal Helper)

Ticking a link sends the change to the server, which recomputes the
review and reloads the table data in place (\`DT::replaceData()\`, page
kept). While DataTables rebuilds the body and its row groups the page is
briefly shorter, and the browser scrolls back to the top. The position
(of the page and of the table's horizontal scroll) is recorded when a
tick box or a bulk button is pressed, and restored once the table is
drawn again.

## Usage

``` r
.link_review_keep_scroll_js()
```

## Value

A \`DT::JS()\` callback for \`DT::datatable()\`
