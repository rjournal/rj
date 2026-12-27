# Save missing declarations for existing articles

Fetches the submission form responses for the given articles and writes
the AI, conflict of interest, article type and package use declarations
to each article's correspondence folder. Each form response (the
original submission and any revisions) is checked separately, by the
date of its timestamp, and only responses with missing declaration files
are written. Useful for articles processed by a version of
\[get_submissions()\] that did not save declarations.

## Usage

``` r
save_missing_declarations(ids, from = as.Date("2026-09-30"))
```

## Arguments

- ids:

  Character vector of article IDs, e.g. \`c("2026-207", "2026-118")\`.

- from:

  Responses before this date are skipped. The default is the date the
  submission form started asking for the AI declaration.

## Value

Invisibly, a data frame with one row per form response and whether its
declarations were written.
