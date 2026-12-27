# Ask an author to check their proof

Drafts an email asking the author to check the HTML and PDF versions of
their article on <https://rjournal.github.io>. Use this once the article
has been published there with
[`publish_article()`](https://rjournal.github.io/rj/reference/publish_article.md)
or
[`publish_issue()`](https://rjournal.github.io/rj/reference/publish_issue.md),
as the links are built from the article's slug. The email is also saved
in the correspondence folder. The article status is not changed.

## Usage

``` r
request_proof_check(article, due = Sys.Date() + 14)
```

## Arguments

- article:

  Article id, like `"2014-01"`

- due:

  Date by which corrections should be returned. Defaults to two weeks
  from today.

## Examples

``` r
if (FALSE) { # \dontrun{
request_proof_check("2020-114")
request_proof_check("2020-114", due = "2020-12-01")
} # }
```
