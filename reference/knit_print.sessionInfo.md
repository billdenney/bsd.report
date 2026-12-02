# Print the sessionInfo in a way that is usable in knitr/rmarkdown reports

Each package is shown with its version and, when it was installed from a
git repository, the commit it was installed from: its `GithubSHA1` (as
remotes writes for a GitHub install), or else its `RemoteSha` when that
is a 40-character commit hash (as `remotes::install_git()` and pak
write). A `RemoteSha` that is not a commit hash, such as the version pak
writes there for a CRAN package, is not shown.

## Usage

``` r
# S3 method for class 'sessionInfo'
knit_print(x, ...)
```

## Arguments

- x:

  The output of sessionInfo() (if missing, it is generated)

- ...:

  Ignored

## Value

A knitr `asis_output()` version of the session info.
