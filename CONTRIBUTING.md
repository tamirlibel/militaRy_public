# Contributing to militaRy

Thank you for helping improve `militaRy`. The most useful contributions
are reproducible reports about installing the package, updating the
catalogue, searching, and downloading, and suggestions for new PME
organisations whose repositories are openly available.

## Before reporting a problem

1.  Restart R and reproduce the problem with the smallest practical
    example, for instance one provider and `max_records = 50`.
2.  Confirm the package version with `packageVersion("militaRy")`.
3.  Remove passwords, tokens, private paths, and downloaded documents
    from the report.
4.  If a download failed, note the `status` and `error` columns that
    [`download_documents()`](https://tamirlibel.github.io/militaRy_public/reference/download_documents.md)
    returned for it.

## A useful report

Include:

- operating system and R version;
- package installation method and version;
- the provider involved, if any;
- the smallest code that reproduces the problem;
- expected and actual behaviour;
- the complete error or warning;
- the output of
  [`catalogue_info()`](https://tamirlibel.github.io/militaRy_public/reference/catalogue_info.md)
  or
  [`download_status()`](https://tamirlibel.github.io/militaRy_public/reference/download_status.md)
  when relevant.

Do not attach harvested corpora, restricted documents, credentials,
signed temporary URLs, or local databases.

## Proposing code changes

Keep changes focused. Add or update tests for changed behaviour,
document new arguments and return values, and use British English in
package prose except in official names. Harvested metadata and
downloaded files must remain outside the package.

Before submitting a change, run:

``` r

devtools::document()
devtools::test()
devtools::check()
```

Tests replay recorded responses, so they run offline. Live tests against
the providers are off by default; run them only when needed, with
`Sys.setenv(MILITARY_LIVE_TESTS = "true")`.
