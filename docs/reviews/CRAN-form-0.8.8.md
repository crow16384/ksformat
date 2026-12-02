# CRAN form text — ksformat 0.8.8 (from 0.8.7)

## A) Paste-ready text for the submission form field (~950 chars)

```
This is a documentation-only bug-fix release; no behavior changes, no API
changes, no new dependencies, no new CRAN tasks.

Roxygen markdown was not enabled in the package, so help topics that had been
authored with markdown syntax (inline code, [fn()] cross-links, bold headings)
reached the generated Rd files as literal characters and were displayed raw in
?help pages. DESCRIPTION now sets Roxygen: list(markdown = TRUE) and all Rd
files were regenerated; code spans, cross-links and emphasis render correctly.

R CMD check --as-cran (R 4.6.2, macOS arm64): 0 errors, 0 warnings, 2 notes,
both benign: the standard CRAN-incoming note (maintainer, "Days since last
update: 2") and "Skipping checking HTML validation: 'tidy' doesn't look like
recent enough HTML Tidy" — an environmental note from the stale macOS system
tidy; the package itself draws no other notes. Tests, examples and vignette
rebuilds pass.
```

## B) Notes

- cran-comments.md in the repo carries the same text in full form.
- 0.8.7 is already published on CRAN (this is its direct successor), so no
  need to re-describe the 0.8.6 bug-fix set in this submission.
- The 1-note `tidy` explanation is reused verbatim from the accepted 0.8.7
  submission.
