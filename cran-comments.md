# CRAN submission comments

## Package: ksformat 0.8.8 (from 0.8.7)

### Test environments
- Local: R 4.6.2 on macOS (arm64)
- GitHub Actions: R 4.1, R 4.2, R 4.3, R 4.4, R 4.5

### R CMD check results
- `R CMD check --as-cran ksformat_0.8.8.tar.gz`: 0 errors, 0 warnings, 2 notes,
  both benign: (a) the standard CRAN-incoming note showing the maintainer with
  "Days since last update: 2" (informational), and (b) `Skipping checking HTML
  validation: 'tidy' doesn't look like recent enough HTML Tidy` — a stale macOS
  system tool; the package itself draws no other notes. Tests, examples and
  full vignette re-build all pass.

### Summary of changes from 0.8.7 to 0.8.8

Documentation build fix only; no behavior changes, no API changes, no new
dependencies.

- Roxygen markdown is now enabled (`Roxygen: list(markdown = TRUE)` in
  DESCRIPTION). Several help topics had been authored with markdown syntax
  (inline code, `[fn()]` cross-links, bold headings); without the flag these
  reached the generated Rd files as literal characters and were displayed raw
  in `?help` pages. All Rd files were regenerated; code spans, cross-links
  and emphasis now render correctly.

### Backward compatibility
- Fully backward-compatible (documentation rendering only).

### Downstream dependencies
- None identified (regular CRAN submission).
