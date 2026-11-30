# CRAN submission comments

## Package: ksformat 0.8.7 (from 0.8.4)

### Test environments
- Local: R 4.6.2 on macOS (arm64)
- GitHub Actions: R 4.1, R 4.2, R 4.3, R 4.4, R 4.5

### R CMD check results
- `R CMD check --as-cran ksformat_0.8.7.tar.gz`: 0 errors, 0 warnings, 1 note
  (`Skipping checking HTML validation: 'tidy' doesn't look like recent enough HTML
  Tidy` — a stale macOS system tool; the package itself draws no notes. Tests,
  examples and full vignette re-build all pass).

### Summary of changes from 0.8.4 to 0.8.7

This submission rolls up three releases: 0.8.5 (documentation/branding only),
0.8.6 (bug fixes from a structured code review), and 0.8.7 (documentation only).
No exported function signatures change; no new dependencies are added.

#### Version 0.8.6 — bug fixes

- **Overlapping range precedence (main fix).** For non-multilabel formats with
  overlapping numeric/datetime ranges, the first range declared now wins
  (declaration order), matching the documented intent. A 0.6.5 performance sort
  had silently reordered the general matching path so that the smallest lower
  bound won instead, letting a wide catch-all range declared last steal matches
  from narrower ranges declared earlier. Disjoint ranges (the common case) are
  unaffected; precedence is now documented in `?fput` with worked examples.
- **Comma-containing keys no longer break range detection.** Under
  `type = "auto"`, a text key such as `"San Francisco, CA"` is no longer forced
  to numeric; only comma keys that parse as valid range specifications
  (`low,high[,inc_low[,inc_high]]`) create ranges. Degenerate range-like keys
  such as `"1,000"` (which parses as `low = 1, high = 0`) now degrade to plain
  discrete keys with a warning, instead of failing later at apply time with a
  `findInterval()` error.
- **Range keys now work for POSIXct value-type formats.** Previously bounds
  were parsed as `Date`, comparisons dispatched incompatible `Ops` methods, and
  every range lookup returned `NA` with warnings.
- `fputn()` / `fputc()` now warn when the format-name vector contains `NA`
  (those elements return `NA`) instead of silently skipping them.
- **Fractional seconds (`%OS`) are preserved for POSIXct input** in `TIME11.`,
  `TOD11`, `DATETIME22.` and other `%OS` patterns (previously the fraction was
  silently dropped); numeric-seconds output zero-pads correctly
  (`"12:30:00.50"` instead of `"12:30:0.50"`).
- Numeric display patterns (e.g. `"%10000000000.2f"`) now reject out-of-range
  width/digits at creation time instead of aborting cryptically at apply time.
- Formats and inverses created with `ignore_case = TRUE` now warn about
  case-insensitive duplicate keys (`"Yes"` + `"yes"`); previously such pairs
  silently pinned the first key.
- `fputk()` / `finputk()` validate component lengths (non-scalar components
  must share one length; scalars recycle) instead of silently
  partial-recycling mismatched vectors.
- Empty (`""`) mapping keys are rejected by all creators (`fnew()`,
  `finput()`, `fparse()`) with guidance to use `.missing`; they were
  unreachable at apply time (`is_missing("")` is `TRUE`) and previously caused
  crashes or silently dead rules.

#### Version 0.8.5 — documentation only

- Animated hero logo (GIF) added to the README and vignettes; vignettes declare
  `resource_files` so the asset ships with the installed package.
- Pkgdown site configuration reorganized (navbar article groups, landing-page
  hero, bundled cheatsheet link); these files are excluded from the source
  tarball.

#### Version 0.8.7 — documentation only

- The article "Non-standard Applications of ksformat for Clinical Trials and
  Other Tasks" now executes all example chunks at build time and displays their
  results (previously chunk execution was disabled, so examples appeared as
  code-only listings). Every example is thus validated against the package
  itself at build/check time.

### Backward compatibility
- All changes are backward-compatible; no breaking changes to existing exported
  functions or arguments. The one intentional behavior change is the
  overlapping-range precedence fix in 0.8.6: code that relied on the
  undocumented 0.6.5–0.8.5 "smallest lower bound first" ordering of
  *overlapping* (non-disjoint) ranges will now get declaration-order matching,
  which is what the documentation has always described.
- Existing code using `fnew()`, `fput()`, `finput()`, etc. continues to work
  without modification.

### Downstream dependencies
- None identified (regular CRAN submission).
