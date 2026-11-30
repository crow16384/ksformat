# CRAN submission texts — ksformat 0.8.7 (from 0.8.4 on CRAN)

## A) Short form (paste into the submission form "describe changes" field)

Version 0.8.7 supersedes 0.8.4 and rolls up 0.8.5–0.8.7. All user-visible
functions and arguments are unchanged; no new dependencies.

0.8.6 fixes nine bugs found in a structured code review, the main ones:
(1) overlapping ranges in non-multilabel formats now match in declaration
order (first-declared wins), restoring the documented precedence that a 0.6.5
performance change had silently inverted; (2) comma-containing discrete keys
(e.g. "San Francisco, CA", "1,000") no longer mis-trigger numeric range
detection or crash at apply time; (3) range keys now work for POSIXct
formats (previously always NA with warnings); (4) %OS fractional seconds are
kept for POSIXct input; (5) NA format names in vectorized fputn()/fputc()
warn instead of silently returning NA; (6) out-of-range numeric pattern
widths error at creation; (7) case-insensitive duplicate keys warn when
ignore_case = TRUE; (8) fputk()/finputk() reject mismatched component
lengths instead of silent partial recycling; (9) empty "" mapping keys are
rejected with guidance to use .missing. 0.8.5 and 0.8.7 are documentation
only (logo asset; vignette examples now execute and show results, validated
against the package itself at build/check time). R CMD check --as-cran:
0 errors, 0 warnings, one
note purely from a stale macOS 'tidy' (HTML-validation skip). NEWS.md carries
the full per-version changelog.

## B) Full per-version summary

See cran-comments.md in the package (same content, expanded with one bullet
per fix) and NEWS.md sections "ksformat 0.8.5", "ksformat 0.8.6",
"ksformat 0.8.7".

## C) Headline behavior note for the maintainer correspondence, if asked

The only intentional behavior change since 0.8.4 is overlapping-range
precedence (0.8.6, item 1): results for formats whose ranges overlap and
overlap-conflict now follow declaration order as always documented; disjoint
range formats — the overwhelming majority — are bit-identical.
