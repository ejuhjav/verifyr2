# verifyr2 (development version)

## Improvements
- Leave out office lock files (`~$...`, `.~lock....`) from folder comparisons.
- Improve summary comparison to return explicit match status as boolean in addition to the comparison message.

## Bug fixes
- Fix `object 'result' not found` error in `vrf_summary()` and `vrf_details()` when reading file contents fails; the error message is now returned as the comparison result.
- Fix html report stating that files are identical when they have differences that are not compared (e.g. omitted rows).
- Fix html report details ignoring the options that are applied but not saved.
- Fix html report showing the file name as `NA` for files available only in the second folder.
- Fix row numbering for single line differences in details comparison.
- Fix match/mismatch labeling logic in the html report template.

# verifyr2 1.3.0

## Improvements
- Refactor image comparison logic implementation to single place ([#73](https://github.com/ejuhjav/verifyr2/pull/73)).
- Use htmltools for HTML generation outside of shiny app ([#75](https://github.com/ejuhjav/verifyr2/pull/75)).
- Force word level comparison in HTML export ([#82](https://github.com/ejuhjav/verifyr2/pull/82)).
- Improve testing related to optional dependencies ([#83](https://github.com/ejuhjav/verifyr2/pull/83)).
- Implement comparator for excel files ([#76](https://github.com/ejuhjav/verifyr2/pull/76)).
- Add explicit lintr check to pipeline ([#87](https://github.com/ejuhjav/verifyr2/pull/87)).
- Add windows & macos checks to pipeline ([#90](https://github.com/ejuhjav/verifyr2/pull/90)).

# verifyr2 1.2.0

## Improvements
- Add configuration option descriptions ([#48](https://github.com/ejuhjav/verifyr2/pull/48)).
- Support ignoring differences in empty spaces ([#49](https://github.com/ejuhjav/verifyr2/pull/49)).
- Support word level details comparison (optional) ([#52](https://github.com/ejuhjav/verifyr2/pull/52)).
- Improve options cancel, reset, and detecting changes requiring data reloading ([#54](https://github.com/ejuhjav/verifyr2/pull/54)).
- Improve RTF reading to handle some invalid RTF contents ([#62](https://github.com/ejuhjav/verifyr2/pull/62)).
- Implement HTML report with full comparison details ([#66](https://github.com/ejuhjav/verifyr2/pull/66)).

## Bug fixes
- Fix issue with comment exporting with multiple folder loads ([#51](https://github.com/ejuhjav/verifyr2/pull/51)).
- Fix global variable usage in shiny app that was causing random behavior when running on server ([#60](https://github.com/ejuhjav/verifyr2/pull/60)).

# verifyr2 1.1.0

## Improvements
- Improve file content comparisons to be ~90% faster for large file contents and to not cap at 1000 lines ([#43](https://github.com/ejuhjav/verifyr2/pull/43)).

## Bug fixes
- Add missing 'purrr' library suggestion that is needed for running the 'shiny' application ([#41](https://github.com/ejuhjav/verifyr2/pull/41)).
- Fix 'omit' input usage in 'compare specific files' tab in 'shiny' application ([#42](https://github.com/ejuhjav/verifyr2/pull/42)).

# verifyr2 1.0.0
- Initial CRAN release.
