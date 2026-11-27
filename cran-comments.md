## Submission

This is a new submission.

## Test environments

* local Windows 11 x64, R 4.6.1
* win-builder (R-devel, R-release)   <!-- run devtools::check_win_devel() -->
* R-hub (linux, macos)                <!-- run rhub::rhub_check() -->

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for reviewers

* Functions that query live web services (Google Trends via 'gtrendsR',
  Wikimedia Pageviews, GDELT) are wrapped in \dontrun{} in examples because
  they require internet access and are subject to external rate limits.
  All tests use mocked responses or simulated data (`mock = TRUE`) and do not
  access the internet.
* `install_live_dependencies()` and `google_trends_ready(auto_install = TRUE)`
  install optional packages only when called explicitly by the user;
  they are never called by examples, tests, or vignettes.
