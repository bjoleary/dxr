# dxr 0.0.0.9012

* Switched to the native pipe (`|>`) and now require R >= 4.1.0. dxr no longer re-exports magrittr's `%>%`.

* Removed the dependencies on plyr (retired), magrittr, and lubridate.

* `build_panel_sheet()` and `build_evaluation_sheet()` now create `quantitative_truth` and `quantitative_result` as numeric rather than complex.

* Updated linting and GitHub Actions workflows.

# dxr 0.0.0.9011

* Added `two_test_series()` and `risk_analysis_series()` for two tests used in series.

# dxr 0.0.0.9010

* Added `format_big()`.

# dxr 0.0.0.9008

* Removed the dependency on rlang.

* Replaced deprecated tidyselect syntax and `purrr::cross()` logic.

# dxr 0.0.0.9007

* Enabled input validation for the data entry sheets for panels and evaluations.

# dxr 0.0.0.9006

We're getting there:

* Can round-trip data to excel and back

* Can calculate line data

* Can calculate "2x2" style table

* Can calculate PPA and NPA by analyte and output it to a human readable table

# dxr 0.0.0.9001

* Added tests for many functions

* Replaced deprecated call to `scales::percent()` with a call to `scales::number()`.

* Fixed installation instructions

* Ensured that intermediate calculations used in `proportion_difference()` are performed at full precision.

# dxr 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
