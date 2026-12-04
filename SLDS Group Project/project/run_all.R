# run_all.R
# Rebuilds everything from data_raw/ in order. Each notebook renders to an
# HTML file next to it in analysis/.
#
#   source("run_all.R")
#
# The final test (04) is skipped unless RUN_TEST is TRUE. It has already been
# run; a rerun needs a reason, which is written to data_processed/test_run_log.txt.

library(here)

RUN_TEST     <- TRUE
RERUN_REASON <- "Fixing inconsistent fire-feature set across CV and test, and cleaning up code retest."
REFRESH_SENS <- TRUE    # recompute the sensitivity variants instead of reusing the cache

render <- function(file, params = list()) {
  message("\n== ", file)
  rmarkdown::render(here("analysis", file), params = params,
                    envir = new.env(), quiet = TRUE)
}

render("01_build_data.Rmd")
render("02_eda.Rmd")
render("03_cross_validation.Rmd")
render("04_final_test.Rmd", params = list(run_test = RUN_TEST, rerun_reason = RERUN_REASON))
render("05_diagnostics.Rmd")
render("06_sensitivity.Rmd", params = list(refresh = REFRESH_SENS))
