args <- commandArgs(trailingOnly = TRUE)
stopifnot(
  length(args) == 2L,
  identical(as.character(utils::packageVersion("covr")), "4.1.0")
)

coverage <- covr::package_coverage(
  type = "tests",
  quiet = FALSE,
  clean = FALSE,
  install_path = args[[1L]],
  allow_failures = FALSE
)
print(coverage)
percent <- covr::percent_coverage(coverage)
stopifnot(is.finite(percent))

out <- args[[2L]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
badge <- file.path(out, "coverage.svg")
report <- file.path(out, "index.html")
covr::badge(coverage, badge)
covr::report(coverage, report, browse = FALSE)

summary <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary)) {
  cat(
    sprintf("### Rayshader test coverage: %.2f%% (covr 4.1.0)\n\n", percent),
    "Download the **coverage-report** artifact, unzip it, and open `index.html`.\n",
    file = summary, append = TRUE
  )
}
