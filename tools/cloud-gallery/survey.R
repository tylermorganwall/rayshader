# From the repository root: Rscript tools/cloud-gallery/survey.R
# Resume an interrupted run by calling the same command again.
stopifnot(file.exists("R/render_clouds.R"))
gallery = "tools/cloud-gallery"
Sys.setenv(RGL_USE_NULL = "true", PROJ_NETWORK = "OFF")
args = commandArgs(TRUE)
redo_context = "--redo" %in% args && (length(args) == 1L || "G33" %in% args)
steps = list(
  c("survey-sites.R"),
  c("validation-terrain.R", "--survey"),
  c("survey-render.R", args),
  c("validation-terrain.R", "--survey", "--context", "G33"),
  c(
    "survey-render.R",
    "--context",
    "G33",
    if (redo_context) "--redo"
  ),
  c("survey-profiles.R"),
  c("survey-build.R")
)
for (step in steps) {
  message("Running ", step[1])
  status = system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(gallery, step[1]), shQuote(step[-1]))
  )
  if (status != 0) {
    stop(step[1], " failed. Check the messages above and rerun to resume.")
  }
}
message("Open ", normalizePath(file.path(gallery, "sky-survey", "index.html")))
