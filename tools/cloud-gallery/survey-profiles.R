# Independently measure the HRRR signal across the whole map and within
# the narrower camera crop. Positive trace values can trigger "used".
options(rgl.useNULL = TRUE, timeout = 360)
library(terra)
projNetwork(FALSE)
pkgload::load_all(".", quiet = TRUE)
cache = Sys.getenv(
  "CLOUD_VALIDATION_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "dated-cloud-validation")
)
out = "tools/cloud-gallery/sky-survey"
sites = read.csv(file.path(out, "sites.csv"))
# Group by actual cycle on a completed run. The provisional values allow
# inspection of the archive before the last site is finished.
sites$cycle = vapply(
  seq_len(nrow(sites)),
  function(i) {
    report = file.path(out, "reports", paste0(sites$id[i], ".json"))
    if (file.exists(report)) {
      return(jsonlite::read_json(report)$cycle)
    }
    t = goes_datetime(sites$datetime[i])
    format(round(t, "hours"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  },
  character(1)
)
#' @param site Observer and map information for one scene.
#' @param model Native HRRR grid with a band for each variable and pressure level.
#' @return Projected coordinates of cell centres, local terrain and crop membership.
#' @keywords internal
#' @noRd
survey_profile_cells = function(site, model) {
  dem = rast(file.path(cache, paste0(site$id, "-terrain.tif")))[[1]]
  ground_grid = xyFromCell(dem, seq_len(ncell(dem)))
  xy = project(ground_grid, crs(dem), crs(model))
  ids = unique(cellFromXY(model, xy))
  native = xyFromCell(model, ids[is.finite(ids)])
  pts = project(native, crs(model), crs(dem))
  data.frame(
    id = site$id,
    x = native[, 1],
    y = native[, 2],
    h = extract(dem, pts)[[1]],
    crop = abs(pts[, 1]) < .78 * xmax(dem) & abs(pts[, 2]) < .78 * ymax(dem)
  )
}
#' @param group Sites sharing an analysis time.
#' @return Peak above-ground HRRR cloud water plus ice in g/kg.
#' @keywords internal
#' @noRd
survey_profile_peaks = function(group) {
  cycle = goes_datetime(group$cycle[1])
  grid = list(
    ll = as.matrix(group[c("lon", "lat")]),
    ground = rep(0, nrow(group))
  )
  analysis = cloud_hrrr_analysis(
    cycle,
    grid,
    file.path(cache, "archive", "hrrr")
  )
  model = analysis$weather
  n = nlyr(model) / 3
  stopifnot(analysis$cycle == cycle, n == 37)
  cells = do.call(
    rbind,
    lapply(seq_len(nrow(group)), function(i) {
      survey_profile_cells(group[i, ], model)
    })
  )
  values = as.matrix(extract(model, as.matrix(cells[c("x", "y")])))
  k = seq_len(n)
  q = values[, n + k] + values[, 2 * n + k]
  q[values[, k] < cells$h | !is.finite(cells$h)] = NA_real_
  cells$peak = apply(q, 1, function(p) {
    if (any(is.finite(p))) 1000 * max(p, na.rm = TRUE) else NA_real_
  })
  do.call(
    rbind,
    lapply(split(cells, cells$id), function(site) {
      stopifnot(any(is.finite(site$peak[site$crop])))
      data.frame(
        id = site$id[1],
        cycle = group$cycle[1],
        peak_g_kg = max(site$peak, na.rm = TRUE),
        crop_peak_g_kg = max(site$peak[site$crop], na.rm = TRUE)
      )
    })
  )
}
peaks = do.call(rbind, lapply(split(sites, sites$cycle), survey_profile_peaks))
stopifnot(setequal(peaks$id, sites$id), !anyDuplicated(peaks$id))
write.csv(
  peaks[order(peaks$id), ],
  file.path(out, "profiles.csv"),
  row.names = FALSE
)
