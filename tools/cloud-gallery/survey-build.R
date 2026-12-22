# Assemble a single offline viewer. Pass --draft during the render to include
# only completed sites, with exactly the same IDs and note storage.
gallery = "tools/cloud-gallery"
out = file.path(gallery, "sky-survey")
sites = read.csv(file.path(out, "sites.csv"))
profiles = read.csv(file.path(out, "profiles.csv"))
stopifnot(!anyDuplicated(profiles$id), setequal(sites$id, profiles$id))
stopifnot(
  nrow(sites) == 50,
  !anyDuplicated(sites$id),
  !anyDuplicated(sites[c("lat", "lon")])
)
draft = "--draft" %in% commandArgs(TRUE)
# Albers equal-area coordinates for the locator. A common projection for
# state outlines and markers also keeps offshore sites in the same frame.
states = sf::st_simplify(
  sf::st_transform(spData::us_states, 5070),
  dTolerance = 6500
)
positions = sf::st_coordinates(sf::st_transform(
  sf::st_as_sf(sites, coords = c("lon", "lat"), crs = 4326),
  5070
))
b = sf::st_bbox(states)
x0 = min(positions[, 1], b[1]) - 130000
y0 = max(positions[, 2], b[4]) + 100000
w = ceiling((max(positions[, 1], b[3]) - x0 + 135000) / 5000)
h = ceiling((y0 - min(positions[, 2], b[2]) + 135000) / 5000)
paths = vapply(
  sf::st_cast(sf::st_geometry(states), "MULTIPOLYGON"),
  function(state) {
    xy = sf::st_coordinates(state)
    pieces = split(
      seq_len(nrow(xy)),
      interaction(xy[, "L1"], xy[, "L2"], drop = TRUE)
    )
    paste(
      vapply(
        pieces,
        function(p) {
          paste0(
            "M",
            paste(
              round((xy[p, 1] - x0) / 5000),
              round((y0 - xy[p, 2]) / 5000),
              sep = ",",
              collapse = "L"
            ),
            "Z"
          )
        },
        character(1)
      ),
      collapse = ""
    )
  },
  character(1)
)
records = list()
for (i in seq_len(nrow(sites))) {
  s = sites[i, ]
  report = file.path(out, "reports", paste0(s$id, ".json"))
  if (draft && !file.exists(report)) {
    next
  }
  r = jsonlite::read_json(report)
  profile = profiles[profiles$id == s$id, ]
  # Display-only distinction for the tiny positive values in the GRIB
  # fields. Keep the actual API status in the source table and CSV.
  r$peak = profile$peak_g_kg
  r$crop_peak = profile$crop_peak_g_kg
  r$signal = if (r$peak < 1e-6) "trace" else "present"
  stopifnot(
    profile$cycle == r$cycle,
    is.finite(r$peak),
    is.finite(r$crop_peak),
    identical(r$site$id, s$id),
    r$site$region == s$region,
    r$site$datetime == s$datetime,
    abs(r$site$lat - s$lat) < 1e-5,
    abs(r$site$lon - s$lon) < 1e-5,
    r$site$width_km == s$width_km,
    r$site$bearing == s$bearing,
    r$site$pitch == s$pitch,
    r$site$fov == s$fov,
    draft || identical(r$sky_haze, FALSE),
    r$model %in% c("used", "clear"),
    r$inputs$hrrr_records > 0,
    is.finite(r$cloud_fraction),
    r$cloud_fraction >= 0,
    r$cloud_fraction <= 1
  )
  r$xy = round(c(positions[i, 1] - x0, y0 - positions[i, 2]) / 5000, 2)
  r$images = list()
  for (key in c("sky", "orbit", "red", "mask", "hrrr")) {
    path = file.path(out, "images", paste0(s$id, "-", key, ".png"))
    img = png::readPNG(path)
    expected = if (key == "sky") c(198, 352) else c(180, 240)
    stopifnot(all(dim(img)[1:2] == expected), all(is.finite(img)))
    if (key %in% c("sky", "orbit")) {
      stopifnot(diff(range(img[,, 1:3])) > .01)
    }
    r$images[[key]] = paste0(
      "data:image/png;base64,",
      base64enc::base64encode(path)
    )
  }
  if (s$id == "G33") {
    context_file = file.path(out, "reports", "G33-context.json")
    if (!draft || file.exists(context_file)) {
      context = jsonlite::read_json(context_file)
      stopifnot(
        context$scan == r$scan,
        context$cycle == r$cycle,
        context$site$width_km == r$site$width_km * 2,
        context$display_km == r$display_km,
        context$site$bearing == s$bearing,
        context$site$pitch == s$pitch,
        context$site$lat == r$site$lat,
        context$site$lon == r$site$lon
      )
      for (key in c("sky", "orbit", "red", "mask", "hrrr")) {
        path = file.path(out, "images", paste0("G33-context-", key, ".png"))
        if (key %in% c("sky", "orbit")) {
          stopifnot(all(
            dim(png::readPNG(path))[1:2] ==
              if (key == "sky") c(198, 352) else c(180, 240)
          ))
          context$images[[key]] = paste0(
            "data:image/png;base64,",
            base64enc::base64encode(path)
          )
        } else {
          # Both scenes show the same observed pixels in the central crop.
          stopifnot(identical(
            png::readPNG(path),
            png::readPNG(file.path(out, "images", paste0("G33-", key, ".png")))
          ))
        }
      }
      r$context = context
    }
  }
  records[[length(records) + 1]] = r
}
stopifnot(length(records) > 0, draft || length(records) == 50)
payload = jsonlite::toJSON(
  list(states = paths, width = w, height = h, rows = records),
  auto_unbox = TRUE,
  digits = 12,
  null = "null",
  na = "null"
)
template = readLines(file.path(gallery, "survey-viewer.html"))
idx = which(template == "/* SURVEY */")
stopifnot(length(idx) == 1L, !grepl("</script", payload, fixed = TRUE))
template[idx] = paste0("const survey = ", payload, ";")
tmp = tempfile(tmpdir = out, fileext = ".html")
writeLines(template, tmp, useBytes = TRUE)
stopifnot(file.rename(tmp, file.path(out, "index.html")))
# A small machine-readable index is useful for cross-scene validation.
summary = do.call(
  rbind,
  lapply(records, function(r) {
    data.frame(
      as.data.frame(r$site),
      scan = r$scan,
      scan_offset_s = as.numeric(difftime(
        as.POSIXct(r$scan, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        as.POSIXct(r$site$datetime, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        units = "secs"
      )),
      cycle = r$cycle,
      platform = r$satellite,
      sector = r$product,
      surface = r$surface,
      sun = r$sun,
      model = r$model,
      model_signal = r$signal,
      peak_g_kg = r$peak,
      crop_peak_g_kg = r$crop_peak,
      volume = r$volume,
      cover = r$cloud_fraction,
      red = r$red_guidance,
      red_reference_only = r$red_guidance == 0,
      valid_mask = r$valid_fraction,
      overcast = r$overcast,
      depth = r$depth,
      estimated = r$estimated,
      sky_gain = r$sky_gain,
      orbit_gain = r$orbit_gain,
      elevation_m = r$ground_m,
      sun_azimuth = r$sun_azimuth,
      samples = r$samples,
      lookup_s = r$seconds$lookup,
      sky_s = r$seconds$sky,
      orbit_s = r$seconds$orbit,
      total_s = r$seconds$total
    )
  })
)
write.csv(summary, file.path(out, "results.csv"), row.names = FALSE)
message(
  nrow(summary),
  " sites · ",
  length(unique(summary$scan)),
  " scan times · ",
  sum(summary$model_signal == "present"),
  " above trace HRRR condensate · ",
  sum(!summary$volume),
  " clear volumes"
)

# Compact visual index in the same reading order as the default gallery.
if (!draft) {
  tile_w = 300
  tile_h = 195
  grDevices::jpeg(
    file.path(out, "skies.jpg"),
    width = tile_w * 5 + 16,
    height = tile_h * 10 + 68,
    quality = 92,
    bg = "#f6f6f0"
  )
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    xscale = c(0, tile_w * 5 + 16),
    yscale = c(0, tile_h * 10 + 68),
    default.units = "native"
  ))
  grid::grid.text(
    "Fifty skies    /    Ground views from GOES and HRRR",
    x = 16,
    y = tile_h * 10 + 68 - 30,
    default.units = "native",
    just = "left",
    gp = grid::gpar(fontsize = 24, fontface = "bold", col = "#153438")
  )
  for (i in seq_len(nrow(sites))) {
    s = sites[i, ]
    x = 16 + ((i - 1) %% 5) * tile_w
    y = tile_h * 10 + 68 - 57 - ((i - 1) %/% 5) * tile_h
    sky = png::readPNG(file.path(out, "images", paste0(s$id, "-sky.png")))
    grid::grid.raster(
      sky,
      x = x,
      y = y,
      width = 284,
      height = 160,
      just = c("left", "top"),
      default.units = "native"
    )
    grid::grid.text(
      paste0(s$id, "   ", s$region),
      x = x,
      y = y - 174,
      just = "left",
      default.units = "native",
      gp = grid::gpar(fontsize = 14, fontface = "bold", col = "#173a3d")
    )
  }
  grid::popViewport()
  invisible(grDevices::dev.off())
}
