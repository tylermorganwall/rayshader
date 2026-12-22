# Rscript tools/cloud-gallery/validation-terrain.R [scene IDs]
# Cache a metric terrain raster and a corresponding Natural Earth land mask.
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery = dirname(normalizePath(script))
survey = "--survey" %in% commandArgs(TRUE)
context = survey && "--context" %in% commandArgs(TRUE)
if (survey) {
  cases = read.csv(file.path(gallery, "sky-survey", "sites.csv"))
  options(timeout = 240)
  projNetwork(FALSE)
} else {
  cases = read.csv(file.path(gallery, "datetime-validation", "scenes.csv"))
  cases = rbind(
    cases,
    read.csv(file.path(gallery, "datetime-validation", "review-views.csv"))
  )
}
cache = Sys.getenv(
  "CLOUD_VALIDATION_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "dated-cloud-validation")
)
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
coast = file.path(cache, "ne_10m_land.zip")
if (!file.exists(coast)) {
  download.file(
    "https://naturalearth.s3.amazonaws.com/10m_physical/ne_10m_land.zip",
    coast,
    mode = "wb"
  )
}
land = vect(paste0("/vsizip/", coast))
if (survey) {
  lakes = file.path(cache, "ne_10m_lakes.zip")
  if (!file.exists(lakes)) {
    download.file(
      "https://naturalearth.s3.amazonaws.com/10m_physical/ne_10m_lakes.zip",
      lakes,
      mode = "wb"
    )
  }
  lakes = vect(paste0("/vsizip/", lakes))
}
ids = setdiff(commandArgs(TRUE), c("--survey", "--context"))
if (length(ids)) {
  cases = cases[cases$id %in% ids, ]
}
for (i in seq_len(nrow(cases))) {
  s = cases[i, ]
  if (context) {
    s$id = paste0(s$id, "-context")
    s$width_km = 2 * s$width_km
  }
  dest = file.path(cache, paste0(s$id, "-terrain.tif"))
  if (file.exists(dest)) {
    next
  }
  crs0 = sprintf(
    "+proj=aeqd +lon_0=%f +lat_0=%f +datum=WGS84 +units=m",
    s$lon,
    s$lat
  )
  # Buffer the map for the slant satellite view. The visible frame always
  # retains the requested map width, including when the cloud layer is clear.
  pad = 12000 + 16000 * tan(abs(s$lat) * pi / 180)
  # In a ground view the map itself surrounds the observer. An odd grid
  # anchors the camera exactly to the elevation sample at its centre.
  if (survey) {
    pad = 0
  }
  span = s$width_km * 1000 * c(1, .75) + 2 * pad
  frame = rast(
    ext(-span[1] / 2, span[1] / 2, -span[2] / 2, span[2] / 2),
    ncols = if (context) {
      385
    } else if (survey) {
      193
    } else {
      256
    },
    nrows = if (context) {
      289
    } else if (survey) {
      145
    } else {
      round(256 * span[2] / span[1])
    },
    crs = crs0
  )
  box = crop(land, ext(s$lon - 11, s$lon + 11, s$lat - 6, s$lat + 6))
  mask = if (nrow(box)) {
    rasterize(project(box, crs0), frame, field = 1, background = 0)
  } else {
    setValues(frame, 0)
  }
  if (survey && nrow(box)) {
    water = crop(lakes, ext(s$lon - 3, s$lon + 3, s$lat - 3, s$lat + 3))
    if (nrow(water)) {
      inland = rasterize(project(water, crs0), frame, field = 1, background = 0)
      mask = ifel(inland == 1, 2, mask)
    }
  }
  dem = setValues(frame, 0)
  if (any(values(mask) > 0)) {
    # Terrarium is web Mercator with RGB encoding in metres. Mosaic the
    # original tile grid before reprojecting to avoid seams at tile boundaries.
    globe = 20037508.342789244
    z = max(
      1L,
      min(
        12L,
        round(log2(2 * globe * cospi(s$lat / 180) / (256 * res(frame)[1])))
      )
    )
    tw = 2 * globe / 2^z
    b = ext(project(as.polygons(ext(frame), crs = crs0), "EPSG:3857"))
    xs = floor((c(xmin(b), xmax(b)) + globe) / tw)
    ys = floor((globe - c(ymax(b), ymin(b))) / tw)
    pieces = list()
    for (x in xs[1]:xs[2]) {
      for (y in ys[1]:ys[2]) {
        path = file.path(cache, "terrarium", z, x, paste0(y, ".png"))
        if (!file.exists(path)) {
          dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
          url = sprintf(
            "https://s3.amazonaws.com/elevation-tiles-prod/terrarium/%d/%d/%d.png",
            z,
            x,
            y
          )
          tmp = tempfile(tmpdir = dirname(path))
          download.file(url, tmp, quiet = TRUE, mode = "wb")
          stopifnot(file.rename(tmp, path))
        }
        rgb = png::readPNG(path)
        h = rgb[,, 1] *
          255 *
          256 +
          rgb[,, 2] * 255 +
          rgb[,, 3] * 255 / 256 -
          32768
        tile = rast(
          ext(-globe + c(x, x + 1) * tw, globe - c(y + 1, y) * tw),
          ncols = 256,
          nrows = 256,
          crs = "EPSG:3857"
        )
        pieces[[length(pieces) + 1L]] = setValues(tile, as.vector(t(h)))
      }
    }
    mosaic = if (length(pieces) == 1) {
      pieces[[1]]
    } else {
      do.call(terra::merge, pieces)
    }
    dem = project(mosaic, frame, method = "bilinear")
    dem = ifel(mask > 0, clamp(dem, lower = 0), 0)
    if (survey) mask = ifel(mask == 1, 1, 0)
  }
  stopifnot(all(is.finite(values(dem))))
  result = c(dem, mask)
  names(result) = c("elevation", "land")
  writeRaster(result, dest, overwrite = TRUE)
  message(s$id, " terrain ready")
}
