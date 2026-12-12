# Archive inputs for the matched HRRR texture examples. Keep source geolocation
# and missing observations until each product has been sampled on the render grid.
#' @param url Public asset URL.
#' @param path Local cache destination.
#' @param bytes Expected byte count from the archive.
#' @param sign_hls Default `FALSE`. Request a read-only Planetary Computer asset URL.
#' @return The checked local file path.
#' @keywords internal
fetch_texture_asset = function(url, path, bytes, sign_hls = FALSE) {
  if (file.exists(path) && file.size(path) == bytes) {
    return(path)
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (sign_hls) {
    sign = paste0(
      "https://planetarycomputer.microsoft.com/api/sas/v1/sign?href=",
      utils::URLencode(url, reserved = TRUE)
    )
    url = jsonlite::fromJSON(sign)$href
  }
  tmp = tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp))
  download.file(url, tmp, quiet = TRUE, mode = "wb")
  stopifnot(file.size(tmp) == bytes, file.rename(tmp, path))
  path
}

#' @param scene Scene key in the asset manifest.
#' @param fine Projected horizontal render grid.
#' @param cache Weather cache directory.
#' @param parallax_height Nominal GOES navigation height above sea level in metres.
#' @param gallery Directory containing the source manifest.
#' @param edge_offsets_m Default `numeric()`. Maximum horizontal sampling offsets in metres for GOES footprints. Zero selects interpolation alone.
#' @param include_sentinel Default `!length(edge_offsets_m)`. Include the matched Sentinel footprints and red band. With edge offsets, only Sen2Cor and red are needed.
#' @param cloud_depth_file Default `NULL`. Optional same-scan GOES daytime optical-depth file for a scene-level measurement.
#' @return Aligned satellite footprints, red reference, and Texas daytime optical depth.
#' @keywords internal
sentinel_texture_inputs = function(
  scene,
  fine,
  cache,
  parallax_height,
  gallery,
  edge_offsets_m = numeric(),
  include_sentinel = !length(edge_offsets_m),
  cloud_depth_file = NULL
) {
  assets = read.csv(file.path(gallery, "texture-assets.csv"))
  assets = subset(assets, example == scene)
  if (length(edge_offsets_m)) {
    products = if (include_sentinel) c("goes", "scl", "red") else "goes"
    assets = subset(assets, product %in% products)
    stopifnot(
      setequal(assets$product, products),
      !anyDuplicated(assets$product),
      all(is.finite(edge_offsets_m)),
      all(edge_offsets_m >= 0),
      !anyDuplicated(edge_offsets_m)
    )
  }
  paths = vapply(
    seq_len(nrow(assets)),
    function(i) {
      a = assets[i, ]
      fetch_texture_asset(
        a$url,
        file.path(cache, a$directory, a$filename),
        a$bytes,
        a$product %in% c("red", "fmask")
      )
    },
    character(1)
  )
  names(paths) = assets$product
  goes = sample_goes_footprints(
    paths["goes"],
    fine,
    parallax_height,
    edge_offsets_m
  )
  if (!include_sentinel) {
    return(list(masks = goes$masks))
  }
  scl = rast(paths["scl"])
  window = ext(project(as.polygons(ext(fine), crs = crs(fine)), crs(scl))) + 300
  scl = crop(scl, window)
  # Medium/high probability general cloud. Exclude cirrus from a low-cloud
  # prior. Treat unclassified/invalid pixels as unknown and snow as clear.
  s = ifel(scl >= 2 & scl <= 11 & scl != 7, scl == 8 | scl == 9, NA)
  masks = goes$masks
  if ("fmask" %in% names(paths)) {
    f = read_gallery_hls_cloud_mask(paths["fmask"], window)
    masks$fmask = texture_cloud_fraction(f, fine)
  }
  masks$sen2cor = texture_cloud_fraction(s, fine)
  red = project(crop(rast(paths["red"]), window), fine, method = "average")
  depth = NULL
  if (scene == "summer" && !length(edge_offsets_m)) {
    name = "OR_ABI-L2-CODC-M6_G16_s20241531706153_e20241531708526_c20241531711474.nc"
    path = fetch_texture_asset(
      paste0(
        "https://noaa-goes16.s3.amazonaws.com/ABI-L2-CODC/2024/153/17/",
        name
      ),
      file.path(cache, "summer-mask-comparison", name),
      3500589
    )
    cod = sds(path)
    g = goes$native
    tau = crop(cod["COD"], ext(g))
    quality = crop(cod["DQF"], ext(g))
    stopifnot(compareGeom(g, tau), compareGeom(g, quality))
    retrieval = extract(ifel(quality == 0, tau, NA), goes$sample_xy)[[1]]
    depth = ifelse(goes$masks$goes == 0, 0, retrieval)
  }
  list(
    optical_depth = depth,
    depth_summary = if (!is.null(cloud_depth_file)) {
      summarize_goes_cloud_depth(goes, cloud_depth_file)
    },
    masks = masks,
    reference = as.matrix(red, wide = TRUE)
  )
}

#' @param goes Native mask and render-grid navigation from sample_goes_footprints().
#' @param file Same-scan GOES ABI daytime cloud optical depth NetCDF.
#' @return Count and optical-depth quartiles over unique native cloudy pixels sampled in the scene.
#' @keywords internal
summarize_goes_cloud_depth = function(goes, file) {
  mask = goes$native
  ds = terra::sds(file)
  depth = terra::crop(ds["COD"], terra::ext(mask))
  quality = terra::crop(ds["DQF"], terra::ext(mask))
  stopifnot(terra::compareGeom(mask, depth), terra::compareGeom(mask, quality))
  native_cells = terra::cellFromXY(mask, goes$sample_xy)
  clouds = unique(native_cells[which(goes$masks$goes == 1)])
  tau = terra::values(depth, mat = FALSE)[clouds]
  dqf = terra::values(quality, mat = FALSE)[clouds]
  good = tau[which(dqf == 0 & is.finite(tau) & tau >= 0)]
  q = if (length(good)) {
    quantile(good, c(.25, .5, .75), names = FALSE)
  } else {
    rep(NA_real_, 3)
  }
  data.frame(
    cloudy_native_pixels = length(clouds),
    optical_depth_pixels = length(good),
    optical_depth_p25 = q[1],
    optical_depth_median = q[2],
    optical_depth_p75 = q[3]
  )
}

#' @param path Local GOES-16 ABI clear sky mask NetCDF file.
#' @param fine Projected horizontal render grid in metres.
#' @param parallax_height Cloud navigation height above sea level in metres.
#' @param edge_offsets_m Maximum horizontal displacements in metres. An empty vector selects the native mask alone.
#' @return Native mask and scan coordinates for colocated retrievals, plus rendering footprints on the fine grid.
#' @keywords internal
sample_goes_footprints = function(path, fine, parallax_height, edge_offsets_m) {
  # Warp in local projected metres, then navigate the displaced location at
  # the same cloud height used for the original GOES footprint.
  map_xy = xyFromCell(fine, seq_len(ncell(fine)))
  scan_xy = function(points_m) {
    ll = project(points_m, from = crs(fine), to = "EPSG:4326") * pi / 180
    goes16_scan_navigation(ll)(parallax_height)
  }
  xy = scan_xy(map_xy)
  margin = 6000 + max(c(0, edge_offsets_m))
  g = read_gallery_goes_cloud_mask(
    path,
    ext(
      range(xy[, 1]) + c(-margin, margin),
      range(xy[, 2]) + c(-margin, margin)
    )
  )
  cloudy = extract(g, xy)[[1]]
  masks = list(goes = cloudy)
  if (length(edge_offsets_m)) {
    # Two independent, fixed-seed Perlin fields displace x and y. The broad
    # component bends long edges; the finer component breaks up their outline.
    noise_axis = function(seed) {
      1.65 *
        ambient::gen_perlin(
          map_xy[, 1],
          map_xy[, 2],
          frequency = 1 / 4200,
          seed = seed
        ) +
        .65 *
          ambient::gen_perlin(
            map_xy[, 1],
            map_xy[, 2],
            frequency = 1 / 1100,
            seed = seed + 1L
          )
    }
    direction = cbind(noise_axis(391L), noise_axis(827L))
    direction = direction / pmax(1, sqrt(rowSums(direction^2)))
    # An incomplete interpolation stencil falls back to the native class. Keep
    # the originally missing cells missing, even when an offset reaches valid data.
    layers = c(ifel(is.na(g), 0, g), ifel(is.na(g), 0, 1))
    for (offset in edge_offsets_m) {
      sample_xy = if (offset == 0) xy else scan_xy(map_xy + offset * direction)
      sampled = extract(layers, sample_xy, method = "bilinear")
      score = ifelse(
        is.finite(sampled[[2]]) & sampled[[2]] > 1 - 1e-7,
        sampled[[1]],
        cloudy
      )
      id = paste0("goes-edge-", offset, "m")
      masks[[id]] = balance_goes_edges(score, cloudy)
    }
  }
  list(native = g, sample_xy = xy, masks = masks)
}

#' @param score Interpolated GOES mask sampled with a horizontal offset.
#' @param observed Original categorical mask on the same equal-area-weighted render grid.
#' @return Fractional rendering weights that preserve total cloudy footprint over valid pixels.
#' @keywords internal
balance_goes_edges = function(score, observed) {
  out = as.numeric(observed)
  # Only the transition band and crossed boundaries can exchange cloud area.
  # A constant interior and an unavailable observation keep their original values.
  edge = is.finite(observed) & is.finite(score) & abs(score - observed) > 1e-7
  if (!any(edge)) {
    return(out)
  }
  original_area = sum(observed[edge])
  edge_score = score[edge]
  # Smooth the contour over a 0.16-wide interval in interpolated mask value.
  # Pick its level so the sum of fractional subpixels equals the original area.
  weight = function(level) {
    u = pmin(1, pmax(0, (edge_score - level) / .16 + .5))
    u^2 * (3 - 2 * u)
  }
  level = uniroot(
    function(t) sum(weight(t)) - original_area,
    c(-1, 2),
    tol = 1e-12
  )$root
  out[edge] = weight(level)
  stopifnot(abs(sum(out, na.rm = TRUE) - sum(observed, na.rm = TRUE)) < 1e-5)
  out
}

#' @param mask Cloud flag on the native image grid, with missing values for unknown pixels.
#' @param fine Target render grid.
#' @return Fraction covered by detected cloud in fully observed cells.
#' @keywords internal
texture_cloud_fraction = function(mask, fine) {
  valid = project(ifel(is.na(mask), 0, 1), fine, method = "average")
  fraction = project(mask, fine, method = "average")
  values(ifel(valid >= .999, fraction, NA), mat = FALSE)
}

#' @param scene Landsat, VIIRS, or MODIS scene key.
#' @param fine Projected horizontal render grid.
#' @param cache Weather cache directory.
#' @return Cloud support on the render grid, with unknown pixels retained as missing.
#' @keywords internal
polar_texture_inputs = function(scene, fine, cache) {
  if (scene == "landsat") {
    id = "HLS.L30.T14SNB.2024153T170726.v2.0"
    url = paste0(
      "https://hls2euwest.blob.core.windows.net/hls2/L30/14/S/NB/2024/06/01/",
      id,
      "/",
      id,
      ".Fmask.tif"
    )
    path = fetch_texture_asset(
      url,
      file.path(cache, "landsat-texture", "Fmask.tif"),
      1954423,
      sign_hls = TRUE
    )
    source_grid = rast(path)
    window = ext(project(
      as.polygons(ext(fine), crs = crs(fine)),
      crs(source_grid)
    )) +
      300
    mask = read_gallery_hls_cloud_mask(path, window)
    return(list(masks = list(landsat = texture_cloud_fraction(mask, fine))))
  }
  if (scene == "viirs") {
    name = "JRR-CloudMask_v3r2_j01_s202610011902505_e202610011904151_c202610011931018.nc"
    url = paste0(
      "https://noaa-nesdis-n20-pds.s3.amazonaws.com/VIIRS-JRR-CloudMask/2026/10/01/",
      name
    )
    path = fetch_texture_asset(
      url,
      file.path(cache, "polar-texture", name),
      44547057
    )
    # The swath is indexed by scan and pixel. Warp the categorical data using
    # the granule's own per-pixel longitude/latitude, including its fill values.
    read_swath = function(band) {
      geo = tempfile(fileext = ".tif")
      sf::gdal_utils(
        "warp",
        sprintf('NETCDF:"%s":%s', path, band),
        geo,
        quiet = TRUE,
        options = c(
          "-geoloc",
          "-r",
          "near",
          "-t_srs",
          crs(fine),
          "-te",
          format(
            c(xmin(fine), ymin(fine), xmax(fine), ymax(fine)),
            scientific = FALSE,
            digits = 16,
            trim = TRUE
          ),
          "-ts",
          ncol(fine),
          nrow(fine),
          "-ot",
          "Byte",
          "-dstnodata",
          "255"
        )
      )
      values(rast(geo), mat = FALSE)
    }
    flag = read_swath("CloudMask")
    quality = read_swath("CloudMaskQualFlag")
    flag = ifelse(quality == 0 & flag %in% 0:3, as.numeric(flag >= 2), NA_real_)
    return(list(masks = list(viirs = flag)))
  }
  # Only the unambiguous liquid-water class is positive evidence. GIBS
  # composites clear and fill into transparent pixels, so both stay unknown.
  url = paste0(
    "https://gibs.earthdata.nasa.gov/wms/epsg4326/best/wms.cgi?",
    "SERVICE=WMS&REQUEST=GetMap&VERSION=1.1.1&LAYERS=MODIS_Terra_Cloud_Phase_Optical_Properties",
    "&STYLES=&SRS=EPSG:4326&BBOX=-95.7,30.1,-94.2,31.6&WIDTH=200&HEIGHT=200",
    "&FORMAT=image/png&TRANSPARENT=TRUE&TIME=2024-06-01"
  )
  path = fetch_texture_asset(
    url,
    file.path(cache, "polar-texture", "modis-phase.png"),
    2584
  )
  p = round(255 * png::readPNG(path))
  liquid = p[,, 1] == 0 & p[,, 2] == 0 & p[,, 3] == 100 & p[,, 4] == 255
  ice = p[,, 1] == 188 & p[,, 2] == 210 & p[,, 3] == 254 & p[,, 4] == 255
  m = rast(
    nrow = 200,
    ncol = 200,
    ext = ext(-95.7, -94.2, 30.1, 31.6),
    crs = "EPSG:4326"
  )
  values(m) = as.vector(t(ifelse(liquid, 1, ifelse(ice, 0, NA_real_))))
  list(
    masks = list(modis = values(project(m, fine, method = "near"), mat = FALSE))
  )
}
