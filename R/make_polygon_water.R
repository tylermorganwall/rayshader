#' @param heightmap Terrain height matrix in elevation units.
#' @param water_input Water level, matrix, spatial raster, or polygon footprints.
#' @param zscale Elevation units per scene unit.
#' @param heightmap_extent Scene extent, or `NULL` for nonspatial inputs.
#' @param heightmap_crs Scene CRS, or `NULL` for nonspatial inputs.
#' @param water_elevation Default `NULL`. Supplied polygon elevations.
#' @param water_surface_tolerance Default `NULL`. Coincidence tolerance in elevation units; `NULL` uses scene precision.
#' @param water_color Default `"lightblue"`. Water color.
#' @param water_alpha Default `0.5`. Water opacity.
#' @param parallel Default `TRUE`. Build large polygon batches with native threads.
#' @param include_shoreline Include the terrain intersection for a scalar water level.
#' @return Water triangle components and top boundary segments, invisibly.
#' @keywords internal
#' @noRd
make_polygon_water = function(
  heightmap,
  water_input,
  zscale,
  heightmap_extent,
  heightmap_crs,
  water_elevation = NULL,
  water_surface_tolerance = NULL,
  water_color = "lightblue",
  water_alpha = 0.5,
  parallel = TRUE,
  include_shoreline = FALSE
) {
  parallel = resolve_render_logical(parallel, "parallel")
  if (
    !requireNamespace("sf", quietly = TRUE) ||
      !requireNamespace("terra", quietly = TRUE)
  ) {
    stop('Polygon water requires the sf and terra packages.', call. = FALSE)
  }
  if (
    !is.null(water_surface_tolerance) &&
      (!is.numeric(water_surface_tolerance) ||
        length(water_surface_tolerance) != 1L ||
        !is.finite(water_surface_tolerance) ||
        water_surface_tolerance < 0)
  ) {
    stop(
      '`water_surface_tolerance` must be NULL or one nonnegative finite number.',
      call. = FALSE
    )
  }
  footprints = polygon_water_footprints(
    water_input,
    heightmap,
    heightmap_extent,
    heightmap_crs,
    water_elevation
  )
  empty = list(vertices = list(), lines = matrix(numeric(), ncol = 3L))
  if (!length(footprints$geometry)) {
    return(invisible(empty))
  }
  terrain = index_polygon_water_terrain(heightmap, zscale)
  if (!nrow(terrain$a)) {
    return(invisible(empty))
  }
  # Single-precision rgl coordinates require clearance proportional to scene
  # size. Keep the sensitivity distinct from the minimum safe rendered gap.
  clearance = max(1e-4 / zscale, 16 * 2^-23 * terrain$magnitude)
  footprints$draw_geometry = polygon_water_base_clearance(footprints$geometry)
  tolerance = if (is.null(water_surface_tolerance)) {
    clearance
  } else {
    water_surface_tolerance / zscale
  }
  results = build_polygon_water_parts(
    footprints,
    terrain,
    zscale,
    tolerance,
    clearance,
    parallel
  )
  vertices = lines = list()
  shoreline_levels = numeric()
  add_terrain_outline = include_shoreline &&
    is.numeric(water_input) &&
    length(water_input) == 1L &&
    !is.matrix(water_input)
  # Workers never touch rgl. Replay diagnostics and insert geometry in input
  # order, regardless of which worker finished each polygon first.
  for (record in results) {
    for (condition in record$warnings) {
      warning(condition)
    }
    result = record$mesh
    if (!is.null(result)) {
      vertices[[length(vertices) + 1L]] = curve_scene_primitives(
        result$vertices
      )
      lines[[length(lines) + 1L]] = curve_scene_primitives(result$lines, 2L)
      if (add_terrain_outline && nrow(result$lines)) {
        shoreline_levels = c(shoreline_levels, result$lines[1L, 2L])
      }
    }
  }
  if (!length(vertices)) {
    return(invisible(empty))
  }
  # Disconnected solids can share one triangle object: concatenating complete
  # triangles preserves their caps, holes, levels and winding without joining
  # them. Upload the entire water batch once instead of one object per polygon.
  # Preserve per-component recycling when callers provide material vectors.
  if (length(water_color) > 1L) {
    water_color = unlist(
      lapply(vertices, function(v) {
        rep(water_color, length.out = nrow(v))
      }),
      use.names = FALSE
    )
  }
  if (length(water_alpha) > 1L) {
    water_alpha = unlist(
      lapply(vertices, function(v) {
        rep(water_alpha, length.out = nrow(v))
      }),
      use.names = FALSE
    )
  }
  rgl::triangles3d(
    do.call(rbind, vertices),
    color = water_color,
    alpha = water_alpha,
    lit = FALSE,
    front = 'filled',
    back = 'filled',
    texture = NULL,
    tag = 'water'
  )
  lines = do.call(rbind, lines)
  # A scalar specifies a water plane across the scene. Its polygon rim is the
  # scene boundary, while the shoreline is where the terrain meets the plane.
  for (level in unique(shoreline_levels)) {
    shoreline = polygon_water_terrain_shoreline(terrain, level)
    lines = rbind(lines, curve_scene_primitives(shoreline, 2L))
  }
  invisible(list(vertices = vertices, lines = lines))
}

# Intersect the actual indexed terrain triangles with a horizontal water plane.
# Keep only triangles that have both wet and dry vertices. Use linear edge
# interpolation so the outline agrees with either terrain triangulation.
polygon_water_terrain_shoreline = function(terrain, level) {
  vertices = list(terrain$a, terrain$b, terrain$c)
  wet = lapply(vertices, function(v) v[, 2L] < level)
  intersect_edge = function(i, j) {
    rows = which(wet[[i]] != wet[[j]])
    a = vertices[[i]][rows, , drop = FALSE]
    b = vertices[[j]][rows, , drop = FALSE]
    t = (level - a[, 2L]) / (b[, 2L] - a[, 2L])
    hit = a + (b - a) * t
    hit[, 2L] = rep(level, nrow(hit))
    cbind(rows, hit)
  }
  hits = rbind(
    intersect_edge(1L, 2L),
    intersect_edge(2L, 3L),
    intersect_edge(3L, 1L)
  )
  if (!nrow(hits)) {
    return(matrix(numeric(), ncol = 3L))
  }
  # Each crossing face contributes exactly two vertices. Skip a tangency
  # where both edges meet at the same point.
  hits = hits[order(hits[, 1L]), -1L, drop = FALSE]
  start = seq.int(1L, nrow(hits), by = 2L)
  end = start + 1L
  keep = rowSums(hits[start, , drop = FALSE] != hits[end, , drop = FALSE]) > 0L
  hits[as.vector(rbind(start[keep], end[keep])), , drop = FALSE]
}

#' @param water_input Water levels or footprints.
#' @param heightmap Terrain height matrix.
#' @param extent Scene extent.
#' @param crs Scene CRS.
#' @param water_elevation Explicit polygon elevations, or `NULL` to infer them.
#' @return Polygon parts in scene XZ coordinates and their elevation-unit levels.
#' @keywords internal
#' @noRd
polygon_water_footprints = function(
  water_input,
  heightmap,
  extent,
  crs,
  water_elevation
) {
  spatial = is_sf_water_input(water_input) ||
    is_spatial_heightmap_input(water_input)
  if (is_sf_water_input(water_input)) {
    geometry = sf::st_geometry(water_input)
    levels = water_sf_elevations(water_input, water_elevation, length(geometry))
    if (is.null(levels)) levels = rep(NA_real_, length(geometry))
  } else {
    if (spatial) {
      raster = coerce_spatial_waterheight_raster(water_input)
    } else {
      values = normalize_waterheight_matrix(
        water_input,
        nrow(heightmap),
        ncol(heightmap),
        zscale = 1
      )
      raster = terra::rast(
        nrows = ncol(heightmap),
        ncols = nrow(heightmap),
        xmin = -nrow(heightmap) / 2,
        xmax = nrow(heightmap) / 2,
        ymin = -ncol(heightmap) / 2,
        ymax = ncol(heightmap) / 2,
        crs = ''
      )
      terra::values(raster) = as.numeric(values)
    }
    # Polygonize equal-elevation cells in their native grid. In particular,
    # fine input raster footprints need not be enlarged to coarse DEM cells.
    polygons = sf::st_as_sf(terra::as.polygons(
      raster,
      aggregate = TRUE,
      round = FALSE,
      na.rm = TRUE
    ))
    levels = sf::st_drop_geometry(polygons)[[1L]]
    geometry = sf::st_geometry(polygons)
  }
  keep = !sf::st_is_empty(geometry) &
    vapply(
      geometry,
      function(p) length(water_sf_polygon_parts(p)) > 0L,
      logical(1)
    )
  geometry = geometry[keep]
  levels = levels[keep]
  if (!length(geometry)) {
    return(list(geometry = sf::st_sfc(), levels = numeric()))
  }
  if (spatial) {
    if (
      is.null(extent) ||
        is.null(crs) ||
        is.na(sf::st_crs(crs)) ||
        is.na(sf::st_crs(geometry))
    ) {
      stop(
        'Polygon water requires a scene extent and known source and scene CRSs.',
        call. = FALSE
      )
    }
    geometry = sf::st_transform(sf::st_make_valid(sf::st_zm(geometry)), crs)
  }
  geometry = sf::st_make_valid(geometry)
  parts = list()
  part_levels = numeric()
  for (i in seq_along(geometry)) {
    for (part in water_sf_polygon_parts(geometry[[i]])) {
      rings = lapply(part, function(ring) {
        if (spatial) {
          # Scene extents span the first and last terrain vertices, matching
          # transform_into_heightmap_coords(), including spatial ggplot panels.
          bounds = get_extent(extent)
          x = (ring[, 1] - bounds['xmin']) /
            (bounds['xmax'] - bounds['xmin']) *
            (nrow(heightmap) - 1) -
            (nrow(heightmap) - 1) / 2
          z = (bounds['ymax'] - ring[, 2]) /
            (bounds['ymax'] - bounds['ymin']) *
            (ncol(heightmap) - 1) -
            (ncol(heightmap) - 1) / 2
          xyz = apply_geographic_aspect_to_vertices(cbind(x, 0, z))
        } else {
          xyz = apply_geographic_aspect_to_vertices(cbind(
            ring[, 1],
            0,
            -ring[, 2]
          ))
        }
        xyz[, c(1, 3), drop = FALSE]
      })
      parts[[length(parts) + 1L]] = sf::st_polygon(rings)
      part_levels = c(part_levels, levels[i])
    }
  }
  list(geometry = sf::st_sfc(parts), levels = part_levels)
}

#' @param heightmap Terrain height matrix, used if no rendered surface exists.
#' @param zscale Elevation units per scene unit.
#' @return Triangle vertices and a coarse spatial bin index in scene coordinates.
#' @keywords internal
#' @noRd
index_polygon_water_terrain = function(heightmap, zscale) {
  objects = rgl::ids3d(tags = TRUE)
  ids = objects$id[grepl('^surface(_tris)?-', objects$tag)]
  if (length(ids)) {
    # Read the actual indexed surface, including adaptive triangulation and
    # road grading. Never infer its diagonal or elevations from a second mesh.
    chunks = lapply(ids, function(id) {
      v = rgl::rgl.attrib(id, 'vertices')
      # Shoreline clipping and water levels use the physical elevation datum.
      v[, 2] = v[, 2] + scene_curvature_drop(v[, 1], v[, 3])
      indices = as.integer(rgl::rgl.attrib(id, 'indices'))
      if (length(indices)) {
        v = v[indices, , drop = FALSE]
      }
      v
    })
    v = do.call(rbind, chunks)
  } else {
    surface = generate_surface(heightmap, zscale)
    v = surface$verts[as.integer(surface$inds), , drop = FALSE]
  }
  if (!nrow(v)) {
    return(list(a = matrix(numeric(), ncol = 3)))
  }
  a = v[seq(1L, nrow(v), 3L), , drop = FALSE]
  b = v[seq(2L, nrow(v), 3L), , drop = FALSE]
  c = v[seq(3L, nrow(v), 3L), , drop = FALSE]
  determinant = (b[, 1] - a[, 1]) *
    (c[, 3] - a[, 3]) -
    (b[, 3] - a[, 3]) * (c[, 1] - a[, 1])
  keep = is.finite(rowSums(a + b + c)) &
    is.finite(determinant) &
    determinant != 0
  a = a[keep, , drop = FALSE]
  b = b[keep, , drop = FALSE]
  c = c[keep, , drop = FALSE]
  if (!nrow(a)) {
    return(list(a = a))
  }
  xmin = pmin(a[, 1], b[, 1], c[, 1])
  xmax = pmax(a[, 1], b[, 1], c[, 1])
  zmin = pmin(a[, 3], b[, 3], c[, 3])
  zmax = pmax(a[, 3], b[, 3], c[, 3])
  origin = c(min(xmin), min(zmin))
  bins = max(1L, min(64L, ceiling(sqrt(nrow(a) / 128))))
  step = pmax(c(max(xmax), max(zmax)) - origin, .Machine$double.eps) / bins
  x0 = pmin(bins - 1L, floor((xmin - origin[1]) / step[1]))
  x1 = pmin(bins - 1L, floor((xmax - origin[1]) / step[1]))
  z0 = pmin(bins - 1L, floor((zmin - origin[2]) / step[2]))
  z1 = pmin(bins - 1L, floor((zmax - origin[2]) / step[2]))
  nx = x1 - x0 + 1L
  counts = nx * (z1 - z0 + 1L)
  face = rep(seq_len(nrow(a)), counts)
  offset = sequence(counts) - 1L
  bin = x0[face] + offset %% nx[face] + bins * (z0[face] + offset %/% nx[face])
  list(
    a = a,
    b = b,
    c = c,
    xmin = xmin,
    xmax = xmax,
    zmin = zmin,
    zmax = zmax,
    origin = origin,
    step = step,
    bins = bins,
    faces = split(face, bin),
    magnitude = max(1, abs(v), na.rm = TRUE)
  )
}


#' @param geometry Water polygons in scene XZ coordinates.
#' @return An optional list of WKB drawing footprints for polygons meeting a base wall.
#' @keywords internal
#' @noRd
polygon_water_base_clearance = function(geometry) {
  objects = rgl::ids3d(tags = TRUE)
  ids = objects$id[objects$tag %in% c("base", "base_soil1", "base_soil2")]
  if (!length(ids)) {
    return(NULL)
  }

  # Each vertical base triangle projects to a segment with two coincident
  # corners. This also finds diagonal walls and walls around missing terrain.
  segments = lapply(ids, function(id) {
    v = rgl::rgl.attrib(id, "vertices")[, c(1, 3), drop = FALSE]
    indices = as.integer(rgl::rgl.attrib(id, "indices"))
    if (length(indices)) {
      v = v[indices, , drop = FALSE]
    }
    first = seq_len(nrow(v) %/% 3L) * 3L - 2L
    a = v[first, , drop = FALSE]
    b = v[first + 1L, , drop = FALSE]
    c = v[first + 2L, , drop = FALSE]
    ab = rowSums(a != b) == 0L
    bc = rowSums(b != c) == 0L
    ca = rowSums(c != a) == 0L
    rbind(
      cbind(a, c)[ab & !ca, , drop = FALSE],
      cbind(b, a)[bc & !ab, , drop = FALSE],
      cbind(c, b)[ca & !bc, , drop = FALSE]
    )
  })
  segments = do.call(rbind, segments)
  if (!nrow(segments)) {
    return(NULL)
  }
  walls = sf::st_sfc(sf::st_multilinestring(lapply(
    seq_len(nrow(segments)),
    function(i) {
      matrix(segments[i, ], 2L, 2L, byrow = TRUE)
    }
  )))
  # Use horizontal scene units so vertical exaggeration cannot widen the gap.
  # Test against the strip as an input edge just inside a wall can round onto
  # that wall when rgl stores its coordinates as floats.
  distance = 32 * 2^-23 * max(1, abs(segments))
  walls = sf::st_line_merge(sf::st_cast(sf::st_union(walls), "MULTILINESTRING"))
  strip = sf::st_buffer(walls, distance, nQuadSegs = 1L, joinStyle = "MITRE")
  affected = which(lengths(sf::st_intersects(geometry, strip)) > 0L)
  if (!length(affected)) {
    return(NULL)
  }
  # Cap the inset for narrow features. Area divided by perimeter gives a
  # length scale even for a long, thin polygon rotated away from the axes.
  parts = geometry[affected]
  local_distance = pmin(
    distance,
    0.01 *
      as.numeric(sf::st_area(parts)) /
      as.numeric(sf::st_length(sf::st_boundary(parts)))
  )
  draw = vector("list", length(geometry))
  for (j in seq_along(affected)) {
    local_strip = strip
    if (local_distance[j] < distance) {
      local_strip = sf::st_buffer(
        walls,
        local_distance[j],
        nQuadSegs = 1L,
        joinStyle = "MITRE"
      )
    }
    draw[[affected[j]]] = sf::st_as_binary(sf::st_difference(
      parts[[j]],
      local_strip[[1]]
    ))
  }
  draw
}

#' @param footprints Polygon geometries and corresponding elevation-unit levels.
#' @param terrain Read-only indexed terrain snapshot in scene coordinates.
#' @param zscale Elevation units per scene unit.
#' @param tolerance Near-coincidence tolerance in scene units.
#' @param clearance Minimum cap-to-terrain clearance in scene units.
#' @param parallel Whether to use native threads for large batches.
#' @return Ordered records containing each polygon mesh and its warning conditions.
#' @keywords internal
#' @noRd
build_polygon_water_parts = function(
  footprints,
  terrain,
  zscale,
  tolerance,
  clearance,
  parallel
) {
  count = length(footprints$geometry)
  if (!count) {
    return(list())
  }
  cores = getOption("cores", parallel::detectCores(logical = FALSE))
  if (
    !is.numeric(cores) || length(cores) != 1L || !is.finite(cores) || cores < 1
  ) {
    cores = 1L
  }
  # Retain the existing conservative batch threshold. Threads share terrain,
  # but each still allocates scratch storage and owns a GEOS context.
  workers = if (parallel && count >= 4096L) {
    min(floor(cores), floor(count / 1024L))
  } else {
    1L
  }
  records = build_polygon_water_meshes_cpp(
    footprints,
    terrain,
    zscale,
    tolerance,
    clearance,
    as.integer(workers)
  )
  # Workers return native error strings only. Construct warning conditions on
  # the main thread and replay them in input order, independent of scheduling.
  lapply(seq_along(records), function(i) {
    record = records[[i]]
    if (nzchar(record$error)) {
      # GEOS versions differ in overlay roundoff. Retry rejected boundaries
      # through the established sf/rayvertex path before dropping geometry.
      # This rare recovery runs on the main thread, never inside a worker.
      return(build_polygon_water_part(
        i,
        footprints,
        terrain,
        zscale,
        tolerance,
        clearance
      ))
    }
    list(mesh = record$mesh, warnings = list())
  })
}

#' @param i One-based polygon index, used in omission diagnostics.
#' @param footprints Polygon geometries and corresponding elevation-unit levels.
#' @param terrain Read-only indexed terrain snapshot in scene coordinates.
#' @param zscale Elevation units per scene unit.
#' @param tolerance Near-coincidence tolerance in scene units.
#' @param clearance Minimum cap-to-terrain clearance in scene units.
#' @return One mesh (or `NULL`) and warning conditions for ordered main-process replay.
#' @keywords internal
#' @noRd
build_polygon_water_part = function(
  i,
  footprints,
  terrain,
  zscale,
  tolerance,
  clearance
) {
  warnings = list()
  mesh = withCallingHandlers(
    tryCatch(
      {
        support = polygon_water_terrain_support(footprints$geometry[i], terrain)
        if (is.null(support)) {
          return(list(mesh = NULL, warnings = warnings))
        }
        level = footprints$levels[i] / zscale
        if (!is.finite(level)) {
          # Prefer the original exterior shoreline. Intersecting it with terrain
          # triangles samples the actual rendered surface even for tiny pools.
          level = if (length(support$shore)) {
            stats::median(support$shore)
          } else {
            stats::median(support$heights)
          }
        }
        # Only nearly horizontal terrain patches coincident with the top trigger
        # a lift. A shoreline crossing on a slope must not raise an entire lake.
        near = abs(support$min_height - level) <= tolerance &
          abs(support$max_height - level) <= tolerance
        if (any(near)) {
          level = max(level, max(support$max_height[near]) + clearance)
        }
        bottom = min(support$heights)
        if (level <= bottom) {
          return(list(mesh = NULL, warnings = warnings))
        }
        # Keep the hidden cap below the terrain using the same scene-scaled
        # clearance as the native builder. Coincident bottoms cause ray-traced
        # z-fighting even when the water has no absorption.
        bottom = bottom - clearance
        # Union the clipped triangles to retain the input outline and holes, but
        # omit portions outside the scene or over missing terrain. No cell-sized
        # footprint is introduced, and no area fitting changes the water level.
        geometry = sf::st_union(support$geometry)
        draw = footprints$draw_geometry[[i]]
        if (!is.null(draw)) {
          geometry = sf::st_intersection(
            geometry,
            sf::st_as_sfc(list(draw), EWKB = FALSE)
          )
          if (!length(geometry) || sum(sf::st_area(geometry)) == 0) {
            return(list(mesh = NULL, warnings = warnings))
          }
          if (inherits(geometry, "sfc_GEOMETRYCOLLECTION")) {
            geometry = sf::st_combine(sf::st_collection_extract(
              geometry,
              "POLYGON"
            ))
          }
        }
        # Triangle intersections split straight shoreline edges into nearly
        # collinear fragments. Remove only double-roundoff-scale deviations,
        # consistently from caps and walls, before the extrusion triangulator
        # checks for collapsed faces. This is far below rgl vertex precision.
        geometry = sf::st_simplify(
          geometry,
          preserveTopology = TRUE,
          dTolerance = 8 * .Machine$double.eps * terrain$magnitude
        )
        mesh = rayvertex::extruded_polygon_mesh(
          sf::st_sf(geometry = geometry),
          top = level,
          bottom = bottom,
          flip_horizontal = TRUE
        )
        triangles = mesh$vertices[[1]][
          as.vector(t(mesh$shapes[[1]]$indices)) + 1L,
          ,
          drop = FALSE
        ]
        boundary = list()
        for (part in water_sf_polygon_parts(geometry[[1]])) {
          for (ring in part) {
            p = cbind(ring[, 1], level, ring[, 2])
            boundary[[length(boundary) + 1L]] = p[
              as.vector(rbind(seq_len(nrow(p) - 1L), 2:nrow(p))),
              ,
              drop = FALSE
            ]
          }
        }
        list(vertices = triangles, lines = do.call(rbind, boundary))
      },
      error = function(e) {
        warning(
          sprintf("Omitted water polygon %s: %s", i, conditionMessage(e)),
          call. = FALSE
        )
        NULL
      }
    ),
    warning = function(w) {
      warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  list(mesh = mesh, warnings = warnings)
}

#' @param footprint One polygon in scene XZ coordinates.
#' @param terrain Indexed rendered terrain triangles.
#' @return Clipped terrain footprints, heights, and exterior shoreline samples; `NULL` without coverage.
#' @keywords internal
#' @noRd
polygon_water_terrain_support = function(footprint, terrain) {
  bb = sf::st_bbox(footprint)
  lo = pmax(0, floor((bb[c('xmin', 'ymin')] - terrain$origin) / terrain$step))
  hi = pmin(
    terrain$bins - 1L,
    floor((bb[c('xmax', 'ymax')] - terrain$origin) / terrain$step)
  )
  if (any(lo > hi)) {
    return(NULL)
  }
  bins = as.vector(outer(
    seq.int(lo[1], hi[1]),
    terrain$bins * seq.int(lo[2], hi[2]),
    '+'
  ))
  ids = unique(unlist(terrain$faces[as.character(bins)], use.names = FALSE))
  ids = ids[
    terrain$xmax[ids] >= bb['xmin'] &
      terrain$xmin[ids] <= bb['xmax'] &
      terrain$zmax[ids] >= bb['ymin'] &
      terrain$zmin[ids] <= bb['ymax']
  ]
  if (!length(ids)) {
    return(NULL)
  }
  # The terrain index has already rejected nonfinite and collapsed triangles.
  # Construct these known-valid sfg rings without repeating st_polygon's
  # per-ring validation for every candidate face.
  geometry = sf::st_sfc(water_triangle_rings_cpp(
    terrain$a,
    terrain$b,
    terrain$c,
    ids
  ))
  # Use geometry vectors through the ordinary polygon path. The intersection
  # index preserves the originating terrain face without repeatedly rebuilding
  # sf data frames and their geometry/attribute relationships.
  clipped = suppressWarnings(sf::st_intersection(geometry, footprint))
  face = ids[attr(clipped, 'idx')[, 1L]]
  if (
    !inherits(clipped, 'sfc_POLYGON') && !inherits(clipped, 'sfc_MULTIPOLYGON')
  ) {
    # Edge-only contacts and mixed collections need the existing extraction
    # rules, including duplication of face IDs for split collection members.
    extracted = suppressWarnings(sf::st_collection_extract(
      sf::st_sf(face = face, geometry = clipped),
      'POLYGON'
    ))
    face = extracted$face
    clipped = sf::st_geometry(extracted)
  }
  keep = as.numeric(sf::st_area(clipped)) > 0
  clipped = clipped[keep]
  face = face[keep]
  if (!length(clipped)) {
    return(NULL)
  }
  xyz = sf::st_coordinates(clipped)
  # The last coordinate column identifies the clipped feature. Native sampling
  # retains coordinate order and tests only the original exterior shoreline.
  samples = water_support_samples_cpp(
    xyz,
    face,
    terrain$a,
    terrain$b,
    terrain$c,
    footprint[[1]][[1]],
    1e-8 * terrain$magnitude
  )
  c(list(geometry = clipped), samples)
}
