test_that("save_obj exports indexed and unindexed triangle surfaces", {
  local_rgl_use_null()
  directory = withr::local_tempdir()
  texture = file.path(directory, "texture.png")
  png::writePNG(array(0.5, c(2, 2, 3)), texture)

  positions = rbind(c(0, 0, 0), c(1, 0, 0), c(0, 0, 1), c(1, 0, 1))
  texcoords = positions[, c(1, 3)]
  triangles = c(1L, 2L, 3L, 2L, 4L, 3L)

  for (indexed in c(TRUE, FALSE)) {
    rgl::open3d(useNULL = TRUE)
    withr::defer(rgl::close3d())
    if (indexed) {
      rgl::triangles3d(
        positions,
        indices = triangles,
        texcoords = texcoords,
        texture = texture,
        color = "white",
        tag = "surface_tris-dim_2_2"
      )
    } else {
      rgl::triangles3d(
        positions[triangles, ],
        texcoords = texcoords[triangles, ],
        texture = texture,
        color = "white",
        tag = "surface_tris-dim_2_2"
      )
    }

    for (manifold in c(FALSE, TRUE)) {
      path = file.path(directory, sprintf("triangle-%s-%s.obj", indexed, manifold))
      expect_no_warning(save_obj(
        path,
        manifold_geometry = manifold,
        all_face_fields = TRUE,
        save_shadow = TRUE
      ))
      obj = readLines(path)
      face_lines = obj[startsWith(obj, "f ")]
      expected = if (indexed || manifold) triangles else seq_along(triangles)
      field = sprintf("%d/%d/%d", expected, expected, expected)
      expect_equal(
        face_lines,
        paste("f", field[c(1, 4)], field[c(2, 5)], field[c(3, 6)])
      )
      mtl_path = sub("\\.obj$", ".mtl", path)
      mtl = readLines(mtl_path)
      tex = trimws(sub("^map_Kd ", "", grep("^map_Kd ", mtl, value = TRUE)))
      expect_length(tex, 1)
      expect_equal(
        png::readPNG(file.path(directory, tex)),
        png::readPNG(texture)
      )
    }
  }
})
