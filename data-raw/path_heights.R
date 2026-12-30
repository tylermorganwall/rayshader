# Run from the package root. Only this regeneration step needs ambient.
# The grayscale values are linear heights for rayrender, independent of paint.
dir.create("inst/textures", showWarnings = FALSE)
set.seed(257)

# One road width across, one 13 m lane marking cycle along the road.
# Sampling on a cylinder makes successive repeats meet smoothly.
u = matrix(rep((1:256 - 0.5) / 256, each = 512), 512)
v = matrix((1:512 - 0.5) / 512, 512, 256)
radius = 13 / (2 * pi * 1.45)
road = matrix(rnorm(length(u), mean = 0.5, sd = 0.0102), nrow(u))
for (octave in 1:4) {
  noise = ambient::gen_perlin(
    6 * u,
    radius * cospi(2 * v),
    radius * sinpi(2 * v),
    frequency = 2^octave,
    seed = 257L + octave
  )
  road = road + 0.14 * 0.65^(octave - 1) * noise
}
png::writePNG(pmin(pmax(road, 0), 1), "inst/textures/road-height.png")

# Trails share a 3 m square on the terrain. Blend translations of the same
# noise field so both axes wrap, even at crossings and bends.
u = matrix(rep((1:256 - 0.5) / 256, each = 256), 256)
v = t(u)
wx = (1 - cospi(u)) / 2
wy = (1 - cospi(v)) / 2
trail = matrix(rnorm(length(u), mean = 0.5, sd = 0.011), nrow(u))
for (octave in 1:4) {
  noise = function(x, y) {
    ambient::gen_perlin(
      3 * x,
      3 * y,
      frequency = 2^octave,
      seed = 257L + octave
    )
  }
  top = (1 - wx) * noise(u, v) + wx * noise(u - 1, v)
  bottom = (1 - wx) * noise(u, v - 1) + wx * noise(u - 1, v - 1)
  trail = trail + 0.24 * 0.65^(octave - 1) * ((1 - wy) * top + wy * bottom)
}
png::writePNG(pmin(pmax(trail, 0), 1), "inst/textures/trail-height.png")
