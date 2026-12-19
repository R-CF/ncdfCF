# Identity ---------------------------------------------------------------------

test_that("a station has its identifier, type and level", {
  f <- open_ncdf(.dsg_ts_contiguous())[["B"]]
  expect_equal(f$name, "B")
  expect_equal(f$feature_id, "B")
  expect_equal(f$featureType, "timeSeries")
  expect_equal(f$friendlyClassName, "Feature")
  expect_s3_class(f$collection, "CFFeatureCollection")
})

test_that("a level without identifier uses positions", {
  f <- open_ncdf(.dsg_tsp_orthogonal())[["1"]]$features()
  expect_equal(names(f), c("1", "2"))
  expect_equal(f[[2L]]$feature_id, 2L)
})

test_that("properties are the instance variables of the feature", {
  p <- open_ncdf(.dsg_ts_contiguous())[["B"]]$properties
  expect_equal(p, list(station_id = "B", lon = 11, lat = 41, elev = 200))
})

test_that("a profile has the properties of its station", {
  p <- open_ncdf(.dsg_tsp_ragged())[["3"]]$properties
  expect_equal(p, list(station_id = "S1", lon = 10, lat = 40, profile_id = 3L, time = "2000-01-03"))
})

# Nesting ----------------------------------------------------------------------

test_that("a station of a nested collection has its profiles as features", {
  f <- open_ncdf(.dsg_tsp_ragged())[["S1"]]$features()
  expect_equal(names(f), c("1", "3"))
  expect_equal(f[["3"]]$featureType, "profile")
})

test_that("features without features of their own", {
  ds <- open_ncdf(.dsg_tsp_ragged())
  expect_length(ds[["3"]]$features(), 0L)
  expect_length(open_ncdf(.dsg_ts_contiguous())[["B"]]$features(), 0L)
})

test_that("parent of a profile is its station", {
  ds <- open_ncdf(.dsg_tsp_ragged())
  expect_equal(ds[["3"]]$parent$name, "S1")
  expect_null(ds[["S1"]]$parent)
})

test_that("parent of a profile of a single trajectory", {
  fn <- .write_dsg_nc(c(profile = 2L, obs = 3L), list(
    .dv("trajectory_id", NULL, "glider", type = "NC_STRING", cf_role = "trajectory_id"),
    .dv("profile_id", "profile", c(1L, 2L), type = "NC_INT", cf_role = "profile_id"),
    .dv("row_size", "profile", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("temp", "obs", c(1, 2, 3))
  ), "trajectoryProfile")
  p <- open_ncdf(fn)[["2"]]
  expect_equal(p$parent$name, "glider")
  expect_equal(p$data.table()$temp, 3)
})

test_that("find_by_name() searches only within the feature", {
  s1 <- open_ncdf(.dsg_tsp_ragged())[["S1"]]
  expect_equal(s1$find_by_name("3")$name, "3")
  expect_null(s1$find_by_name("2"))
  expect_null(s1$find_by_name("S2"))
})

test_that("find_by_name() skips levels without identifier", {
  expect_null(open_ncdf(.dsg_tsp_orthogonal())[["1"]]$find_by_name("nope"))
})

test_that("find_by_name() gives variables scoped to the feature", {
  v <- open_ncdf(.dsg_ts_contiguous())[["B"]]$find_by_name("temp")
  expect_s3_class(v, "CFFeatureVariable")
  expect_equal(v$values(), c(21, 22, 23))
})

test_that("variables() of a feature are scoped to it", {
  v <- open_ncdf(.dsg_ts_contiguous())[["C"]]$variables()
  expect_equal(v$temp$values(), 31)
  expect_equal(v$elev$values(), 300)
})

# Data -------------------------------------------------------------------------

test_that("data.table() has the observations of the feature", {
  dt <- open_ncdf(.dsg_ts_contiguous())[["B"]]$data.table()
  expect_equal(dt$temp, c(21, 22, 23))
  expect_equal(dt$station_id, rep("B", 3L))
})

test_that("data.table() of a station at the profile level", {
  dt <- open_ncdf(.dsg_tsp_ragged())[["S1"]]$profiles()
  expect_equal(dt$profile_id, c(1L, 3L))
})

test_that("data.table() of a point", {
  f <- open_ncdf(.dsg_point())$collection[[1L]]$features()[[3L]]
  expect_equal(f$data.table()$temp, 20.3)
})

test_that("a feature without observations gives an empty table", {
  fn <- .write_dsg_nc(c(station = 3L, obs = 3L, len = 2L), list(
    .dv("station_id", "station", c("A", "B", "C"), type = "NC_STRING", cf_role = "timeseries_id"),
    .dv("row_size", "station", c(2L, 0L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("flag", c("len", "obs"), c("ok", "no", "ok"), type = "NC_CHAR"),
    .dv("temp", "obs", c(1, 2, 3))
  ), "timeSeries")
  dt <- open_ncdf(fn)[["B"]]$data.table()
  expect_equal(nrow(dt), 0L)
  expect_equal(names(dt), c("station_id", "flag", "temp"))
  expect_type(dt$temp, "double")
  expect_type(dt$flag, "character")
})

test_that("observations() and data.table() of a feature", {
  f <- open_ncdf(.dsg_ts_contiguous())[["B"]]
  expect_equal(names(f$observations(vars = "rh")), c("station_id", "lon", "lat", "elev", "time", "rh"))
  expect_equal(f$data.table(), f$observations())
})

test_that("bad arguments to the table methods of a feature are errors", {
  f <- open_ncdf(.dsg_ts_contiguous())[["B"]]
  expect_error(f$observations(vars = "nope"), "not found in the observation table")
  expect_error(f$profiles(), "does not have a profile table")
  expect_error(open_ncdf(.dsg_tsp_ragged())[["3"]]$profiles(), "Only the stations or trajectories")
})

# Extent and subset ------------------------------------------------------------

test_that("extent of a feature covers its rows", {
  e <- open_ncdf(.dsg_ts_contiguous())[["B"]]$extent
  expect_equal(e$min, c("11", "41", "2000-01-02"))
  expect_equal(e$max, c("11", "41", "2000-01-04"))
})

test_that("subset of a feature keeps the feature", {
  f <- open_ncdf(.dsg_ts_contiguous())[["B"]]$subset(time = c(2, 3))
  expect_s3_class(f, "CFFeature")
  expect_equal(f$name, "B")
  expect_equal(f$data.table()$temp, c(22, 23))
})

test_that("subset that leaves no rows gives NULL", {
  expect_null(open_ncdf(.dsg_ts_contiguous())[["A"]]$subset(time = c(5, 9)))
})

test_that("subset of a station keeps its matching profiles", {
  f <- open_ncdf(.dsg_tsp_ragged())[["S1"]]$subset(T = c(2, 2))
  expect_equal(names(f$features()), "3")
})

test_that("print of a station shows its profiles", {
  out <- capture_output(print(open_ncdf(.dsg_tsp_ragged())[["S1"]]))
  expect_match(out, "Profiles     : 2")
  expect_match(out, "Observations : 4")
})

# Printing ---------------------------------------------------------------------

test_that("print shows identity, observations and properties", {
  f <- open_ncdf(.dsg_ts_contiguous())[["B"]]
  expect_output(print(f), "<Feature> timeSeries B")
  expect_output(print(f), "Observations : 3")
  expect_output(print(f), "elev")
})

test_that("print of a feature without properties", {
  f <- open_ncdf(.write_dsg())$collection[[1L]]$features()[[1L]]
  out <- capture_output(print(f))
  expect_match(out, "<Feature> trajectory 1")
  expect_no_match(out, "Properties")
})

test_that("print of a point has no observation count", {
  out <- capture_output(print(open_ncdf(.dsg_point())$collection[[1L]]$features()[[1L]]))
  expect_no_match(out, "Observations")
})
