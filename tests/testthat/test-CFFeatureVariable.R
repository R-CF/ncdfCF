test_that("a variable has the attributes of the netCDF variable", {
  v <- open_ncdf(.dsg_ts_contiguous())[["time"]]
  expect_equal(v$name, "time")
  expect_equal(v$attribute("units"), "days since 2000-01-01")
  expect_equal(v$friendlyClassName, "Feature variable")
})

test_that("structural attributes are not copied", {
  expect_true(is.na(open_ncdf(.dsg_ts_contiguous())[["temp"]]$attribute("coordinates")))
})

test_that("a variable has its level and role", {
  ds <- open_ncdf(.dsg_ts_contiguous())
  expect_equal(ds[["station_id"]]$role, "identifier")
  expect_equal(ds[["lat"]]$role, "coordinate")
  expect_equal(ds[["rh"]]$role, "variable")
  expect_equal(ds[["lat"]]$table, "feature")
  expect_equal(ds[["rh"]]$table, "observation")
})

test_that("values() of a collection variable cover all rows of its level", {
  ds <- open_ncdf(.dsg_ts_contiguous())
  expect_equal(ds[["elev"]]$values(), c(100, 200, 300))
  expect_equal(ds[["rh"]]$values(), c(50, 51, 60, 61, 62, 70))
})

test_that("values() of a feature variable cover the feature", {
  f <- open_ncdf(.dsg_ts_contiguous())[["A"]]
  expect_equal(f$find_by_name("rh")$values(), c(50, 51))
  expect_equal(f$find_by_name("lon")$values(), 10)
})

test_that("the feature of a variable", {
  ds <- open_ncdf(.dsg_ts_contiguous())
  expect_null(ds[["temp"]]$feature)
  expect_equal(ds[["A"]]$find_by_name("temp")$feature$name, "A")
})

test_that("print shows role, table, feature and attributes", {
  ds <- open_ncdf(.dsg_ts_contiguous())
  expect_output(print(ds[["time"]]), "<Feature variable> time")
  expect_output(print(ds[["time"]]), "Role  : coordinate")
  expect_output(print(ds[["time"]]), "Table : observation")
  expect_output(print(ds[["A"]]$find_by_name("temp")), "Feature: A")
})

test_that("extent of a variable covers its level and above", {
  ds <- open_ncdf(.dsg_ts_contiguous())
  expect_equal(ds[["elev"]]$extent$name, c("lon", "lat"))
  expect_equal(ds[["temp"]]$extent$name, c("lon", "lat", "time"))
})

test_that("subset of a variable restricts its values", {
  v <- open_ncdf(.dsg_ts_contiguous())[["temp"]]$subset(time = c(2, 3))
  expect_s3_class(v, "CFFeatureVariable")
  expect_equal(v$values(), c(12, 22, 23))
  expect_equal(v$extent$max[3L], "2000-01-04")
})

test_that("subset of a feature variable stays within the feature", {
  v <- open_ncdf(.dsg_ts_contiguous())[["B"]]$find_by_name("temp")$subset(time = c(2, 7))
  expect_equal(v$values(), c(22, 23))
  expect_equal(v$feature$name, "B")
})

test_that("data.table() of a variable has its coordinates", {
  dt <- open_ncdf(.dsg_ts_contiguous())[["temp"]]$subset(X = c(12, 12))$data.table()
  expect_equal(names(dt), c("station_id", "lon", "lat", "elev", "time", "temp"))
  expect_equal(dt$temp, 31)
})

test_that("data.table() of a coordinate does not repeat it", {
  dt <- open_ncdf(.dsg_ts_contiguous())[["lat"]]$data.table()
  expect_equal(names(dt), c("station_id", "lon", "lat"))
})

# Time -----------------------------------------------------------------------

test_that("values() of a time coordinate are timestamps", {
  v <- open_ncdf(.dsg_ts_contiguous())[["B"]]$find_by_name("time")
  expect_equal(v$values(), c("2000-01-02", "2000-01-03", "2000-01-04"))
})

test_that("time holds the distinct offsets in increasing order", {
  tm <- open_ncdf(.dsg_ts_indexed())[["time"]]$time
  expect_s3_class(tm, "CFTime")
  expect_equal(tm$offsets, c(1, 2, 3, 7))
})

test_that("time follows the scope of the variable", {
  v <- open_ncdf(.dsg_ts_contiguous())[["time"]]$subset(time = c(2, 3))
  expect_equal(v$time$offsets, c(2, 3))
})

test_that("time is NULL for other variables", {
  expect_null(open_ncdf(.dsg_ts_contiguous())[["temp"]]$time)
})

test_that("any variable with time units gives timestamps", {
  fn <- .write_dsg_nc(c(obs = 3L), list(
    .dv("gps_time", "obs", c(0, NA, 1.5), units = "days since 2000-01-01", calendar = "gregorian", `_FillValue` = -1),
    .dv("temp", "obs", c(1, 2, 3))
  ), "point")
  ds <- open_ncdf(fn)
  expect_equal(ds[["gps_time"]]$role, "variable")
  expect_equal(ds[["gps_time"]]$values(), c("2000-01-01T00:00:00", NA, "2000-01-02T12:00:00"))
  expect_equal(ds$collection[[1L]]$data.table()$gps_time[3L], "2000-01-02T12:00:00")
})

test_that("time units without valid definition stay numeric", {
  v <- open_ncdf(.dsg_point_axes())[["t"]]
  expect_null(v$time)
  expect_equal(v$values(), c(1, 2, 3))
})
