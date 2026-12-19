.fc <- function(fn) open_ncdf(fn)$collection[[1L]]

# Structure ------------------------------------------------------------------

test_that("point has a single level", {
  fc <- .fc(.dsg_point())
  expect_s3_class(fc, "CFFeatureCollection")
  expect_equal(fc$featureType, "point")
  expect_equal(.lv(fc)$dimension, "obs")
  expect_equal(fc$size, 4L, ignore_attr = TRUE)
})

test_that("contiguous ragged timeSeries", {
  lv <- .lv(.fc(.dsg_ts_contiguous()))
  expect_equal(lv$link, c("", "contiguous"))
  expect_equal(lv$rows, c(3L, 6L))
  expect_equal(lv$id, c("station_id", ""))
  expect_equal(lv$coordinates, c("lon, lat", "time"))
  expect_equal(lv$variables, c("elev", "temp, rh"))
})

test_that("indexed ragged timeSeries", {
  expect_equal(.lv(.fc(.dsg_ts_indexed()))$link, c("", "indexed"))
})

test_that("orthogonal multidimensional timeSeries", {
  lv <- .lv(.fc(.dsg_ts_orthogonal()))
  expect_equal(lv$link, c("", "orthogonal"))
  expect_equal(lv$rows, c(3L, 12L))
})

test_that("incomplete multidimensional timeSeries drops padding", {
  lv <- .lv(.fc(.dsg_ts_incomplete()))
  expect_equal(lv$link, c("", "incomplete"))
  expect_equal(lv$rows, c(3L, 6L))
})

test_that("single feature has a scalar top level", {
  lv <- .lv(.fc(.dsg_ts_single()))
  expect_equal(lv$dimension, c("", "time"))
  expect_equal(lv$link, c("", "single"))
  expect_equal(lv$rows, c(1L, 3L))
})

test_that("ragged timeSeriesProfile mixes indexed and contiguous links", {
  lv <- .lv(.fc(.dsg_tsp_ragged()))
  expect_equal(lv$dimension, c("station", "profile", "obs"))
  expect_equal(lv$link, c("", "indexed", "contiguous"))
  expect_equal(lv$id, c("station_id", "profile_id", ""))
})

test_that("multidimensional timeSeriesProfile has three levels", {
  lv <- .lv(.fc(.dsg_tsp_orthogonal()))
  expect_equal(lv$dimension, c("station", "profile", "z"))
  expect_equal(lv$link, c("", "incomplete", "orthogonal"))
  expect_equal(lv$rows, c(2L, 4L, 12L))
})

test_that("DSG files have no generic variables and no warnings", {
  expect_no_warning(ds <- open_ncdf(.dsg_ts_contiguous()))
  expect_equal(ds$file_type, "discrete sampling geometry")
  expect_length(ds$variables(), 0L)
  expect_false(inherits(ds[["temp"]], "CFVariable"))
})

test_that("featureType is matched regardless of case", {
  fc <- .fc(.dsg_ts_contiguous("TimeSeries"))
  expect_equal(fc$featureType, "timeSeries")
  expect_equal(fc$attribute("featureType"), "timeSeries")
})

# Extraction -----------------------------------------------------------------

test_that("observations carry the columns of the levels above", {
  dt <- .fc(.dsg_ts_contiguous())$data.table()
  expect_s3_class(dt, "data.table")
  expect_equal(names(dt), c("station_id", "lon", "lat", "elev", "time", "temp", "rh"))
  expect_equal(dt$station_id, c("A", "A", "B", "B", "B", "C"))
  expect_equal(dt$elev, c(100, 100, 200, 200, 200, 300))
  expect_equal(dt$temp, c(11, 12, 21, 22, 23, 31))
})

test_that("indexed observations keep file order", {
  dt <- .fc(.dsg_ts_indexed())$data.table()
  expect_equal(dt$station_id, c("A", "B", "C", "A", "B", "B"))
  expect_equal(dt$lon, c(10, 11, 12, 10, 11, 11))
})

test_that("orthogonal values follow the instance-major order", {
  dt <- .fc(.dsg_ts_orthogonal())$data.table()
  expect_equal(dt$station_name, rep(c("st_a", "st_b", "st_c"), each = 4L))
  expect_equal(dt$time, rep(c("2000-01-02", "2000-01-03", "2000-01-04", "2000-01-05"), 3L))
  expect_equal(dt$temp, 1:12 + 0.5)
})

test_that("incomplete values exclude the padding", {
  dt <- .fc(.dsg_ts_incomplete())$data.table()
  expect_equal(dt$station_id, c(101L, 101L, 101L, 102L, 102L, 103L))
  expect_equal(dt$temp, c(11, 12, 13, 21, 22, 31))
})

test_that("single feature repeats the scalar instance variables", {
  dt <- .fc(.dsg_ts_single())$data.table()
  expect_equal(dt$station_id, rep("X1", 3L))
  expect_equal(dt$lat, rep(40, 3L))
})

test_that("nested ragged observations join station and profile", {
  dt <- .fc(.dsg_tsp_ragged())$data.table()
  expect_equal(dt$station_id, c("S1", "S1", "S2", "S2", "S2", "S1", "S1"))
  expect_equal(dt$profile_id, c(1L, 1L, 2L, 2L, 2L, 3L, 3L))
  expect_equal(dt$time, rep(c("2000-01-02", "2000-01-03"), c(5L, 2L)))
})

test_that("nested multidimensional observations", {
  dt <- .fc(.dsg_tsp_orthogonal())$data.table()
  expect_equal(nrow(dt), 12L)
  expect_equal(dt$time, rep(rep(c("2000-01-02", "2000-01-03"), each = 3L), 2L))
  expect_equal(dt$temp, 1:12)
})

test_that("trajectoryProfile and profile tables", {
  expect_equal(.fc(.dsg_trajprof_ragged())$data.table()$lon, c(10, 10, 10.5, 10.5))
  expect_equal(.fc(.dsg_profile_contiguous())$data.table()$z, c(0, 10, 20, 0, 10))
  expect_equal(.fc(.dsg_traj_contiguous())$data.table()$trajectory_id, c("t1", "t1", "t1", "t2", "t2"))
})

test_that("instances() gives the instance table", {
  dt <- .fc(.dsg_ts_contiguous())$instances()
  expect_equal(names(dt), c("station_id", "lon", "lat", "elev"))
  expect_equal(dt$elev, c(100, 200, 300))
  expect_equal(names(.fc(.dsg_ts_contiguous())$instances(vars = character(0))),
               c("station_id", "lon", "lat"))
})

test_that("profiles() gives the profile table", {
  fc <- .fc(.dsg_tsp_ragged())
  dt <- fc$profiles()
  expect_equal(names(dt), c("station_id", "lon", "lat", "profile_id", "time"))
  expect_equal(dt$station_id, c("S1", "S2", "S1"))
  expect_equal(fc$profiles(instances = "S2")$profile_id, 2L)
})

test_that("observations() gives the observation table", {
  fc <- .fc(.dsg_ts_contiguous())
  expect_equal(names(fc$observations(vars = "rh")), c("station_id", "lon", "lat", "elev", "time", "rh"))
  expect_equal(fc$observations(instances = "C")$temp, 31)
  expect_equal(fc$data.table(), fc$observations())
})

test_that("size counts the rows of each table", {
  expect_equal(.fc(.dsg_ts_contiguous())$size, c(features = 3L, observations = 6L))
  expect_equal(.fc(.dsg_tsp_ragged())$size, c(features = 2L, profiles = 3L, observations = 7L))
  expect_equal(.fc(.dsg_point())$size, c(observations = 4L))
})

test_that("argument vars selects variables", {
  dt <- .fc(.dsg_ts_contiguous())$data.table(vars = "rh")
  expect_equal(names(dt), c("station_id", "lon", "lat", "elev", "time", "rh"))
})

# Instance selection ---------------------------------------------------------

test_that("instances by character identifier", {
  dt <- .fc(.dsg_ts_contiguous())$data.table(instances = "B")
  expect_equal(dt$temp, c(21, 22, 23))
})

test_that("instances by numeric identifier", {
  dt <- .fc(.dsg_ts_incomplete())$data.table(instances = c(101L, 103L))
  expect_equal(dt$temp, c(11, 12, 13, 31))
})

test_that("instances by position with a character identifier", {
  dt <- .fc(.dsg_ts_orthogonal())$data.table(instances = 2)
  expect_equal(dt$temp, 5:8 + 0.5)
})

test_that("instances is ignored for a single feature", {
  expect_equal(nrow(.fc(.dsg_ts_single())$data.table(instances = "nope")), 3L)
})

test_that("instances in nested collections select the top level", {
  dt <- .fc(.dsg_tsp_ragged())$data.table(instances = "S1")
  expect_equal(dt$profile_id, c(1L, 1L, 3L, 3L))
})

# Variables and features -----------------------------------------------------

test_that("variables() lists all variables with their role", {
  v <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$variables()
  expect_equal(names(v), c("station_id", "lon", "lat", "elev", "time", "temp", "rh"))
  expect_s3_class(v$temp, "CFFeatureVariable")
  expect_equal(vapply(v, function(x) x$role, character(1L)),
               c(station_id = "identifier", lon = "coordinate", lat = "coordinate", elev = "variable",
                 time = "coordinate", temp = "variable", rh = "variable"))
})

test_that("features() lists the top-level features by identifier", {
  f <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$features()
  expect_equal(names(f), c("A", "B", "C"))
  expect_s3_class(f$B, "CFFeature")
})

test_that("features() of a single feature and of points", {
  expect_equal(names(open_ncdf(.dsg_ts_single())$collection[[1L]]$features()), "X1")
  expect_length(open_ncdf(.dsg_point())$collection[[1L]]$features(), 4L)
})

test_that("find_by_name() finds variables before features", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]
  expect_s3_class(fc$find_by_name("temp"), "CFFeatureVariable")
  expect_s3_class(fc$find_by_name("B"), "CFFeature")
  expect_null(fc$find_by_name("nope"))
})

test_that("find_by_name() skips levels without identifier", {
  expect_null(open_ncdf(.dsg_point())$collection[[1L]]$find_by_name("nope"))
  expect_null(open_ncdf(.dsg_tsp_orthogonal())$collection[[1L]]$find_by_name("nope"))
})

test_that("find_by_name() matches numeric identifiers and nested levels", {
  expect_equal(open_ncdf(.dsg_ts_incomplete())$collection[[1L]]$find_by_name(102)$feature_id, 102L)
  expect_equal(open_ncdf(.dsg_tsp_ragged())$collection[[1L]]$find_by_name("3")$featureType, "profile")
})

test_that("the dataset finds variables and features of the collection", {
  ds <- open_ncdf(.dsg_ts_contiguous())
  expect_s3_class(ds[["temp"]], "CFFeatureVariable")
  expect_s3_class(ds[["B"]], "CFFeature")
  expect_s3_class(ds[["row_size"]], "NCVariable")
  expect_null(ds[["nope"]])
})

# Extent and subset ----------------------------------------------------------

test_that("extent lists the coordinates with axis, level and units", {
  e <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$extent
  expect_equal(e$name, c("lon", "lat", "time"))
  expect_equal(e$axis, c("X", "Y", "T"))
  expect_equal(e$table, c("feature", "feature", "observation"))
  expect_equal(e$units[1L], "degrees_east")
})

test_that("extent formats time as timestamps and numbers as such", {
  e <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$extent
  expect_equal(e$min, c("10", "40", "2000-01-02"))
  expect_equal(e$max, c("12", "42", "2000-01-08"))
})

test_that("extent of coordinates that are unusual", {
  e <- open_ncdf(.dsg_point_axes())$collection[[1L]]$extent
  expect_equal(e$axis, c("T", "Z", "Z", ""))
  expect_equal(e$min[c(1L, 4L)], c("1", NA))
  expect_equal(e$units[4L], "")
})

test_that("time is recognised by its standard name", {
  fn <- .write_dsg_nc(c(obs = 2L), list(
    .dv("tm", "obs", c(1, 2), units = "days since 2000-01-01", standard_name = "time"),
    .dv("temp", "obs", c(1, 2), coordinates = "tm")
  ), "point")
  e <- open_ncdf(fn)$collection[[1L]]$extent
  expect_equal(e$axis, "T")
  expect_equal(e$max, "2000-01-03")
})

test_that("extent of a collection without coordinates", {
  fn <- .write_dsg_nc(c(obs = 2L), list(.dv("temp", "obs", c(1, 2))), "point")
  expect_equal(nrow(open_ncdf(fn)$collection[[1L]]$extent), 0L)
})

test_that("subset on an instance coordinate selects features", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$subset(X = c(10.5, 12))
  expect_s3_class(fc, "CFFeatureCollection")
  expect_equal(fc$size, c(2L, 4L), ignore_attr = TRUE)
  expect_equal(names(fc$features()), c("B", "C"))
})

test_that("subset on an element coordinate drops features without elements", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$subset(time = c(1, 2))
  expect_equal(fc$size, c(2L, 4L), ignore_attr = TRUE)
  expect_equal(unique(fc$data.table()$station_id), c("A", "B"))
})

test_that("subset of a trajectory selects observations", {
  dt <- open_ncdf(.dsg_traj_contiguous())$collection[[1L]]$subset(X = c(10.05, 20.05))$data.table()
  expect_equal(dt$temp, c(2, 3, 4))
})

test_that("subset with timestamps", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]
  expect_equal(fc$subset(T = c("2000-01-02", "2000-01-03"))$size, c(2L, 4L), ignore_attr = TRUE)
  expect_equal(fc$subset(T = as.Date(c("2000-01-08", "2000-01-09")))$size, c(1L, 1L), ignore_attr = TRUE)
  expect_equal(fc$subset(T = as.POSIXct(c("2000-01-03", "2000-01-04"), tz = "UTC"))$size, c(2L, 3L), ignore_attr = TRUE)
})

test_that("subset of a nested collection", {
  fc <- open_ncdf(.dsg_tsp_ragged())$collection[[1L]]
  expect_equal(fc$subset(Z = c(5, 15))$size, c(2L, 3L, 3L), ignore_attr = TRUE)
  expect_equal(fc$subset(T = c(2, 2))$data.table()$profile_id, c(3L, 3L))
})

test_that("subset of a multidimensional collection", {
  dt <- open_ncdf(.dsg_ts_orthogonal())$collection[[1L]]$subset(T = c(2, 3))$data.table()
  expect_equal(dt$temp, c(2.5, 3.5, 6.5, 7.5, 10.5, 11.5))
})

test_that("subsets combine and leave the collection unchanged", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]
  sub <- fc$subset(X = c(11, 12))$subset(time = c(3, 9))
  expect_equal(sub$data.table()$temp, c(23, 31))
  expect_equal(fc$size, c(3L, 6L), ignore_attr = TRUE)
})

test_that("subset can be empty", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]$subset(time = c(50, 60))
  expect_equal(fc$size, c(0L, 0L), ignore_attr = TRUE)
  dt <- fc$data.table()
  expect_equal(nrow(dt), 0L)
  expect_type(dt$time, "character")
})

test_that("bad arguments to subset() are errors", {
  fc <- open_ncdf(.dsg_ts_contiguous())$collection[[1L]]
  expect_error(fc$subset(), "named arguments")
  expect_error(fc$subset(c(1, 2)), "named arguments")
  expect_error(fc$subset(Q = c(1, 2)), "No coordinate found for 'Q'")
  expect_error(fc$subset(X = 1), "must have two values")
  expect_error(fc$subset(X = c("a", "b")), "not a time coordinate")
  expect_error(fc$subset(T = c("2000-01-02", "nope")), "invalid timestamps")
  expect_error(fc$subset(X = list(1, 2)), "numeric or timestamps")
})

test_that("an ambiguous axis is an error", {
  fc <- open_ncdf(.dsg_point_axes())$collection[[1L]]
  expect_error(fc$subset(Z = c(1, 2)), "matches more than one coordinate: h, pres")
  expect_equal(fc$subset(pres = c(6, 7))$size, 2L, ignore_attr = TRUE)
})

test_that("time without valid units takes numeric ranges only", {
  fc <- open_ncdf(.dsg_point_axes())$collection[[1L]]
  expect_error(fc$subset(T = c("2000-01-01", "2000-01-02")), "not a time coordinate")
  expect_equal(fc$subset(T = c(2, 3))$size, 2L, ignore_attr = TRUE)
})

# Errors ---------------------------------------------------------------------

test_that("bad arguments to the table methods are errors", {
  fc <- .fc(.dsg_ts_contiguous())
  expect_error(fc$observations(vars = "elev"), "not found in the observation table: elev")
  expect_error(fc$instances(vars = "temp"), "not found in the feature table: temp")
  expect_error(fc$observations(instances = "Z"), "does not match")
})

test_that("tables that a collection does not have are errors", {
  expect_error(.fc(.dsg_ts_contiguous())$profiles(), "timeSeries collection does not have a profile table")
  expect_error(.fc(.dsg_point())$instances(), "point collection does not have an instance table")
})

test_that("unknown featureType is an error", {
  ds <- suppressWarnings(open_ncdf(.dsg_point()))
  expect_error(CFFeatureCollection$new(ds$root, "swath"), "Unknown featureType")
})

test_that("structure that does not agree with featureType is a warning", {
  w <- capture_warnings(ds <- open_ncdf(.dsg_ts_contiguous("point")))
  expect_match(w, "does not agree", all = FALSE)
  expect_null(ds$collection)
  expect_equal(ds$file_type, "Generic netCDF data")
  expect_s3_class(ds[["temp"]], "CFVariable")
})

test_that("non-DSG files have no feature collection", {
  ds <- suppressWarnings(open_ncdf(.dsg_point(NULL)))
  expect_null(ds$collection)
  expect_equal(ds$file_type, "Generic netCDF data")
})

test_that("broken ragged chain is a warning", {
  fn <- .write_dsg_nc(c(a = 2L, b = 2L, obs = 3L), list(
    .dv("ca", "a", c(1L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("cb", "b", c(1L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("temp", "obs", c(1, 2, 3))
  ), "timeSeries")
  expect_match(capture_warnings(open_ncdf(fn)), "single chain", all = FALSE)
})

test_that("count variable exceeding the sample dimension is a warning", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L), list(
    .dv("row_size", "station", c(2L, 2L), type = "NC_INT", sample_dimension = "obs"),
    .dv("temp", "obs", c(1, 2, 3))
  ), "timeSeries")
  expect_match(capture_warnings(open_ncdf(fn)), "sums to more", all = FALSE)
})

test_that("only scalar variables is a warning", {
  fn <- .write_dsg_nc(integer(0), list(.dv("temp", NULL, 1)), "point")
  expect_match(capture_warnings(open_ncdf(fn)), "No variables with dimensions", all = FALSE)
})

# Edge cases -----------------------------------------------------------------

test_that("invalid ragged entries are dropped", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 4L), list(
    .dv("station_id", "station", c(1L, 2L), type = "NC_INT", cf_role = "timeseries_id"),
    .dv("idx", "obs", c(0L, -1L, 1L, 5L), type = "NC_INT", instance_dimension = "station"),
    .dv("temp", "obs", c(1, 2, 3, 4))
  ), "timeSeries")
  dt <- .fc(fn)$data.table()
  expect_equal(dt$temp, c(1, 3))
  expect_equal(dt$station_id, c(1L, 2L))
})

test_that("missing counts are zero", {
  fn <- .write_dsg_nc(c(station = 3L, obs = 3L), list(
    .dv("row_size", "station", c(2L, -9L, 1L), type = "NC_INT", sample_dimension = "obs", `_FillValue` = -9L),
    .dv("temp", "obs", c(1, 2, 3))
  ), "timeSeries")
  fc <- .fc(fn)
  expect_equal(fc$size, c(3L, 3L), ignore_attr = TRUE)
  expect_equal(fc$data.table()$temp, c(1, 2, 3))
})

test_that("unrelated, bounds and scalar variables are not part of the collection", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L, other = 2L, nv = 2L), list(
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("time", "obs", c(1, 2, 1), units = "days since 2000-01-01", bounds = "time_bnds"),
    .dv("time_bnds", c("nv", "obs"), matrix(1:6, 2, 3)),
    .dv("crs", NULL, 0, grid_mapping_name = "latitude_longitude"),
    .dv("extra", "other", c(1, 2)),
    .dv("temp", "obs", c(1, 2, 3), coordinates = "time")
  ), "timeSeries")
  w <- capture_warnings(ds <- open_ncdf(fn))
  expect_equal(w, "Variables not part of the discrete sampling geometry are ignored: extra")
  expect_equal(names(ds$collection[[1L]]$data.table()), c("time", "temp"))
})

test_that("scalar variables are not part of a collection of several features", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L), list(
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("crs", NULL, 0, grid_mapping_name = "latitude_longitude"),
    .dv("temp", "obs", c(1, 2, 3))
  ), "timeSeries")
  expect_equal(names(open_ncdf(fn)$collection[[1L]]$variables()), "temp")
})

test_that("variables with a dimension outside of the tables are ignored with a warning", {
  fn <- .write_dsg_nc(c(station = 2L, time = 3L, other = 2L), list(
    .dv("temp", c("time", "station"), matrix(1:6 + 0.5, 3, 2)),
    .dv("extra", c("other", "station"), matrix(1:4 + 0.5, 2, 2))
  ), "timeSeries")
  w <- capture_warnings(ds <- open_ncdf(fn))
  expect_equal(w, "Variables not part of the discrete sampling geometry are ignored: extra")
  expect_equal(ds$collection[[1L]]$size, c(features = 2L, observations = 6L))
})

test_that("character data variables are read for the selected rows", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L, len = 2L), list(
    .dv("station_id", "station", c(1L, 2L), type = "NC_INT", cf_role = "timeseries_id"),
    .dv("row_size", "station", c(1L, 2L), type = "NC_INT", sample_dimension = "obs"),
    .dv("flag", c("len", "obs"), c("ok", "no", "ok"), type = "NC_CHAR")
  ), "timeSeries")
  expect_equal(.fc(fn)$data.table(instances = 2L)$flag, c("no", "ok"))
})

test_that("print shows the tables and their variables", {
  fc <- .fc(.dsg_ts_contiguous())
  out <- capture_output(print(fc))
  expect_match(out, "<Feature collection> station (timeSeries)", fixed = TRUE)
  expect_match(out, "Features     : 3   identifier: station_id")
  expect_match(out, "Observations : 6")
  expect_match(out, "Feature coordinates     : lon, lat \n")
  expect_match(out, "Feature variables       : elev \n")
  expect_match(out, "Observation coordinates : time \n")
  expect_match(out, "Observation variables   : temp, rh ?$")
  expect_no_match(out, "contiguous")
  expect_equal(fc$friendlyClassName, "Feature collection")
})

test_that("print of a nested collection shows its profiles", {
  out <- capture_output(print(.fc(.dsg_tsp_ragged())))
  expect_match(out, "Profiles     : 3   identifier: profile_id")
  expect_match(out, "Profile coordinates     : time \n")
  expect_no_match(out, "Profile variables")
})

test_that("print leaves out tables without coordinates or variables", {
  out <- capture_output(print(.fc(.write_dsg())))
  expect_no_match(out, "Feature coordinates|Feature variables")
  expect_match(out, "Observation variables   : TIME_QC, PRES, PRES_QC")
})

test_that("print of a collection without any variables", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L), list(
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs")
  ), "timeSeries")
  out <- capture_output(print(suppressWarnings(open_ncdf(fn))$collection[[1L]]))
  expect_no_match(out, "coordinates|variables")
})

test_that("print condenses long lists of variables", {
  fn <- .write_dsg_nc(c(obs = 2L), lapply(paste0("v", 1:12), function(n) .dv(n, "obs", c(1, 2))), "point")
  out <- capture_output(print(.fc(fn)))
  expect_match(out, "v1, v2, v3, ..., v11, v12 (12)", fixed = TRUE)
})

test_that("short lists of variables are not condensed", {
  expect_equal(.condense_names(paste0("v", 1:6)), "v1, v2, v3, v4, v5, v6")
  expect_equal(.condense_names(paste0("v", 1:7)), "v1, v2, v3, ..., v6, v7 (7)")
})

# --- write_zarr() ----------------------------------------------------------

test_that("write_zarr() writes a row for every observation", {
  skip_if_not_installed("zarr.conventions")
  fc <- .fc(.dsg_tsp_ragged())
  tbl <- .zarr_table(fc)
  expect_equal(unclass(tbl$nrow), fc$size[["observations"]])
})

test_that("write_zarr() writes a column for every variable of the collection", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_tsp_ragged()))
  expect_equal(tbl$columns()$name, c("station_id", "lon", "lat", "profile_id", "time", "z", "temp"))
})

test_that("write_zarr() repeats the values of a feature for its observations", {
  skip_if_not_installed("zarr.conventions")
  fc <- .fc(.dsg_tsp_ragged())
  tbl <- .zarr_table(fc)
  obs <- fc$observations()
  expect_equal(tbl$read_column("station_id"), obs$station_id)
  expect_equal(tbl$read_column("profile_id"), obs$profile_id)
  expect_equal(tbl$read_column("temp"), obs$temp)
})

test_that("write_zarr() writes a point collection", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_point()))
  expect_equal(tbl$read_column("temp"), c(20.1, 20.2, 20.3, 20.4))
})

test_that("write_zarr() writes time as offsets with units and calendar", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_equal(tbl$read_column("time"), c(1L, 2L, 3L, 1L, 2L))
  atts <- .col_atts(tbl, "time")
  expect_equal(atts$units, "days since 2000-01-01")
  expect_equal(atts$calendar, "noleap")
})

test_that("write_zarr() sets the featureType on the group of the table", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_equal(tbl$node$attributes$featureType, "timeSeries")
  expect_null(tbl$node$attributes$Conventions)
})

test_that("write_zarr() creates the table in a group named after the collection", {
  skip_if_not_installed("zarr.conventions")
  z <- zarr::create_zarr()
  .fc(.dsg_ts_encoded())$write_zarr(z$root)
  expect_true(zarr.conventions::zarr_table$new(z$get_node("/station"))$is_table)
})

test_that("write_zarr() creates the table in a group with a given name", {
  skip_if_not_installed("zarr.conventions")
  z <- zarr::create_zarr()
  .fc(.dsg_ts_encoded())$write_zarr(z$root, "stations")
  expect_true(zarr.conventions::zarr_table$new(z$get_node("/stations"))$is_table)
})

test_that("write_zarr() keeps the cf_role attribute", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_equal(.col_atts(tbl, "station_id")$cf_role, "timeseries_id")
})

test_that("write_zarr() does not write the ragged array variables", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_false("row_size" %in% tbl$columns()$name)
})

test_that("write_zarr() drops the netCDF storage attributes", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_named(.col_atts(tbl, "temp"), "units")
  expect_named(.col_atts(tbl, "rh"), c("units", "valid_range"), ignore.order = TRUE)
  expect_named(.col_atts(tbl, "flag"), "long_name")
})

test_that("write_zarr() unpacks packed data, with missing values", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_equal(tbl$read_column("temp"), c(10.5, 11, NA, 20, 21), tolerance = 1e-6)
})

test_that("write_zarr() writes data outside the valid range as missing", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_equal(tbl$read_column("rh"), c(50, 60, 70, 80, NA))
  expect_equal(unlist(.col_atts(tbl, "rh")$valid_range), c(0, 100))
})

test_that("write_zarr() keeps the netCDF data types", {
  skip_if_not_installed("zarr.conventions")
  cols <- .zarr_table(.fc(.dsg_ts_encoded()))$columns()
  expect_equal(setNames(cols$type, cols$name),
               c(station_id = "string", lon = "float32", lat = "float32", flag = "int8",
                 time = "int32", temp = "float32", rh = "float32", n = "float64", q = "uint16"))
})

test_that("write_zarr() uses a description attribute as the column description", {
  skip_if_not_installed("zarr.conventions")
  tbl <- .zarr_table(.fc(.dsg_ts_encoded()))
  expect_equal(tbl$column_node("temp")$attribute("table:description"), "Air temperature")
  expect_null(tbl$column_node("temp")$attribute("description"))
})

test_that("write_zarr() releases the table", {
  skip_if_not_installed("zarr.conventions")
  expect_null(.zarr_table(.fc(.dsg_ts_encoded()))$writer)
})

test_that("write_zarr() releases the table in a memory store", {
  skip_if_not_installed("zarr.conventions")
  expect_null(.fc(.dsg_ts_encoded())$write_zarr(zarr::create_zarr()$root)$writer)
})

test_that("write_zarr() writes the observations of a subset", {
  skip_if_not_installed("zarr.conventions")
  sub <- .fc(.dsg_ts_encoded())$subset(X = c(11, 12))
  tbl <- .zarr_table(sub)
  expect_equal(tbl$read_column("station_id"), c("B", "B"))
})

test_that("write_zarr() fails for a collection without observations", {
  skip_if_not_installed("zarr.conventions")
  sub <- .fc(.dsg_ts_encoded())$subset(X = c(50, 60))
  expect_error(sub$write_zarr(zarr::create_zarr()$root), "no observations to write")
})

test_that("write_zarr() fails when the group already has a node with the name of the table", {
  skip_if_not_installed("zarr.conventions")
  fc <- .fc(.dsg_point())
  z <- zarr::create_zarr()
  fc$write_zarr(z$root)
  expect_error(fc$write_zarr(z$root), "already has a node named 'obs'")
})

# --- name ------------------------------------------------------------------

test_that("a collection is named after its instance dimension", {
  expect_equal(.fc(.dsg_ts_encoded())$name, "station")
})

test_that("a point collection is named after its observation dimension", {
  expect_equal(.fc(.dsg_point())$name, "obs")
})

test_that("a collection of a single feature is named after the dimension of its elements", {
  expect_equal(.fc(.dsg_ts_single())$name, "time")
})

# --- Multiple collections ----------------------------------------------------

test_that("a resource with several collections has a collection for each", {
  expect_named(open_ncdf(.dsg_ts_two())$collection, c("station", "buoy"))
})

test_that("each collection has its own variables", {
  fcs <- open_ncdf(.dsg_ts_two())$collection
  expect_equal(names(fcs$station$observations()), c("station_id", "lon", "lat", "time", "temp"))
  expect_equal(names(fcs$buoy$observations()), c("buoy_id", "blon", "blat", "btime", "wave"))
})

test_that("each collection has its own storage representation", {
  fcs <- open_ncdf(.dsg_ts_two())$collection
  expect_equal(fcs$station$size, c(features = 2L, observations = 3L))
  expect_equal(fcs$buoy$observations()$wave, c(1.1, 2.1, 1.2, 2.2))
})

test_that("a collection is the only collection with a single set of linked dimensions", {
  expect_length(open_ncdf(.dsg_tsp_ragged())$collection, 1L)
})

test_that("single features get the scalar variables that they refer to", {
  fcs <- open_ncdf(.dsg_traj_two_single())$collection
  expect_named(fcs, c("obs1", "obs2"))
  expect_equal(names(fcs$obs1$features()), "glider-1")
  expect_equal(names(fcs$obs2$features()), "glider-2")
})

test_that("a single feature without scalar variables is not a collection when there are others", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L, other = 2L), list(
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("temp", "obs", c(1, 2, 3)),
    .dv("extra", "other", c(1, 2))
  ), "timeSeries")
  w <- capture_warnings(ds <- open_ncdf(fn))
  expect_equal(w, "Variables not part of the discrete sampling geometry are ignored: extra")
  expect_named(ds$collection, "station")
})

test_that("a resource without any set that is a collection is read as generic netCDF data", {
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L, other = 2L), list(
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("temp", "obs", c(1, 2, 3)),
    .dv("extra", "other", c(1, 2))
  ), "timeSeriesProfile")
  w <- capture_warnings(ds <- open_ncdf(fn))
  expect_match(w, "does not agree", all = FALSE)
  expect_equal(ds$file_type, "Generic netCDF data")
})

test_that("the first error is given when no set of linked dimensions is a collection", {
  fn <- .write_dsg_nc(c(a = 2L, b = 3L), list(.dv("x", "a", c(1, 2)), .dv("y", "b", c(1, 2, 3))),
                      "timeSeriesProfile")
  expect_match(capture_warnings(open_ncdf(fn)), "does not agree with featureType", all = FALSE)
})

test_that("a set that is not a collection is ignored when another set is", {
  # Count variable "r" sums to more than dimension "b" holds
  fn <- .write_dsg_nc(c(station = 2L, obs = 3L, a = 2L, b = 3L), list(
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .dv("temp", "obs", c(1, 2, 3)),
    .dv("r", "a", c(3L, 3L), type = "NC_INT", sample_dimension = "b"),
    .dv("y", "b", c(1, 2, 3))
  ), "timeSeries")
  w <- capture_warnings(ds <- open_ncdf(fn))
  expect_match(w, "ignored: r, y", all = FALSE)
  expect_named(ds$collection, "station")
})
