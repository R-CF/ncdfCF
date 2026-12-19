# Helpers to write small discrete sampling geometry (DSG) netCDF files, one for
# each combination of featureType and storage representation that the
# CFFeatureCollection class supports.

# Write a netCDF-4 file. As `.write_nc()` but attribute values that are numeric
# are written with the data type of the variable, so that `_FillValue` and
# similar attributes are valid. Variable `dims` are in R order (fastest varying
# dimension first).
.write_dsg_nc <- function(dims, vars, feature_type) {
  fn <- tempfile(fileext = ".nc")
  nc <- RNetCDF::create.nc(fn, format = "netcdf4")
  on.exit(RNetCDF::close.nc(nc))
  for (d in names(dims)) RNetCDF::dim.def.nc(nc, d, dims[[d]])
  RNetCDF::att.put.nc(nc, "NC_GLOBAL", "Conventions", "NC_CHAR", "CF-1.13")
  if (!is.null(feature_type))
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "featureType", "NC_CHAR", feature_type)
  for (v in vars) {
    RNetCDF::var.def.nc(nc, v$name, v$type, if (is.null(v$dims)) NA else v$dims)
    for (a in names(v$atts)) {
      val <- v$atts[[a]]
      type <- if (is.character(val)) "NC_CHAR" else if (is.null(attr(val, "nc_type"))) v$type else attr(val, "nc_type")
      RNetCDF::att.put.nc(nc, v$name, a, type, as.vector(val))
    }
    if (!is.null(v$data)) RNetCDF::var.put.nc(nc, v$name, v$data)
  }
  fn
}

# Shorthand constructors for variable definitions
.dv <- function(name, dims, data, type = "NC_DOUBLE", ...) list(name = name, type = type, dims = dims, data = data, atts = list(...))
.tm <- function(dims, data) .dv("time", dims, data, units = "days since 2000-01-01", standard_name = "time", axis = "T")
.lon <- function(dims, data) .dv("lon", dims, data, units = "degrees_east", standard_name = "longitude")
.lat <- function(dims, data) .dv("lat", dims, data, units = "degrees_north", standard_name = "latitude")
.z <- function(dims, data) .dv("z", dims, data, units = "m", standard_name = "depth", positive = "down", axis = "Z")

# point: 4 observations
.dsg_point <- function(feature_type = "point") {
  .write_dsg_nc(c(obs = 4L), list(
    .tm("obs", c(1, 2, 3, 4)), .lon("obs", c(10, 11, 12, 13)), .lat("obs", c(40, 41, 42, 43)),
    .dv("temp", "obs", c(20.1, 20.2, 20.3, 20.4), coordinates = "time lat lon")
  ), feature_type)
}

# timeSeries, orthogonal multidimensional: 3 stations x 4 times
.dsg_ts_orthogonal <- function() {
  .write_dsg_nc(c(station = 3L, time = 4L, name_strlen = 4L), list(
    .dv("station_name", c("name_strlen", "station"), c("st_a", "st_b", "st_c"), type = "NC_CHAR", cf_role = "timeseries_id"),
    .lon("station", c(10, 11, 12)), .lat("station", c(40, 41, 42)),
    .tm("time", c(1, 2, 3, 4)),
    .dv("temp", c("time", "station"), matrix(1:12 + 0.5, 4, 3), coordinates = "time lat lon")
  ), "timeSeries")
}

# timeSeries, incomplete multidimensional: 3 stations, up to 3 times, padded
.dsg_ts_incomplete <- function() {
  tm <- matrix(c(1, 2, 3,   1, 2, NA,   5, NA, NA), 3, 3)
  temp <- matrix(c(11, 12, 13,   21, 22, NA,   31, NA, NA), 3, 3)
  .write_dsg_nc(c(station = 3L, obs = 3L), list(
    .dv("station_id", "station", c(101L, 102L, 103L), type = "NC_INT", cf_role = "timeseries_id"),
    .lon("station", c(10, 11, 12)), .lat("station", c(40, 41, 42)),
    list(name = "time", type = "NC_DOUBLE", dims = c("obs", "station"), data = tm,
         atts = list(units = "days since 2000-01-01", standard_name = "time", `_FillValue` = -999)),
    .dv("temp", c("obs", "station"), temp, coordinates = "time lat lon", `_FillValue` = -999)
  ), "timeSeries")
}

# timeSeries, contiguous ragged: 3 stations with 2, 3, 1 observations
.dsg_ts_contiguous <- function(feature_type = "timeSeries") {
  .write_dsg_nc(c(station = 3L, obs = 6L), list(
    .dv("station_id", "station", c("A", "B", "C"), type = "NC_STRING", cf_role = "timeseries_id"),
    .lon("station", c(10, 11, 12)), .lat("station", c(40, 41, 42)),
    .dv("elev", "station", c(100, 200, 300), units = "m"),
    .dv("row_size", "station", c(2L, 3L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .tm("obs", c(1, 2, 1, 2, 3, 7)),
    .dv("temp", "obs", c(11, 12, 21, 22, 23, 31), coordinates = "time lat lon"),
    .dv("rh", "obs", c(50, 51, 60, 61, 62, 70), coordinates = "time lat lon")
  ), feature_type)
}

# timeSeries, contiguous ragged, with a variety of netCDF data types, packed
# data, missing values and a valid range: 2 stations, 5 observations. Packed
# value -999 in "temp" is missing, as is the value 150 in "rh" which is outside
# its valid range. Unsigned 32-bit integers are read as double.
.dsg_ts_encoded <- function() {
  .write_dsg_nc(c(station = 2L, obs = 5L), list(
    .dv("station_id", "station", c("A", "B"), type = "NC_STRING", cf_role = "timeseries_id"),
    .dv("lon", "station", c(10.5, 11.5), type = "NC_FLOAT", units = "degrees_east", standard_name = "longitude"),
    .dv("lat", "station", c(40.5, 41.5), type = "NC_FLOAT", units = "degrees_north", standard_name = "latitude"),
    .dv("flag", "station", c(1L, 2L), type = "NC_BYTE", `_FillValue` = -127L, long_name = "Station flag"),
    .dv("row_size", "station", c(3L, 2L), type = "NC_INT", sample_dimension = "obs", long_name = "Observations"),
    .dv("time", "obs", c(1L, 2L, 3L, 1L, 2L), type = "NC_INT", units = "days since 2000-01-01",
        calendar = "noleap", standard_name = "time", axis = "T"),
    .dv("temp", "obs", c(105L, 110L, -999L, 200L, 210L), type = "NC_SHORT",
        scale_factor = structure(0.1, nc_type = "NC_FLOAT"), add_offset = structure(0, nc_type = "NC_FLOAT"),
        `_FillValue` = -999L, units = "degC", description = "Air temperature", coordinates = "time lat lon"),
    .dv("rh", "obs", c(50, 60, 70, 80, 150), type = "NC_FLOAT", valid_min = 0, valid_max = 100,
        `_FillValue` = -1, units = "%", `_ChunkSizes` = 5L, coordinates = "time lat lon"),
    .dv("n", "obs", c(1, 2, 3, 4, 5), type = "NC_UINT", coordinates = "time lat lon"),
    .dv("q", "obs", 1:5, type = "NC_USHORT", coordinates = "time lat lon")
  ), "timeSeries")
}

# timeSeries, indexed ragged: 3 stations, 6 observations in time order
.dsg_ts_indexed <- function() {
  .write_dsg_nc(c(station = 3L, obs = 6L), list(
    .dv("station_id", "station", c("A", "B", "C"), type = "NC_STRING", cf_role = "timeseries_id"),
    .lon("station", c(10, 11, 12)), .lat("station", c(40, 41, 42)),
    .dv("stationIndex", "obs", c(0L, 1L, 2L, 0L, 1L, 1L), type = "NC_INT", instance_dimension = "station"),
    .tm("obs", c(1, 1, 7, 2, 2, 3)),
    .dv("temp", "obs", c(11, 21, 31, 12, 22, 23), coordinates = "time lat lon")
  ), "timeSeries")
}

# A single timeSeries: the instance variables are scalars
.dsg_ts_single <- function() {
  .write_dsg_nc(c(time = 3L), list(
    .dv("station_id", NULL, "X1", type = "NC_STRING", cf_role = "timeseries_id"),
    .lon(NULL, 10), .lat(NULL, 40),
    .tm("time", c(1, 2, 3)),
    .dv("temp", "time", c(1.5, 2.5, 3.5), coordinates = "time lat lon")
  ), "timeSeries")
}

# trajectory, contiguous ragged: 2 trajectories with 3 and 2 points
.dsg_traj_contiguous <- function() {
  .write_dsg_nc(c(trajectory = 2L, obs = 5L), list(
    .dv("trajectory_id", "trajectory", c("t1", "t2"), type = "NC_STRING", cf_role = "trajectory_id"),
    .dv("row_size", "trajectory", c(3L, 2L), type = "NC_INT", sample_dimension = "obs"),
    .tm("obs", c(1, 2, 3, 1, 2)), .lon("obs", c(10, 10.1, 10.2, 20, 20.1)), .lat("obs", c(40, 40.1, 40.2, 50, 50.1)),
    .dv("temp", "obs", c(1, 2, 3, 4, 5), coordinates = "time lat lon")
  ), "trajectory")
}

# profile, contiguous ragged: 2 profiles with 3 and 2 levels
.dsg_profile_contiguous <- function() {
  .write_dsg_nc(c(profile = 2L, obs = 5L), list(
    .dv("profile_id", "profile", c(7L, 8L), type = "NC_INT", cf_role = "profile_id"),
    .tm("profile", c(1, 2)), .lon("profile", c(10, 11)), .lat("profile", c(40, 41)),
    .dv("row_size", "profile", c(3L, 2L), type = "NC_INT", sample_dimension = "obs"),
    .z("obs", c(0, 10, 20, 0, 10)),
    .dv("temp", "obs", c(15, 14, 13, 16, 15), coordinates = "time lat lon z")
  ), "profile")
}

# timeSeriesProfile, ragged: obs -> profile by count, profile -> station by index
.dsg_tsp_ragged <- function() {
  .write_dsg_nc(c(station = 2L, profile = 3L, obs = 7L), list(
    .dv("station_id", "station", c("S1", "S2"), type = "NC_STRING", cf_role = "timeseries_id"),
    .lon("station", c(10, 11)), .lat("station", c(40, 41)),
    .dv("profile_id", "profile", c(1L, 2L, 3L), type = "NC_INT", cf_role = "profile_id"),
    .tm("profile", c(1, 1, 2)),
    .dv("station_index", "profile", c(0L, 1L, 0L), type = "NC_INT", instance_dimension = "station"),
    .dv("row_size", "profile", c(2L, 3L, 2L), type = "NC_INT", sample_dimension = "obs"),
    .z("obs", c(0, 10, 0, 10, 20, 0, 10)),
    .dv("temp", "obs", c(1, 2, 3, 4, 5, 6, 7), coordinates = "time lat lon z")
  ), "timeSeriesProfile")
}

# timeSeriesProfile, orthogonal multidimensional: 2 stations x 2 profiles x 3 z
.dsg_tsp_orthogonal <- function() {
  .write_dsg_nc(c(station = 2L, profile = 2L, z = 3L), list(
    .dv("station_id", "station", c(1L, 2L), type = "NC_INT", cf_role = "timeseries_id"),
    .lon("station", c(10, 11)), .lat("station", c(40, 41)),
    .tm(c("profile", "station"), matrix(c(1, 2, 1, 2), 2, 2)),
    .z("z", c(0, 10, 20)),
    .dv("temp", c("z", "profile", "station"), array(1:12, c(3, 2, 2)), coordinates = "time lat lon z")
  ), "timeSeriesProfile")
}

# trajectoryProfile, ragged: obs -> profile by count, profile -> trajectory by index
.dsg_trajprof_ragged <- function() {
  .write_dsg_nc(c(trajectory = 1L, profile = 2L, obs = 4L), list(
    .dv("trajectory_id", "trajectory", "glider1", type = "NC_STRING", cf_role = "trajectory_id"),
    .dv("profile_id", "profile", c(1L, 2L), type = "NC_INT", cf_role = "profile_id"),
    .tm("profile", c(1, 2)), .lon("profile", c(10, 10.5)), .lat("profile", c(40, 40.5)),
    .dv("traj_index", "profile", c(0L, 0L), type = "NC_INT", instance_dimension = "trajectory"),
    .dv("row_size", "profile", c(2L, 2L), type = "NC_INT", sample_dimension = "obs"),
    .z("obs", c(0, 5, 0, 5)),
    .dv("temp", "obs", c(10, 9, 11, 10), coordinates = "time lat lon z")
  ), "trajectoryProfile")
}

# point with coordinates of various kinds, for axis detection: `h` and `pres`
# both resolve to axis Z, `alt` has no axis and only missing values, `t` has
# time units that CFtime cannot interpret
.dsg_point_axes <- function() {
  .write_dsg_nc(c(obs = 3L), list(
    .dv("t", "obs", c(1, 2, 3), units = "seconds", axis = "T"),
    .dv("h", "obs", c(1, 2, 3), standard_name = "height"),
    .dv("pres", "obs", c(5, 6, 7), positive = "down"),
    .dv("alt", "obs", c(-9, -9, -9), `_FillValue` = -9),
    .dv("temp", "obs", c(1, 2, 3), coordinates = "t h pres alt")
  ), "point")
}

# The internal level table of a collection: dimension, rows, link
# (storage representation), identifier, coordinates and variables per level.
.lv <- function(fc) .private(fc)$level_table()

# timeSeries with two collections: two stations with 3 observations in a
# contiguous ragged array, and two buoys with 4 observations in an indexed
# ragged array
.dsg_ts_two <- function() {
  .write_dsg_nc(c(station = 2L, obs = 3L, buoy = 2L, bobs = 4L), list(
    .dv("station_id", "station", c("A", "B"), type = "NC_STRING", cf_role = "timeseries_id"),
    .lon("station", c(10, 11)), .lat("station", c(40, 41)),
    .dv("row_size", "station", c(2L, 1L), type = "NC_INT", sample_dimension = "obs"),
    .tm("obs", c(1, 2, 1)),
    .dv("temp", "obs", c(11, 12, 21), coordinates = "time lat lon"),
    .dv("buoy_id", "buoy", c("X", "Y"), type = "NC_STRING", cf_role = "timeseries_id"),
    .dv("blon", "buoy", c(-20, -21), units = "degrees_east", standard_name = "longitude"),
    .dv("blat", "buoy", c(30, 31), units = "degrees_north", standard_name = "latitude"),
    .dv("buoy_index", "bobs", c(0L, 1L, 0L, 1L), type = "NC_INT", instance_dimension = "buoy"),
    .dv("btime", "bobs", c(1, 1, 2, 2), units = "days since 2000-01-01", standard_name = "time"),
    .dv("wave", "bobs", c(1.1, 2.1, 1.2, 2.2), coordinates = "btime blat blon")
  ), "timeSeries")
}

# trajectory with two collections, each a single trajectory with scalar
# instance variables that are referenced from the coordinates attribute
.dsg_traj_two_single <- function() {
  .write_dsg_nc(c(obs1 = 3L, obs2 = 2L), list(
    .dv("traj1", NULL, "glider-1", type = "NC_STRING", cf_role = "trajectory_id"),
    .dv("time1", "obs1", c(1, 2, 3), units = "days since 2000-01-01", standard_name = "time"),
    .dv("temp1", "obs1", c(11, 12, 13), coordinates = "time1 traj1"),
    .dv("traj2", NULL, "glider-2", type = "NC_STRING", cf_role = "trajectory_id"),
    .dv("time2", "obs2", c(1, 2), units = "days since 2000-01-01", standard_name = "time"),
    .dv("temp2", "obs2", c(21, 22), coordinates = "time2 traj2")
  ), "trajectory")
}

# Write feature collection `fc` to a new Zarr store on disk with
# `write_zarr()` and return the table, opened from the store.
.zarr_table <- function(fc) {
  fn <- tempfile(fileext = ".zarr")
  fc$write_zarr(zarr::create_zarr(fn)$root)
  zarr.conventions::zarr_table$new(zarr::open_zarr(fn)$get_node(paste0("/", fc$name)))
}

# The attributes of column `nm` of table `tbl`, without those of the `table`
# convention.
.col_atts <- function(tbl, nm) {
  # The CF attributes of a column, without the properties of the table convention
  atts <- tbl$column_node(nm)$attributes
  atts[names(atts) != "zarr_conventions" & !startsWith(names(atts), "table:")]
}
