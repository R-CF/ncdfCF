# Export of parametric vertical axes to Zarr with the `cs` convention.
skip_if_not_installed("geozarr")

# A file with data variable "v" on axes x (2), y (2), lev (4) and time (2). `lev`
# has the attributes `atts` and values `values`, `terms` is a list of variables
# for .write_nc(). Returns the file name.
.write_param <- function(sn, ft, values, terms, atts = list(), v_dims = c("x", "y", "lev", "time"), v_atts = list()) {
  dims <- c(x = 2L, y = 2L, lev = 4L, time = 2L, nv = 2L, xu = 2L)
  .write_nc(dims, c(list(
    list(name = "x", type = "NC_DOUBLE", dims = "x", data = c(10, 20), atts = list(units = "km", axis = "X")),
    list(name = "y", type = "NC_DOUBLE", dims = "y", data = c(40, 50), atts = list(units = "km", axis = "Y")),
    list(name = "time", type = "NC_DOUBLE", dims = "time", data = c(0, 1), atts = list(units = "days since 2000-01-01")),
    list(name = "lev", type = "NC_DOUBLE", dims = "lev", data = values,
         atts = c(list(standard_name = sn, axis = "Z", formula_terms = ft), atts)),
    list(name = "v", type = "NC_FLOAT", dims = v_dims, data = array(1:32, dims[v_dims]), atts = v_atts)), terms))
}
.lev_term <- function(name, data, ...) list(name = name, type = "NC_DOUBLE", dims = "lev", data = data, atts = list(...))
.scalar_term <- function(name, data, ...) list(name = name, type = "NC_DOUBLE", dims = NULL, data = data, atts = list(...))
.xy_term <- function(name, data, ...) list(name = name, type = "NC_DOUBLE", dims = c("x", "y"), data = matrix(data, 2, 2), atts = list(...))
.xyt_term <- function(name, data, ...) list(name = name, type = "NC_DOUBLE", dims = c("x", "y", "time"), data = array(data, c(2, 2, 2)), atts = list(...))
.bnds_term <- function(name, data, ...) list(name = name, type = "NC_DOUBLE", dims = c("nv", "lev"), data = data, atts = list(...))

# Export the file and return array "v", from a store that is opened anew
.export <- function(fn, name = "v") {
  loc <- tempfile(fileext = ".zarr")
  open_ncdf(fn)$zarr(loc)
  zarr::open_zarr(loc)[[paste0("/", name)]]
}
.crd <- function(a) a$coordinate_system$axes$lev$coordinates
# Values of the terms, read if external
.vals <- function(p) lapply(p$terms, function(t) if (inherits(t, "zarr_array")) t[] else t)

ps <- 1e5 + 1:8
hybrid_file <- function(form = "a", ..., bnds = FALSE, order = 1:4) {
  a <- c(0.01, 0.05, 0.04, 0)[order]
  b <- c(0, 0.2, 0.6, 1)[order]
  ab <- rbind(c(0, 0.03, 0.05, 0.02), c(0.03, 0.05, 0.02, 0))[, order]
  bb <- rbind(c(0, 0.1, 0.4, 0.8), c(0.1, 0.4, 0.8, 1))[, order]
  a_pa <- form != "a"
  ft <- switch(form, a = "a: hya b: hyb p0: P0 ps: PS", ap = "ap: hya b: hyb ps: PS", `7.3` = "a: hya b: hyb ps: PS p0: P0")
  terms <- list(
    if (a_pa) .lev_term("hya", a * 1e5, units = "Pa") else .lev_term("hya", a),
    .lev_term("hyb", b), .scalar_term("P0", 1000, units = "hPa"), .xyt_term("PS", ps, units = "Pa"))
  if (bnds) terms <- c(terms, list(.bnds_term("lev_bnds", ab + bb, formula_terms = "a: hya_b ap: hya_b b: hyb_b ps: PS"),
                                   .bnds_term("hya_b", if (a_pa) ab * 1e5 else ab), .bnds_term("hyb_b", bb)))
  .write_param("atmosphere_hybrid_sigma_pressure_coordinate", ft, a + b, terms,
               c(list(units = "level", positive = "down"), if (bnds) list(bounds = "lev_bnds")), ...)
}

# Atmosphere, pressure ----------------------------------------------------------

test_that("hybrid sigma-pressure with a and p0 is exported, converting units", {
  a <- .export(hybrid_file())
  p <- a$parametric()
  expect_identical(p$formula, "atmosphere_hybrid_sigma_pressure_coordinate")
  expect_identical(p$unit, "Pa") # that of PS, the largest term
  expect_null(p$id)
  v <- .vals(p)
  expect_equal(v$p0, 1e5) # was in hPa
  expect_equal(v$a, c(0.01, 0.05, 0.04, 0))
  expect_equal(as.vector(v$ps), ps)
})

test_that("hybrid sigma-pressure has fixed coordinate values", {
  crd <- .crd(.export(hybrid_file()))
  expect_equal(crd$values, 0:3)
  expect_identical(crd$unit, "1")
  expect_null(crd$bounds)
})

test_that("the direction of hybrid levels is that of the level index", {
  expect_identical(.crd(.export(hybrid_file()))$direction, "DOWN")
  expect_identical(.crd(.export(hybrid_file(order = 4:1)))$direction, "UP")
  expect_identical(.crd(.export(hybrid_file("ap", order = 4:1)))$direction, "UP")
})

test_that("hybrid sigma-pressure with ap is exported without p0", {
  p <- .export(hybrid_file("ap"))$parametric()
  expect_named(p$terms, c("ap", "b", "ps"))
  expect_equal(.vals(p)$ap, c(1000, 5000, 4000, 0))
})

test_that("term a in units of pressure is exported as ap", {
  p <- .export(hybrid_file("7.3"))$parametric()
  expect_named(p$terms, c("ap", "b", "ps"))
  expect_equal(.vals(p)$ap, c(1000, 5000, 4000, 0))
})

test_that("boundary values of hybrid levels are exported in the order of the index", {
  for (form in c("a", "ap")) {
    f <- if (form == "a") 1 else 1e5
    a <- .export(hybrid_file(form, bnds = TRUE))
    expect_equal(.crd(a)$bounds_raw, c(-0.5, 0.5))
    p <- a$parametric()
    expect_equal(p$boundaries[[form]][], rbind(c(0, 0.03, 0.05, 0.02), c(0.03, 0.05, 0.02, 0)) * f)
    # From the surface up the previous level is at a higher pressure
    p <- .export(hybrid_file(form, bnds = TRUE, order = 4:1))$parametric()
    expect_equal(p$boundaries$b[], rbind(c(1, 0.8, 0.4, 0.1), c(0.8, 0.4, 0.1, 0)))
  }
})

test_that("the pressure computed from the export agrees with parametric_coordinates", {
  fn <- hybrid_file()
  expected <- open_ncdf(fn)[["lev"]]
  # Not from this file: `parametric_coordinates` does not convert units, so compute it
  v <- .vals(.export(fn)$parametric())
  pres <- outer(v$ps, v$b) + rep(v$a * v$p0, each = 8L)
  expect_equal(pres[2, 1, 2, 3], 0.04 * 1e5 + 0.6 * ps[6])
  expect_true(expected$is_parametric)
})

test_that("sigma coordinates are exported, with terms that are not on file as 0", {
  fn <- .write_param("atmosphere_sigma_coordinate", "sigma: lev ps: PS ptop: PTOP", c(0.1, 0.4, 0.8, 0.9),
                     list(.xyt_term("PS", ps, units = "Pascals")))
  a <- .export(fn)
  expect_equal(.crd(a)$values, c(0.1, 0.4, 0.8, 0.9))
  expect_identical(.crd(a)$direction, "DOWN")
  expect_identical(.crd(a)$unit, "1")
  p <- a$parametric()
  expect_identical(p$unit, "Pa")
  expect_equal(p$terms$ptop, 0)
})

test_that("natural log pressure coordinates are exported", {
  a <- .export(.write_param("atmosphere_ln_pressure_coordinate", "p0: P0 lev: lev", c(0, 1, 2, 3),
                            list(.scalar_term("P0", 1000, units = "millibars"))))
  expect_equal(.crd(a)$raw, c(0, 1)) # regular
  expect_identical(.crd(a)$direction, "UP")
  p <- a$parametric()
  expect_identical(p$unit, "mbar")
  expect_equal(p$terms$p0, 1000)
})

test_that("hybrid sigma log-pressure coordinates are exported", {
  a <- .export(.write_param("atmosphere_hybrid_sigma_ln_pressure_coordinate", "eta: lev b: B p0: P0 ps: PS",
                            c(0.1, 0.3, 0.8, 1), list(.lev_term("B", c(0, 0.2, 0.9, 1)), .scalar_term("P0", 1e5, units = "Pa"),
                                                      .xyt_term("PS", ps, units = "Pa"))))
  expect_equal(.vals(a$parametric())$b, c(0, 0.2, 0.9, 1))
})

# Atmosphere, height ------------------------------------------------------------

height_file <- function(...)
  .write_param("atmosphere_hybrid_height_coordinate", "a: lev b: B orog: OROG", c(0.02, 0.1, 0.5, 2),
    list(.lev_term("B", c(1, 0.8, 0.3, 0), bounds = "B_b"),
         .xy_term("OROG", c(0, 100, 200, 300), units = "m", standard_name = "surface_altitude"),
         .bnds_term("lev_bnds", rbind(c(0, 0.05, 0.3, 1), c(0.05, 0.3, 1, 3))),
         .bnds_term("B_b", rbind(c(1, 0.9, 0.5, 0.1), c(0.9, 0.5, 0.1, 0)))),
    list(units = "km", bounds = "lev_bnds"), ...)

test_that("hybrid height coordinates are converted to the unit of the terms", {
  a <- .export(height_file())
  expect_equal(.crd(a)$values, c(20, 100, 500, 2000))
  expect_identical(.crd(a)$unit, "m")
  expect_equal(.crd(a)$bounds[2, ], c(50, 300, 1000, 3000))
  expect_equal(a$parametric()$boundaries$b[][1, ], c(1, 0.9, 0.5, 0.1))
})

test_that("a surface altitude gives an unspecified geoid", {
  id <- .export(height_file())$parametric()$id
  expect_identical(id$code, "")
  expect_match(id$wkt2, 'VDATUM["Unspecified geoid"]', fixed = TRUE)
})

test_that("SLEVE coordinates hold term a", {
  a <- .export(.write_param("atmosphere_sleve_coordinate", "a: A b1: B1 b2: B2 ztop: TOP zsurf1: S1 zsurf2: S2", 1:4,
    list(.lev_term("A", c(0, 0.1, 0.5, 1)), .lev_term("B1", c(1, 0.7, 0.2, 0)), .lev_term("B2", c(1, 0.5, 0.1, 0)),
         .scalar_term("TOP", 20, units = "km"), .xy_term("S1", 1:4 * 100, units = "m"), .xy_term("S2", 1:4, units = "m"))))
  expect_equal(.crd(a)$values, c(0, 0.1, 0.5, 1))
  p <- a$parametric()
  expect_equal(p$terms$ztop, 20000)
  expect_named(p$terms, c("b1", "b2", "ztop", "zsurf1", "zsurf2"))
})

# Ocean -------------------------------------------------------------------------

s <- c(-0.9, -0.6, -0.2, 0)
ocean_file <- function(sn, ft, extra = list(), depth_name = "sea_floor_depth_below_geoid", eta_unit = "m", ...) {
  .write_param(sn, ft, s, c(list(
    .xyt_term("zeta", 1:8 / 10, units = eta_unit), .xy_term("h", c(50, 60, 70, 80), units = "meter", standard_name = depth_name),
    .scalar_term("hc", 10)), extra), ...)
}

test_that("ocean sigma coordinates are exported", {
  a <- .export(ocean_file("ocean_sigma_coordinate", "sigma: lev eta: zeta depth: h"))
  expect_equal(.crd(a)$values, s)
  p <- a$parametric()
  expect_identical(p$unit, "m")
  expect_equal(.vals(p)$depth, matrix(c(50, 60, 70, 80), 2, 2))
})

test_that("ocean s-coordinates are exported for all forms", {
  cs <- list(.lev_term("Cs", c(-0.95, -0.5, -0.1, 0)))
  p <- .export(ocean_file("ocean_s_coordinate", "s: lev eta: zeta depth: h a: A b: B depth_c: hc",
                          list(.scalar_term("A", 5), .scalar_term("B", 0.4))))$parametric()
  expect_equal(p$terms$a, 5)
  for (g in 1:2) {
    p <- .export(ocean_file(paste0("ocean_s_coordinate_g", g), "s: lev c: Cs eta: zeta depth: h depth_c: hc", cs))$parametric()
    expect_equal(p$terms$C, c(-0.95, -0.5, -0.1, 0)) # term names are case-insensitive in CF
    expect_equal(p$terms$depth_c, 10)
  }
})

test_that("a large term is converted when it is not in the unit of the definition", {
  p <- .export(ocean_file("ocean_sigma_coordinate", "sigma: lev eta: zeta depth: h", eta_unit = "cm"))$parametric()
  expect_identical(p$unit, "cm")
  expect_equal(.vals(p)$depth[1, 1], 5000)
  expect_match(p$id$wkt2, 'LENGTHUNIT["centimetre",0.01]', fixed = TRUE)
})

test_that("ocean sigma over z coordinates combine sigma and zlev", {
  fn <- .write_param("ocean_sigma_z_coordinate", "sigma: S eta: zeta depth: h depth_c: hc zlev: Z", c(-2, -8, -20, -50),
    list(.lev_term("S", c(-0.2, -0.8, NA, NA)), .lev_term("Z", c(NA, NA, -20, -50), units = "m"),
         .xyt_term("zeta", 1:8 / 10, units = "m"), .xy_term("h", c(50, 60, 70, 80), units = "m"), .scalar_term("hc", 10, units = "m"),
         .bnds_term("lev_bnds", matrix(0, 2, 4), formula_terms = "sigma: S_b zlev: Z_b"),
         .bnds_term("S_b", rbind(c(0, -0.5, NA, NA), c(-0.5, -1, NA, NA))),
         .bnds_term("Z_b", rbind(c(NA, NA, -10, -30), c(NA, NA, -30, -70)))),
    list(units = "m", bounds = "lev_bnds"))
  a <- suppressWarnings(.export(fn))
  expect_equal(.crd(a)$values, c(-2, -8, -20, -50))
  expect_identical(.crd(a)$unit, "m")
  expect_equal(.crd(a)$bounds, rbind(c(-5, -10, -30, -70), c(0, -5, -10, -30)))
  p <- a$parametric()
  expect_equal(p$terms$nsigma, 2)
  expect_named(p$terms, c("eta", "depth", "depth_c", "nsigma"))
})

sigma_z_file <- function(z = c(NA, NA, -20, -50), hc = 10, ft = "sigma: S eta: zeta depth: h depth_c: hc zlev: Z")
  .write_param("ocean_sigma_z_coordinate", ft, c(-2, -8, -20, -50),
    c(list(.lev_term("S", c(-0.2, -0.8, NA, NA)), .scalar_term("ns", 2),
           .xy_term("h", c(50, 60, 70, 80), units = "m"), .scalar_term("hc", hc, units = "m")),
      if (!is.null(z)) list(.lev_term("Z", z, units = "m"))), list(units = "m"))

test_that("ocean sigma over z coordinates use nsigma if it is given", {
  a <- .export(sigma_z_file(ft = "sigma: S eta: zeta depth: h depth_c: hc nsigma: ns zlev: Z"))
  expect_equal(.crd(a)$values, c(-2, -8, -20, -50))
})

test_that("ocean sigma over z coordinates are checked", {
  expect_warning(.export(sigma_z_file(z = c(NA, NA, -5, -50))), 'below "depth_c"')
  expect_warning(.export(sigma_z_file(hc = 0)), "single positive value")
  expect_warning(.export(sigma_z_file(z = NULL)), 'no data for term "zlev"')
})

# Vertical CRS ------------------------------------------------------------------

test_that(".wkt2_heights() uses the surface in the standard names", {
  f <- function(...) .wkt2_heights(c(...), "m")
  expect_match(f(NA, "sea_floor_depth")$wkt2, 'VDATUM["Unspecified vertical datum"]', fixed = TRUE)
  expect_match(f("height_above_geopotential_datum")$wkt2, 'VDATUM["Unspecified geopotential datum"]', fixed = TRUE)
  expect_identical(f("sea_floor_depth_below_mean_sea_level")$code, "EPSG:5714")
  expect_match(.wkt2_heights("height_above_mean_sea_level", "km")$wkt2, 'VDATUM["Mean Sea Level"]', fixed = TRUE)
  expect_null(f("sea_floor_depth_below_reference_ellipsoid"))
})

test_that(".wkt2_heights() uses the datum in the grid mapping", {
  gm <- function(...) { a <- list(...); list(attribute = function(nm) a[[nm]] %||% NA_character_) }
  expect_identical(.wkt2_heights("altitude", "m", gm(geoid_name = "EGM2008"))$code, "EPSG:3855")
  expect_match(.wkt2_heights("altitude", "m", gm(geoid_name = "My geoid"))$wkt2, 'VDATUM["My geoid"]', fixed = TRUE)
  expect_identical(.wkt2_heights("height_above_geopotential_datum", "m",
                                 gm(geopotential_datum_name = "Normaal Amsterdams Peil"))$code, "EPSG:5709")
  v <- 'VERTCRS["a [b]",VDATUM["d"],CS[vertical,1],AXIS["up",up],LENGTHUNIT["metre",1]]'
  expect_identical(.wkt2_heights(NA, "m", gm(crs_wkt = paste0('COMPOUNDCRS["c",GEOGCRS["g"],', v, ']')))$wkt2, v)
})

test_that(".wkt2_component() extracts a component CRS", {
  expect_identical(.wkt2_component('COMPOUNDCRS["c",PROJCRS["p",BASEGEOGCRS["g"]],VERTCRS["v"]]', c("GEOGCRS", "PROJCRS")),
                   'PROJCRS["p",BASEGEOGCRS["g"]]')
  expect_identical(.wkt2_component('GEOGCRS["g"]', "VERTCRS"), "")
  expect_identical(.wkt2_component('VERTCRS["v"', "VERTCRS"), "")
})

test_that("the CRS of the array has no vertical component", {
  crs_var <- function(...) list(list(name = "crs", type = "NC_INT", dims = NULL, data = 1L, atts = list(...)))
  file <- function(crs) {
    fn <- .write_param("atmosphere_sigma_coordinate", "sigma: lev ps: PS", c(0.1, 0.4, 0.8, 0.9),
                       c(list(.xyt_term("PS", ps, units = "Pa")), crs), v_atts = list(grid_mapping = "crs"))
    fn
  }
  a <- .export(file(crs_var(grid_mapping_name = "latitude_longitude",
                            crs_wkt = 'COMPOUNDCRS["c",GEOGCRS["g",DATUM["d"]],VERTCRS["v"]]')))
  expect_identical(a$metadata$attributes$cs$id$`proj:wkt2`, 'GEOGCRS["g",DATUM["d"]]')
})

# Exceptions --------------------------------------------------------------------

test_that("an axis that cannot be exported is written with plain values and a warning", {
  fn <- .write_param("ocean_double_sigma_coordinate", "sigma: lev depth: h", c(0, 0.5, 1.2, 2), list(.xy_term("h", 1:4, units = "m")))
  expect_warning(a <- .export(fn), '"lev" of data variable "v".*"ocean_double_sigma_coordinate" is not supported')
  expect_null(a$parametric())
  expect_equal(.crd(a)$values, c(0, 0.5, 1.2, 2))
  expect_equal(as.vector(a[]), 1:32)
})

test_that("essential terms must have data", {
  expect_warning(.export(.write_param("atmosphere_sigma_coordinate", "sigma: lev ps: PS", 1:4 / 5, list())), 'no data for term "ps"')
  expect_warning(.export(.write_param("atmosphere_sigma_coordinate", "ps: PS", 1:4 / 5, list(.xyt_term("PS", ps, units = "Pa")))),
                 'no data for term "sigma"')
})

test_that("terms must have the axes of the data variable", {
  fn <- .write_param("atmosphere_sigma_coordinate", "sigma: lev ps: PS", 1:4 / 5, list(.xyt_term("PS", ps, units = "Pa")),
                     v_dims = c("xu", "y", "lev", "time"))
  expect_warning(.export(fn), '"ps" does not have the axes')
})

test_that("units must be known", {
  file <- function(...) .write_param("atmosphere_sigma_coordinate", "sigma: lev ps: PS", 1:4 / 5, list(.xyt_term("PS", ps, ...)))
  expect_warning(.export(file(units = "furlong")), 'unsupported unit "furlong"')
  expect_warning(.export(file()), "none of the terms has a unit")
})

test_that("heights above an ellipsoid and coordinates that are not monotonic are not exported", {
  expect_warning(.export(ocean_file("ocean_sigma_coordinate", "sigma: lev eta: zeta depth: h",
                                    depth_name = "sea_floor_depth_below_reference_ellipsoid")), "ellipsoid")
  fn <- .write_param("atmosphere_sleve_coordinate", "a: A ztop: TOP", 1:4,
                     list(.lev_term("A", c(0, 0.5, 0.1, 1)), .scalar_term("TOP", 20, units = "km")))
  expect_warning(.export(fn), "not monotonic")
})

test_that("a term is not taken from an unrelated Zarr array", {
  z <- zarr::create_zarr()
  z$add_group("/", "coordinates")
  zarr::as_zarr(1:3, name = "PS", location = z[["/coordinates"]])
  expect_warning(open_ncdf(hybrid_file())$zarr(z), 'different Zarr array "PS"')
})

# Large and subset axes ---------------------------------------------------------

test_that("terms, coordinates and boundaries of a long axis are external and shared", {
  n <- 40L
  sig <- ((1:n) / n)^2
  fn <- .write_nc(c(x = 2L, y = 2L, lev = n), list(
    list(name = "x", type = "NC_DOUBLE", dims = "x", data = 1:2, atts = list(axis = "X")),
    list(name = "y", type = "NC_DOUBLE", dims = "y", data = 1:2, atts = list(axis = "Y")),
    list(name = "lev", type = "NC_DOUBLE", dims = "lev", data = sig,
         atts = list(standard_name = "atmosphere_hybrid_sigma_ln_pressure_coordinate", formula_terms = "eta: lev b: B p0: P0 ps: PS")),
    .lev_term("B", sig, long_name = "exponent"), .scalar_term("P0", 1e5, units = "Pa"), .xy_term("PS", ps[1:4], units = "Pa"),
    list(name = "v", type = "NC_FLOAT", dims = c("x", "y", "lev"), data = array(1, c(2, 2, n))),
    list(name = "w", type = "NC_FLOAT", dims = c("x", "y", "lev"), data = array(2, c(2, 2, n)))))
  a <- .export(fn)
  expect_equal(.crd(a)$values, sig)
  b <- a$parametric()$terms$b
  expect_s3_class(b, "zarr_array")
  expect_equal(b[], sig)
  expect_identical(b$attribute("long_name"), "exponent")
  expect_equal(.export(fn, "w")$parametric()$terms$ps[], matrix(ps[1:4], 2, 2))
})

test_that("a subset is exported with its terms and boundaries", {
  v <- open_ncdf(hybrid_file("ap", bnds = TRUE))[["v"]]$subset(x = 20, lev = c(0.24, 0.65))
  z <- zarr::create_zarr()
  z$add_group("/", "ext")
  v$write_zarr(z[["/"]], "../ext")
  p <- z[["/v"]]$parametric()
  expect_equal(.vals(p)$ap, c(5000, 4000))
  expect_equal(as.vector(.vals(p)$ps), ps[c(2, 4, 6, 8)])
  expect_equal(p$boundaries$b[], rbind(c(0.1, 0.4), c(0.4, 0.8)))
})

test_that("a formula term with values has data", {
  ax <- makeAxis("n", values = 1:3, group = CFGroup$new("", NULL))
  t <- CFVerticalParametricTerm$new("t", NULL, axes = list(n = ax), values = c(5, 6, 7))
  expect_true(t$has_data)
  expect_equal(as.vector(t$values), c(5, 6, 7))
})

test_that("a vertical axis without units is written with unit 1", {
  fn <- .write_param("my_levels", "a: lev", c(1, 2, 5, 9), list(), list(positive = "up"))
  expect_warning(a <- .export(fn), "not supported")
  expect_identical(.crd(a)$unit, "1")
})

# Reading and exporting the terms -----------------------------------------------

test_that("an axis with formula terms that is not a vertical axis can be read", {
  ax <- open_ncdf(.write_param("my_levels", "a: lev", c(1, 2, 5, 9), list()))[["lev"]]
  expect_false(ax$is_parametric)
})

test_that("boundary variables of formula terms are not data variables", {
  expect_false(any(c("hya_b", "hyb_b") %in% names(open_ncdf(hybrid_file(bnds = TRUE)))))
  expect_false("B_b" %in% names(open_ncdf(height_file())))
})

test_that("formula terms are written to the external group only", {
  z <- open_ncdf(hybrid_file())$zarr()
  expect_named(z[["/"]]$children, c("v", "coordinates"), ignore.order = TRUE)
  expect_named(z[["/coordinates"]]$children, "PS")
})

test_that("a term is a data variable when no axis is written with its definition", {
  fn <- .write_param("ocean_double_sigma_coordinate", "sigma: lev depth: h", c(0, 0.5, 1.2, 2), list(.xy_term("h", 1:4, units = "m")))
  z <- suppressWarnings(open_ncdf(fn)$zarr())
  expect_equal(as.vector(z[["/h"]][]), 1:4)
})

test_that("all terms are data variables when no axis is written with its definition", {
  fn <- .write_param("hybrid_sigma_pressure", "a: A b: B p0: P0 ps: PS", c(0.1, 0.4, 0.8, 0.9),
                     list(.lev_term("A", 1:4), .lev_term("B", 5:8), .scalar_term("P0", 1000, units = "hPa"),
                          .xyt_term("PS", ps, units = "Pa")), list(positive = "down"))
  z <- NULL
  w <- .warnings_of(z <- open_ncdf(fn)$zarr())
  expect_length(w, 1L) # for the data variable, not for its terms
  expect_equal(z[["/A"]][], 1:4)
  expect_equal(z[["/A"]]$coordinate_system$axes$lev$coordinates$values, c(0.1, 0.4, 0.8, 0.9))
  expect_equal(z[["/P0"]][], 1000) # scalar: a plain Zarr array
  expect_identical(z[["/P0"]]$attribute("units"), "hPa")
  expect_false(inherits(z[["/P0"]], "geozarr_array"))
})

# Boundary values and units, special cases --------------------------------------

test_that("regular coordinates and boundaries are packed", {
  crd <- .crd(.export(.write_param("ocean_sigma_coordinate", "sigma: lev depth: h", c(-0.1, -0.3, -0.5, -0.7),
    list(.xy_term("h", 1:4 * 10, units = "m"), .bnds_term("lev_bnds", rbind(c(0, -0.2, -0.4, -0.6), c(-0.2, -0.4, -0.6, -0.8)))),
    list(bounds = "lev_bnds"))))
  expect_equal(crd$raw, c(-0.1, -0.2))
  expect_equal(crd$bounds_raw, c(-0.1, 0.1))
})

test_that("there are no boundaries when a varying term does not have them", {
  file <- function(b, ...) .write_param("atmosphere_hybrid_height_coordinate", "a: lev b: B orog: OROG", c(20, 100, 500, 2000),
    c(list(.xy_term("OROG", 1:4, units = "m"), .bnds_term("lev_bnds", rbind(c(0, 50, 300, 1000), c(50, 300, 1000, 3000)))), b),
    list(units = "m", bounds = "lev_bnds"))
  for (b in list(list(.lev_term("B", c(1, 0.8, 0.3, 0))), list())) {
    a <- .export(file(b))
    expect_null(.crd(a)$bounds)
    expect_null(a$parametric()$boundaries)
  }
  a <- suppressWarnings(.export(file(list(.lev_term("B", c(1, 0.8, 0.3, 0), bounds = "nope")))))
  expect_null(a$parametric()$boundaries)
})

test_that("a term without a unit has the unit of the definition", {
  p <- .export(.write_param("atmosphere_hybrid_sigma_pressure_coordinate", "ap: AP b: B ps: PS", 1:4,
    list(.lev_term("AP", c(10, 50, 40, 0)), .lev_term("B", c(0, 0.2, 0.6, 1)), .xyt_term("PS", ps / 100, units = "hPa"))))
  expect_equal(p$parametric()$terms$ap, c(10, 50, 40, 0))
  expect_identical(p$parametric()$unit, "hPa")
  expect_identical(.crd(p)$direction, "DOWN")
})

test_that("a converted term has its valid range and type converted", {
  z <- zarr::create_zarr()
  fn <- .write_param("ocean_sigma_coordinate", "sigma: lev depth: h", s,
                     list(list(name = "h", type = "NC_SHORT", dims = c("x", "y"), data = matrix(1:4, 2, 2), atts = list(units = "km"))))
  nc <- RNetCDF::open.nc(fn, write = TRUE)
  RNetCDF::att.put.nc(nc, "h", "valid_range", "NC_SHORT", c(0, 9))
  RNetCDF::close.nc(nc)
  h <- open_ncdf(fn)[["lev"]]$formula_terms$param[[2L]]
  arr <- .write_zarr_term(z[["/"]], "h", h, c("x", "y"), 1000)
  expect_equal(arr[], matrix(1:4 * 1000, 2, 2))
  expect_equal(unlist(arr$attribute("valid_range")), c(0, 9000))
  expect_identical(arr$data_type$data_type, "float64")
  expect_null(.write_zarr_term(z[["/"]], "h", h, c("x", "y"), 1000)) # written once
})

test_that("a constructed CRS has no vertical component with a parametric axis", {
  fn <- .write_param("ocean_sigma_coordinate", "sigma: lev depth: h", s,
    list(.xy_term("h", 1:4, units = "m", standard_name = "sea_floor_depth_below_geoid"),
         list(name = "crs", type = "NC_INT", dims = NULL, data = 1L,
              atts = list(grid_mapping_name = "rotated_latitude_longitude", geoid_name = "EGM2008"))),
    v_atts = list(grid_mapping = "crs"))
  nc <- RNetCDF::open.nc(fn, write = TRUE)
  for (nm in c("x", "y")) RNetCDF::att.put.nc(nc, nm, "standard_name", "NC_CHAR", paste0("projection_", nm, "_coordinate"))
  RNetCDF::att.put.nc(nc, "crs", "grid_north_pole_latitude", "NC_DOUBLE", 40)
  RNetCDF::att.put.nc(nc, "crs", "grid_north_pole_longitude", "NC_DOUBLE", -160)
  RNetCDF::att.put.nc(nc, "crs", "earth_radius", "NC_DOUBLE", 6371229)
  RNetCDF::close.nc(nc)
  a <- .export(fn)
  expect_match(a$metadata$attributes$cs$id$`proj:wkt2`, "^PROJCRS")
  expect_identical(a$parametric()$id$code, "EPSG:3855")
})

# Aggregation -------------------------------------------------------------------

# A file with "v" on ocean s-coordinates, or hybrid sigma-pressure with `hybrid`,
# with the times `t0` and `t0 + 1`, or a scalar time `t0`. Argument `depth` is
# the value of term "depth", `zeta` that of time-dependent term "eta" or "ps" and
# `bnd` half the extent of the boundary values of term "b".
.agg_file <- function(t0, zeta = 1:8 + 10 * t0, depth = 100, formula = "ocean_s_coordinate_g2", hybrid = FALSE,
                      scalar = FALSE, datum = "geoid", eta_unit = "m", depth_type = "NC_DOUBLE", bnd = 0.1) {
  tm <- if (!scalar) "time"
  if (scalar) zeta <- zeta[1:4]
  zdim <- c(2L, 2L, if (!scalar) 2L)
  dims <- c(x = 2L, y = 2L, lev = 4L, nv = 2L, if (!scalar) c(time = 2L))
  b <- c(0, 0.2, 0.6, 1)
  vars <- list(
    list(name = "x", type = "NC_DOUBLE", dims = "x", data = c(10, 20), atts = list(units = "km", axis = "X")),
    list(name = "y", type = "NC_DOUBLE", dims = "y", data = c(40, 50), atts = list(units = "km", axis = "Y")),
    list(name = "time", type = "NC_DOUBLE", dims = tm, data = if (scalar) t0 else t0 + 0:1,
         atts = list(units = "days since 2000-01-01", standard_name = "time", axis = "T")),
    list(name = "v", type = "NC_FLOAT", dims = c("x", "y", "lev", tm), data = array(t0, c(2, 2, 4, if (!scalar) 2)),
         atts = if (scalar) list(coordinates = "time") else list()))
  terms <- if (hybrid) list(
    list(name = "lev", type = "NC_DOUBLE", dims = "lev", data = b + 0.01,
         atts = list(standard_name = "atmosphere_hybrid_sigma_pressure_coordinate", axis = "Z", bounds = "lev_b",
                     formula_terms = "a: A b: B p0: P0 ps: PS")),
    list(name = "lev_b", type = "NC_DOUBLE", dims = c("nv", "lev"), data = rbind(b - 0.1, b + 0.1),
         atts = list(formula_terms = "a: A_b b: B_b p0: P0 ps: PS")),
    .lev_term("A", rep(0.01, 4)), .lev_term("B", b),
    .bnds_term("A_b", matrix(0.01, 2, 4)), .bnds_term("B_b", rbind(b - bnd, b + bnd)),
    .scalar_term("P0", 1000, units = "hPa"),
    list(name = "PS", type = "NC_DOUBLE", dims = c("x", "y", tm), data = array(1e5 + zeta, zdim), atts = list(units = "Pa")))
  else list(
    list(name = "lev", type = "NC_DOUBLE", dims = "lev", data = c(-0.9, -0.5, -0.2, -0.1),
         atts = list(standard_name = formula, axis = "Z", formula_terms = "s: lev C: CS eta: ZETA depth: H depth_c: HC")),
    .lev_term("CS", c(-0.8, -0.3, -0.05, 0)), .scalar_term("HC", 10, units = "m"),
    list(name = "H", type = depth_type, dims = c("x", "y"), data = matrix(depth, 2, 2),
         atts = list(units = "m", standard_name = paste0("sea_floor_depth_below_", datum))),
    list(name = "ZETA", type = "NC_DOUBLE", dims = c("x", "y", tm), data = array(zeta, zdim), atts = list(units = eta_unit)))
  .write_nc(dims, c(vars, terms))
}
.agg <- function(fns, along = NULL, z = zarr::create_zarr(), ...)
  aggregate_geozarr(fns, z, along = along, var = "v", verbose = FALSE, ...)

test_that("terms that vary along the aggregated axis are aggregated", {
  a <- .agg(vapply(c(4, 0, 2), .agg_file, ""))
  p <- a$parametric()
  expect_identical(p$terms$eta$metadata$dimension_names, list("x", "y", "time"))
  expect_equal(p$terms$eta[], array(c(1:8, 1:8 + 20, 1:8 + 40), c(2, 2, 6)))
  expect_equal(p$terms$depth[], matrix(100, 2, 2))
  expect_equal(p$terms$C, c(-0.8, -0.3, -0.05, 0))
  expect_equal(a[][1, 1, 1, ], c(0, 0, 2, 2, 4, 4))
})

test_that("the aggregated definition is that of the exported files", {
  fn <- .agg_file(0)
  p <- .agg(c(fn, .agg_file(2)))$parametric()
  q <- .export(fn)$parametric()
  expect_identical(p[c("formula", "unit", "id")], q[c("formula", "unit", "id")])
  expect_identical(names(p$terms), names(q$terms))
})

test_that("hybrid sigma-pressure levels are aggregated with fixed values and boundaries", {
  a <- .agg(vapply(c(0, 2), .agg_file, "", hybrid = TRUE))
  crd <- .crd(a)
  expect_equal(crd$values, 0:3)
  expect_equal(crd$bounds_raw, c(-0.5, 0.5))
  p <- a$parametric()
  expect_equal(p$boundaries$b[], rbind(c(0, 0.2, 0.6, 1) - 0.1, c(0, 0.2, 0.6, 1) + 0.1))
  expect_equal(p$terms$ps$shape, c(2L, 2L, 4L))
})

test_that("the terms are in the group for external coordinates and survive re-opening", {
  loc <- tempfile(fileext = ".zarr")
  .agg(vapply(c(0, 2), .agg_file, ""), z = zarr::create_zarr(loc), external_coordinates = "ext")
  z <- zarr::open_zarr(loc)
  expect_setequal(names(z[["/ext"]]$children), c("H", "ZETA"))
  expect_equal(z[["/v"]]$parametric()$terms$eta[][, , 3], matrix(21:24, 2, 2))
})

test_that("terms get the new dimension of a scalar axis if they differ", {
  p <- .agg(vapply(c(1, 0), .agg_file, "", scalar = TRUE), "time")$parametric()
  expect_equal(p$terms$eta[], array(c(1:4, 11:14), c(2, 2, 2)))
  expect_identical(p$terms$depth$metadata$dimension_names, list("x", "y"))
})

test_that("a scalar term can get a new dimension", {
  fns <- vapply(c(0, 1), function(t) .write_nc(c(x = 2L, y = 2L, lev = 3L), list(
    list(name = "x", type = "NC_DOUBLE", dims = "x", data = 1:2, atts = list(axis = "X", units = "km")),
    list(name = "y", type = "NC_DOUBLE", dims = "y", data = 1:2, atts = list(axis = "Y", units = "km")),
    list(name = "time", type = "NC_DOUBLE", dims = NULL, data = t, atts = list(units = "days since 2000-01-01", axis = "T")),
    list(name = "lev", type = "NC_DOUBLE", dims = "lev", data = c(-0.9, -0.5, -0.1),
         atts = list(standard_name = "ocean_sigma_coordinate", formula_terms = "sigma: lev eta: E depth: H")),
    .scalar_term("E", t + 1, units = "m"), .xy_term("H", 1:4, units = "m"),
    list(name = "v", type = "NC_FLOAT", dims = c("x", "y", "lev"), data = array(t, c(2, 2, 3)), atts = list(coordinates = "time")))), "")
  expect_equal(as.vector(.agg(fns, "time")$parametric()$terms$eta[]), c(1, 2))
})

test_that("aggregated terms are shared by arrays, and verified", {
  z <- zarr::create_zarr()
  fns <- vapply(c(0, 2), .agg_file, "")
  .agg(fns, z = z)
  expect_no_error(a <- .agg(fns, z = z, name = "w"))
  expect_equal(a$parametric()$terms$eta$shape, c(2L, 2L, 4L))
  expect_error(.agg(c(fns[1L], .agg_file(2, zeta = 1:8)), z = z, name = "u"), "'ZETA' has different values")
  expect_error(.agg(fns[1L], z = z, name = "u"), "different Zarr array 'ZETA' already exists")
})

test_that("a parametric axis cannot be aggregated along", {
  expect_error(.agg(vapply(c(0, 2), .agg_file, ""), "lev"), "'lev' is a parametric vertical axis")
  # Also when it has no definition in the `cs` convention
  expect_error(.agg(.agg_file(0, formula = "ocean_double_sigma_coordinate"), "lev"), "parametric vertical axis")
})

test_that("the definition must be the same in all data variables", {
  f <- .agg_file(0)
  expect_error(suppressWarnings(.agg(c(f, .agg_file(2, formula = "ocean_s_coordinate_g1")))), "a different formula")
  expect_error(.agg(c(f, .agg_file(2, eta_unit = "km"))), "different units")
  expect_error(.agg(c(f, .agg_file(2, datum = "mean_sea_level"))), "a different vertical CRS")
  expect_error(.agg(c(f, .agg_file(2, depth = 101))), "different values for term 'depth'")
  expect_error(.agg(c(f, .agg_file(2, depth_type = "NC_FLOAT"))), "type or shape for term 'depth'")
  expect_error(.agg(c(.agg_file(0, hybrid = TRUE), .agg_file(2, hybrid = TRUE, bnd = 0.2))), "different boundary values")
})

test_that("a definition that cannot be written gives plain values and a warning", {
  fns <- vapply(c(0, 2), .agg_file, "", formula = "ocean_double_sigma_coordinate")
  expect_warning(a <- .agg(fns), "without its parametric definition: formula")
  expect_null(a$parametric())
  expect_equal(.crd(a)$values, c(-0.9, -0.5, -0.2, -0.1))
})

test_that("the axis must be parametric in all data variables", {
  ds <- open_ncdf(.agg_file(2))
  ds[["lev"]]$delete_attribute("formula_terms")
  vars <- list(open_ncdf(.agg_file(0))[["v"]], ds[["v"]])
  expect_warning(a <- aggregate_geozarr(vars, zarr::create_zarr(), verbose = FALSE), "not parametric in all data variables")
  expect_null(a$parametric())
})

test_that("terms can be aggregated along a character axis", {
  fns <- vapply(c("b", "a"), function(m) {
    fn <- .agg_file(0, zeta = if (m == "a") 1:8 else 11:18)
    nc <- RNetCDF::open.nc(fn, write = TRUE)
    RNetCDF::var.def.nc(nc, "member", "NC_STRING", NA)
    RNetCDF::att.put.nc(nc, "member", "standard_name", "NC_CHAR", "realization")
    RNetCDF::var.put.nc(nc, "member", m)
    RNetCDF::att.put.nc(nc, "v", "coordinates", "NC_CHAR", "member")
    RNetCDF::close.nc(nc)
    fn
  }, "")
  eta <- .agg(fns, "member")$parametric()$terms$eta
  expect_equal(eta[], array(c(11:18, 1:8), c(2, 2, 2, 2)))
})
