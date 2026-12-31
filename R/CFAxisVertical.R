# Standard names used for parametric Z axes
Z_parametric_standard_names <-
  c("atmosphere_ln_pressure_coordinate",
    "atmosphere_sigma_coordinate", "atmosphere_hybrid_sigma_pressure_coordinate",
    "atmosphere_hybrid_sigma_ln_pressure_coordinate",
    "atmosphere_hybrid_height_coordinate", "atmosphere_sleve_coordinate",
    "ocean_sigma_coordinate", "ocean_s_coordinate", "ocean_s_coordinate_g1",
    "ocean_s_coordinate_g2", "ocean_sigma_z_coordinate", "ocean_double_sigma_coordinate")

# Parametric formulas in the `cs` convention, for export to Zarr. For each formula:
# * coordinate: name of the CF term that the coordinate values hold. Formulas
#   without this element have special treatment.
# * direction: direction of increasing coordinate values.
# * terms: the other terms with their unit family: "P" pressure, "L" length or
#   "1" dimensionless.
# * varying: names of the terms that vary along the axis.
# The coordinates of "atmosphere_hybrid_height_coordinate" and
# "ocean_sigma_z_coordinate" are a length, all others are dimensionless.
.parametric_formulas <- list(
  atmosphere_ln_pressure_coordinate =
    list(coordinate = "lev", direction = "UP", terms = c(p0 = "P")),
  atmosphere_sigma_coordinate =
    list(coordinate = "sigma", direction = "DOWN", terms = c(ps = "P", ptop = "P")),
  atmosphere_hybrid_sigma_pressure_coordinate =
    list(terms = c(a = "1", b = "1", p0 = "P", ps = "P"), varying = c("a", "b")),
  atmosphere_hybrid_sigma_ln_pressure_coordinate =
    list(coordinate = "eta", direction = "DOWN", terms = c(b = "1", p0 = "P", ps = "P"), varying = "b"),
  atmosphere_hybrid_height_coordinate =
    list(coordinate = "a", direction = "UP", terms = c(b = "1", orog = "L"), varying = "b"),
  atmosphere_sleve_coordinate =
    list(coordinate = "a", direction = "UP", varying = c("b1", "b2"),
         terms = c(b1 = "1", b2 = "1", ztop = "L", zsurf1 = "L", zsurf2 = "L")),
  ocean_sigma_coordinate =
    list(coordinate = "sigma", direction = "UP", terms = c(eta = "L", depth = "L")),
  ocean_s_coordinate =
    list(coordinate = "s", direction = "UP", terms = c(eta = "L", depth = "L", depth_c = "L", a = "1", b = "1")),
  ocean_s_coordinate_g1 =
    list(coordinate = "s", direction = "UP", terms = c(C = "1", eta = "L", depth = "L", depth_c = "L"), varying = "C"),
  ocean_s_coordinate_g2 =
    list(coordinate = "s", direction = "UP", terms = c(C = "1", eta = "L", depth = "L", depth_c = "L"), varying = "C"),
  ocean_sigma_z_coordinate =
    list(direction = "UP", terms = c(eta = "L", depth = "L", depth_c = "L", nsigma = "1"))
)

# Units of pressure and length in terms of Pa and m, and other spellings of them
.parametric_units <- list(P = c(Pa = 1, hPa = 100, mbar = 100, kPa = 1000, dbar = 1e4, bar = 1e5),
                          L = c(m = 1, km = 1000, cm = 0.01))
.parametric_unit_names <- c(pascal = "Pa", hectopascal = "hPa", kilopascal = "kPa", millibar = "mbar", mb = "mbar",
                            decibar = "dbar", meter = "m", metre = "m", kilometer = "km", kilometre = "km",
                            centimeter = "cm", centimetre = "cm")

# The symbol of unit `x` in unit family "P" or "L", or NA if it is not in it.
.parametric_unit <- function(x, family) {
  if (!x %in% names(.parametric_units[[family]]))
    x <- .parametric_unit_names[sub("s$", "", tolower(x))]
  if (x %in% names(.parametric_units[[family]])) unname(x) else NA_character_
}

# Create the `cs` parametric definition from `def`, the result of
# `CFAxisVertical$parametric_definition()` for the axis with name `axis_name`.
# Terms that are not constant or short are written to Zarr group `grp` by
# function `write_term`, called with the element of `def$terms`; boundary values
# are written here. `external` is the path to `grp` from the data array.
#' @noRd
.write_parametric <- function(def, axis_name, grp, external, write_term) {
  conv <- geozarr::zarr_convention_cs$new()
  terms <- lapply(def$terms, function(t) {
    if (is.null(t$obj)) return(conv$values_explicit(t$value))
    n <- prod(t$shape)
    if (!isTRUE(t$varies) &&
        (n == 1L || (identical(t$dims, axis_name) && n <= geozarr::geozarr_options()$max_explicit)))
      return(conv$values_explicit(as.vector(t$obj$values) * t$scale))
    write_term(t)
    conv$values_external(paste0(external, "/", t$name))
  })
  boundaries <- lapply(def$boundaries, function(b) {
    .write_zarr_array(grp, b$obj$name, b$obj, b$values, c("bnds", axis_name))
    conv$values_external(paste0(external, "/", b$obj$name))
  })
  conv$parametric(def$formula, terms, def$unit, id = if (!is.null(def$id)) geozarr::zarr_conv_proj$new(def$id),
                  boundaries = if (length(boundaries)) boundaries)
}

# Signal that an axis cannot be exported with its parametric definition
.not_parametric <- function(...)
  stop(errorCondition(paste0(...), class = "ncdfCF_not_parametric"))

#' Vertical CF axis object
#'
#' @description This class represents a vertical axis, which may be parametric.
#'   A regular vertical axis behaves like any other numeric axis. A parametric
#'   vertical axis, on the other hand, is defined through an index value that is
#'   contained in the axis coordinates, with additional data variables that hold
#'   ancillary "formula terms" with which to calculate physical axis
#'   coordinates. It is used in atmosphere and ocean data sets.
#'
#'   Parametric vertical axes can only be read from file, not created from
#'   scratch.
#'
#' @references
#' https://cfconventions.org/Data/cf-conventions/cf-conventions.html#parametric-vertical-coordinate
#' https://www.myroms.org/wiki/Vertical_S-coordinate
#'
#' @docType class
#' @export
CFAxisVertical <- R6::R6Class("CFAxisVertical",
  inherit = CFAxisNumeric,
  cloneable = FALSE,
  private = list(
    # The 'standard_name' attribute of the axis that identifies the parametric
    # form of this axis.
    .parameter_name = "",

    # The standard name for the computed values of the axis.
    .name_computed = "",

    # The unit of the computed values of the axis.
    .units_computed = "",

    # A `data.frame` with columns `term`, `variable` and `param` containing
    # the terms of the formula to calculate the axis values. Column `param`
    # has the references to the variables that hold the data for each term.
    .terms = NULL,

    # The computed values of the parametric axis. This is a CFVariable instance
    # once it is computed.
    .computed_values = NULL,

    # Print some details of the parametric definition.
    print_details = function(...) {
      if (!is.null(private$.terms)) {
        cat("\nParametric definition:", private$.parameter_name)

        if (is.null(private$.computed_values)) {
          cat("\n (not calculated)\n")
        } else {
          cat("\n ", private$.name_computed, " (", private$.units_computed, ")\n", sep = "")
          cat(" Axes:", paste(sapply(private$.computed_values$axes, function(ax) ax$shard())), "\n")
        }
      }
    },

    # This function computes the actual physical axis coordinates from the terms.
    compute = function() {
      if (is.null(private$.computed_values))
        switch(private$.parameter_name,
          "atmosphere_hybrid_sigma_pressure_coordinate" = private$atmosphere_hybrid_sigma_pressure_coordinate(),
          "ocean_s_coordinate_g1" = private$ocean_s_coordinate_g1(),
          "ocean_s_coordinate_g2" = private$ocean_s_coordinate_g2()
        )
      private$.computed_values
    },

    # Helper function to get the data for a specific formula term. Can also
    # return `NULL` if the data is not found.
    get_data = function(term) {
      term <- private$.terms[private$.terms$term == term, ]
      if (nrow(term)) {
        v <- term$param[[1L]]
        if (inherits(v, "CFVerticalParametricTerm"))
          v$values
        else if (term$variable[[1L]] == self$name)
          self$values
        else NULL
      } else NULL
    },

    # Helper function to compute z(i,j,k,n) = s(i,j,k) * t(i,j,n)
    ijkn_from_ijk_times_ijn = function(ijk, ijn) {
      d1 <- dim(ijk)
      d2 <- dim(ijn)
      ijkn <- array(ijk, dim = c(d1, d2[3])) # Recycle last dimension
      ijnk <- array(ijn, dim = c(d2, d1[3])) # Same but last two dims must be reversed
      ijkn * aperm(ijnk, c(1, 2, 4, 3))
    },

    atmosphere_hybrid_sigma_pressure_coordinate = function() {
      # Virtual group for the results
      grp <- CFGroup$new("vertical_field_data", NULL)

      # p(n,k,j,i) = a(k)*p0 + b(k)*ps(n,j,i)
      # or
      # p(n,k,j,i) = ap(k) + b(k)*ps(n,j,i)
      # Alternatively: a/ap(k,l) and b(k,l) to calculate layer boundary values as in Sentinel 5P
      ps <- private$get_data("ps")
      b <- private$get_data("b")

      # Construct the axes for the result. Use "ps" axes [i,j,n], combine with
      # self axis [k].
      ps_var <- private$.terms[private$.terms$term == "ps", ]$param[[1L]]
      ax <- ps_var$axes
      axes <- list(ax[[1L]], ax[[2L]], self, ax[[3L]])

      a <- private$get_data("a")
      ap <- if (is.null(a)) private$get_data("ap")
            else a * private$get_data("p0")

      if (is.matrix(b)) {
        # layer boundary values variant
        crds <- sweep(ps %o% b, 4:5, ap, "+")
        crds <- aperm(crds, c(1, 2, 5, 3, 4))
        axes <- append(axes, CFAxisDiscrete$new("layer_position", group = grp, start = 0L, count = 2L))
      } else {
        # layer mid-point variant
        crds <- sweep(ps %o% b, 4, ap, "+")
        crds <- aperm(crds, c(1, 2, 4, 3))
      }

      # Construct the result
      names(axes) <- sapply(axes, function(ax) ax$name)
      private$.name_computed <- "air_pressure"
      v <- CFVariable$new(private$.name_computed, group = grp, values = crds, axes = axes)
      un <- ps_var$attribute("units")
      if (!is.na(un))
        v$set_attribute("units", "NC_CHAR", un)
      private$.computed_values <- v
    },

    ocean_s_coordinate_g1 = function() {
      # Virtual group for the results
      grp <- CFGroup$new("vertical_field_data", NULL)

      # z(n,k,j,i) = S(k,j,i) + eta(n,j,i) * (1 + S(k,j,i) / depth(j,i))
      # where S(k,j,i) = depth_c * s(k) + (depth(j,i) - depth_c) * C(k)
      s <- private$get_data("s")
      C <- private$get_data("C")
      eta <- private$get_data("eta")
      depth <- private$get_data("depth")
      depth_c <- private$get_data("depth_c")

      S <- sweep((depth - depth_c) %o% C, 3, depth_c * s, "+")

      # Construct the axes for the result. Use "depth" axes [i,j], combine with
      # self axis [k].
      ax <- private$.terms[private$.terms$term == "depth", ]$param[[1L]]$axes
      axes <- append(ax, self)
      names(axes) <- c(names(ax), self$name)

      crds <- if (identical(eta, 0))
        S
      else {
        tmp <- sweep(S, MARGIN = 1:2, depth, "/") + 1 # [k,j,i] 1 + S(k,j,i) / depth(j,i)
        d <- dim(eta)
        if (is.null(d))  # eta is a scalar
          S + eta * tmp
        else if (length(d) == 3L) {
          # eta is time-variant so add the [n] axis
          ax <- private$.terms[private$.terms$term == "eta", ]$param[[1L]]
          axes <- append(axes, ax$axes[[3L]])
          names(axes) <- c(names(axes)[1L:3L], ax$axes[[3L]]$name)

          z <- private$ijkn_from_ijk_times_ijn(tmp, eta)
          sweep(z, MARGIN = 1:3, S, "+")
        } else
          S + sweep(tmp, MARGIN = 1:2, eta, "*")
      }
      private$.name_computed <- private$ocean_computed_name()
      v <- CFVariable$new(private$.name_computed, group = grp, values = crds, axes = axes)
      un <- private$.terms[private$.terms$term == "depth", "param"][[1L]]$attribute("units")
      v$set_attribute("units", "NC_CHAR", un)
      private$.computed_values <- v
    },

    ocean_s_coordinate_g2 = function() {
      # Virtual group for the results
      grp <- CFGroup$new("vertical_field_data", NULL)

      # z(n,k,j,i) = eta(n,j,i) + (eta(n,j,i) + depth(j,i)) * S(k,j,i)
      # where S(k,j,i) = (depth_c * s(k) + depth(j,i) * C(k)) / (depth_c + depth(j,i))
      s <- private$get_data("s")
      C <- private$get_data("C")
      eta <- private$get_data("eta")
      depth <- private$get_data("depth")
      depth_c <- private$get_data("depth_c")

      # Construct the axes for the result. Use "depth" axes [i,j], combine with
      # self axis [k].
      ax <- private$.terms[private$.terms$term == "depth", ]$param[[1L]]
      axes <- append(ax$axes, self)
      names(axes) <- c(names(ax$axes), self$name)

      S <- sweep(depth %o% C, MARGIN = 3, s * depth_c, "+") # [k,j,i] depth_c * s(k) + depth(j,i) * C(k)
      S <- sweep(S, MARGIN = 1:2, depth + depth_c, "/")     # [k,j,i] S(k,j,i)

      crds <- if (identical(eta, 0))
        sweep(S, MARGIN = 1:2, depth, "*")
      else {
        d <- dim(eta)
        if (is.null(d))  # eta is a scalar
          sweep(S, MARGIN = 1:2, depth + eta, "*") + eta
        else if (length(d) == 3L) {
          # eta is time-variant so add the [n] axis
          ax <- private$.terms[private$.terms$term == "eta", ]$param[[1L]]
          axes <- append(axes, ax$axes[[3L]])
          names(axes) <- c(names(axes)[1L:3L], ax$axes[[3L]]$name)

          z <- private$ijkn_from_ijk_times_ijn(S, sweep(eta, MARGIN = 1:2, depth, "+"))
          sweep(z, MARGIN = c(1, 2, 4), eta, "+")
        } else {
          z <- sweep(S, MARGIN = 1:2, eta + depth, "*")
          sweep(z, MARGIN = 1:2, eta, "+")
        }
      }
      private$.name_computed <- private$ocean_computed_name()
      v <- CFVariable$new(private$.name_computed, group = grp, values = crds, axes = axes)
      un <- private$.terms[private$.terms$term == "depth", "param"][[1L]]$attribute("units")
      v$set_attribute("units", "NC_CHAR", un)
      private$.computed_values <- v
    },

    # The GeoZarr coordinates of this parametric axis, with the parametric
    # definition. Signals condition "ncdfCF_not_parametric" when that is not
    # possible, before anything is written. See `geozarr_axis()` for the
    # arguments.
    geozarr_parametric = function(grp, external, var) {
      def <- self$parametric_definition(var)
      for (nm in names(def$terms)) {
        t <- def$terms[[nm]]
        existing <- if (!is.null(t$obj)) grp$children[[t$name]]
        if (!is.null(existing) && prod(t$shape) > 1L && !identical(as.integer(existing$shape), t$shape))
          .not_parametric('a different Zarr array "', t$name, '" already exists for term "', nm, '"')
      }

      parametric <- .write_parametric(def, self$name, grp, external, function(t)
        .write_zarr_term(grp, t$name, t$obj, t$dims, t$scale))
      crd <- def$coordinates
      out <- if (is.null(crd$values))
        geozarr::CoordinatesPacked$new(self$name, crd$direction, "1", c(0, 1), self$length, crd$bounds, crd$attributes)
      else
        private$zarr_coordinates(grp, crd, crd$unit, crd$attributes)
      out$parametric <- parametric
      for (obj in private$.terms$param)
        if (!is.null(obj)) obj$in_definition <- TRUE
      out
    },

    # Compile the parametric definition of this axis, see the public method
    # `parametric_definition()`.
    compile_definition = function(var) {
      formula <- private$.parameter_name
      def <- .parametric_formulas[[formula]]
      if (is.null(def))
        .not_parametric('formula "', formula, '" is not supported')
      hybrid <- formula == "atmosphere_hybrid_sigma_pressure_coordinate"
      sigma_z <- formula == "ocean_sigma_z_coordinate"

      # The object with the data of a term: this axis, a formula term, or NULL.
      # Terms that are not on file are 0, as per CF, if that makes sense.
      term <- function(nm) {
        ndx <- match(tolower(nm), tolower(private$.terms$term)) # case-insensitive in CF
        if (is.na(ndx)) return(NULL)
        obj <- private$.terms$param[[ndx]]
        if (is.null(obj)) self
        else if (obj$has_data) obj
      }
      unit_of <- function(obj) {
        u <- if (!is.null(obj)) obj$attribute("units")
        if (is.character(u) && !is.na(u) && nzchar(u)) u else NA_character_
      }

      # The variant of the hybrid sigma-pressure formula with term "ap". Files
      # following example 7.3 of CF have "a" in units of pressure.
      cf_name <- function(nm) nm
      if (hybrid && (!is.null(term("ap")) || !is.na(.parametric_unit(unit_of(term("a")), "P")))) {
        if (is.null(term("ap"))) cf_name <- function(nm) if (nm == "ap") "a" else nm
        def$terms <- c(ap = "P", b = "1", ps = "P")
        def$varying <- c("ap", "b")
      }

      objs <- lapply(setNames(nm = names(def$terms)), function(nm) term(cf_name(nm)))
      for (nm in intersect(names(objs), c("p0", "ps", "depth", "ztop")))
        if (is.null(objs[[nm]])) .not_parametric('there is no data for term "', nm, '"')

      # Terms must have the axes of the data variable
      var_dims <- vapply(var$axes, function(ax) ax$length, integer(1L))
      names(var_dims) <- vapply(var$axes, function(ax) ax$name, character(1L))
      cells <- function(obj) if (identical(obj, self)) self$length else prod(obj$dim())
      term_dims <- function(obj)
        vapply(obj$axes, function(ax) ax$name, character(1L), USE.NAMES = FALSE)[seq_along(obj$dim())]
      for (nm in names(objs)) {
        obj <- objs[[nm]]
        if (is.null(obj) || cells(obj) == 1L) next
        if (identical(obj, self) || !identical(unname(var_dims[term_dims(obj)]), as.integer(obj$dim())))
          .not_parametric('term "', nm, '" does not have the axes of the data variable')
      }

      # Pressures and lengths must have the same unit: that of the largest term.
      # Terms without a unit are taken to have that unit.
      family <- if ("P" %in% def$terms) "P" else "L"
      dimensional <- objs[def$terms == family]
      if (formula == "atmosphere_hybrid_height_coordinate") dimensional$a <- term("a")
      if (sigma_z) dimensional$zlev <- term("zlev")
      dimensional <- dimensional[lengths(dimensional) > 0L]
      units <- vapply(dimensional, unit_of, character(1L))
      symbols <- vapply(units, .parametric_unit, character(1L), family = family)
      if (any(bad <- is.na(symbols) & !is.na(units)))
        .not_parametric('term "', names(units)[bad][1L], '" has unsupported unit "', units[bad][1L], '"')
      if (all(is.na(units)))
        .not_parametric("none of the terms has a unit")
      size <- vapply(dimensional, cells, numeric(1L))
      unit <- symbols[!is.na(symbols)][[which.max(size[!is.na(symbols)])]]
      scale <- function(nm) {
        s <- symbols[nm]
        if (is.na(s)) 1 else .parametric_units[[family]][[s]] / .parametric_units[[family]][[unit]]
      }

      # The CRS of computed heights
      id <- if (family == "L") {
        sn <- c(self$attribute("computed_standard_name"),
                vapply(objs[c("depth", "orog", "ztop", "eta")], function(obj)
                  if (is.null(obj)) NA_character_ else as.character(obj$attribute("standard_name")), character(1L)))
        .wkt2_heights(sn, unit, var$crs) %||% .not_parametric("heights above an ellipsoid are not supported")
      }

      # Coordinate and boundary values
      crd <- if (hybrid) private$zarr_hybrid_values(objs, term, unit, cf_name)
             else if (sigma_z) private$zarr_sigma_z_values(objs, term, scale)
             else {
               obj <- term(def$coordinate)
               if (is.null(obj)) .not_parametric('there is no data for term "', def$coordinate, '"')
               s <- if (formula == "atmosphere_hybrid_height_coordinate") scale("a") else 1
               bnds <- private$term_bounds(def$coordinate, obj)$values
               list(values = as.vector(obj$values) * s, bounds = if (!is.null(bnds)) bnds * s,
                    direction = def$direction, flip = !is.null(bnds) && bnds[1L, 1L] > bnds[2L, 1L])
             }
      if (length(crd$values) != self$length || anyNA(crd$values) ||
          (self$length > 1L && .monotonicity(crd$values) == 0L))
        .not_parametric("the coordinate values are not monotonic along the axis")

      # Boundary values are on both the coordinates and the varying terms
      term_bnds <- lapply(setNames(nm = def$varying), function(nm) private$term_bounds(cf_name(nm), objs[[nm]]))
      if (any(lengths(term_bnds) == 0L)) crd$bounds <- NULL
      if (is.null(crd$bounds)) term_bnds <- list()
      if (crd$flip) crd$bounds <- crd$bounds[2:1, , drop = FALSE]

      # Compile the definition
      terms <- lapply(objs, function(obj) {
        if (is.null(obj)) return(list(value = 0))
        dims <- if (length(obj$axes)) term_dims(obj) else character(0L)
        shape <- if (length(dims)) as.integer(obj$dim()) else integer(0L)
        list(obj = obj, name = obj$name, dims = dims, shape = shape)
      })
      for (nm in names(terms))
        if (!is.null(terms[[nm]]$obj)) terms[[nm]]$scale <- scale(nm)
      if (sigma_z) terms$nsigma <- list(value = crd$nsigma)
      boundaries <- lapply(setNames(nm = names(term_bnds)), function(nm) {
        vals <- term_bnds[[nm]]$values * scale(nm)
        list(obj = term_bnds[[nm]], values = if (crd$flip) vals[2:1, , drop = FALSE] else vals)
      })

      atts <- self$geozarr_attributes()
      atts["standard_name"] <- NULL # covered by the name of the formula
      coordinates <- list(direction = crd$direction, attributes = atts)
      if (hybrid) {
        coordinates$unit <- "1"
        if (length(boundaries)) coordinates$bounds <- c(-0.5, 0.5)
      } else {
        coordinates$unit <- if (sigma_z || !is.null(dimensional$a)) unit else "1"
        coordinates[c("values", "bounds")] <- crd[c("values", "bounds")]
      }

      list(formula = formula, unit = unit, id = id, coordinates = coordinates, terms = terms, boundaries = boundaries)
    },

    # Create GeoZarr coordinates from `crd`, a list with values, bounds and
    # direction. External arrays are written to `grp`.
    zarr_coordinates = function(grp, crd, unit, atts) {
      vals <- crd$values
      bnds <- crd$bounds
      if (!is.null(bnds)) {
        offsets <- c(bnds[1L, 1L] - vals[1L], bnds[2L, 1L] - vals[1L])
        if (all(.near(bnds[1L, ] - vals, offsets[1L])) && all(.near(bnds[2L, ] - vals, offsets[2L])))
          bnds <- offsets
        else
          .write_zarr_array(grp, paste0(self$name, "_bounds"), list(NC = NULL), bnds, c("bnds", self$name))
      }

      if (length(vals) > 2L && .is_regular(vals))
        return(geozarr::CoordinatesPacked$new(self$name, crd$direction, unit, c(vals[1L], vals[2L] - vals[1L]),
                                              length(vals), bnds, atts))
      if (length(vals) > geozarr::geozarr_options()$max_explicit)
        .write_zarr_array(grp, self$name, list(NC = NULL), vals, self$name, atts)
      geozarr::CoordinatesIrregular$new(self$name, crd$direction, unit, vals, bnds, atts)
    },

    # The boundary values of a formula term: a CFBounds instance whose values
    # are aligned with this axis, or NULL. The boundary variable is named in the
    # "formula_terms" attribute of the boundary variable of this axis or in the
    # "bounds" attribute of the term. `obj` has the data of term `nm`.
    term_bounds = function(nm, obj) {
      if (is.null(obj)) return(NULL)
      if (identical(obj, self)) return(private$.bounds)

      name <- NA_character_
      if (!is.null(private$.bounds) && !is.na(ft <- private$.bounds$attribute("formula_terms"))) {
        ft <- strsplit(trimws(gsub(":", " ", ft, fixed = TRUE)), "\\s+")[[1L]]
        name <- ft[match(tolower(nm), tolower(ft[c(TRUE, FALSE)])) * 2L]
      }
      if (is.na(name)) name <- obj$attribute("bounds")
      if (is.na(name) || is.null(self$NC)) return(NULL)
      ncvar <- self$NC$group$find_by_name(name)
      if (is.null(ncvar)) return(NULL)

      # Read only the part that this axis covers
      start <- private$.NC_map$start %||% 1L
      out <- CFBounds$new(ncvar, group = self$group, start = c(1L, start), count = c(2L, self$length))
      if (identical(dim(out$values), c(2L, self$length))) out else NULL
    },

    # Direction and boundary order of the levels of the hybrid sigma-pressure
    # formula, from the nominal pressure of the levels. The coordinates have no
    # meaningful values, just the index of the level.
    zarr_hybrid_values = function(objs, term, unit, cf_name) {
      nominal <- function(a, b) {
        if (!is.null(objs$ap)) {
          u <- .parametric_unit(objs$ap$attribute("units"), "P")
          a <- a * (if (is.na(u)) .parametric_units$P[[unit]] else .parametric_units$P[[u]]) / 101325
        }
        a + b
      }
      vals <- function(x) if (is.null(x)) 0 else x$values
      nm <- if (is.null(objs$ap)) "a" else "ap"
      p <- as.vector(nominal(vals(objs[[nm]]), vals(objs$b)))
      up <- length(p) > 1L && p[1L] > p[length(p)]

      ba <- private$term_bounds(cf_name(nm), objs[[nm]])
      bb <- private$term_bounds("b", objs$b)
      bnds <- if (!is.null(ba) && !is.null(bb)) nominal(ba$values, bb$values)
      list(values = seq_len(self$length) - 1, bounds = bnds, direction = if (up) "UP" else "DOWN",
           flip = !is.null(bnds) && (bnds[1L, 1L] > bnds[2L, 1L]) != up)
    },

    # Coordinate values of the ocean sigma over z formula: sigma * depth_c for
    # the sigma layers, zlev for the others. Also returns the number of sigma
    # layers, which follows from the missing values if "nsigma" is not given.
    zarr_sigma_z_values = function(objs, term, scale) {
      sigma <- term("sigma")
      zlev <- term("zlev")
      if (is.null(sigma) || is.null(zlev))
        .not_parametric('there is no data for term "', if (is.null(sigma)) "sigma" else "zlev", '"')
      depth_c <- if (is.null(objs$depth_c)) 0 else as.vector(objs$depth_c$values) * scale("depth_c")
      if (length(depth_c) != 1L || depth_c <= 0)
        .not_parametric('term "depth_c" must be a single positive value')

      z <- as.vector(zlev$values) * scale("zlev")
      s <- as.vector(sigma$values)
      is_sigma <- if (is.null(objs$nsigma)) !is.na(s)
                  else seq_along(s) <= as.vector(objs$nsigma$values)
      if (any(z[!is_sigma] >= -depth_c, na.rm = TRUE))
        .not_parametric('term "zlev" must be below "depth_c"')

      sb <- private$term_bounds("sigma", sigma)$values
      bnds <- private$term_bounds("zlev", zlev)$values
      if (!is.null(sb) && !is.null(bnds)) {
        bnds <- bnds * scale("zlev")
        bnds[, is_sigma] <- sb[, is_sigma] * depth_c
      } else
        bnds <- NULL

      list(values = ifelse(is_sigma, s * depth_c, z), bounds = bnds, direction = "UP",
           flip = !is.null(bnds) && bnds[1L, 1L] > bnds[2L, 1L], nsigma = sum(is_sigma))
    },

    # Helper function to determine the computed name of ocean formulations
    ocean_computed_name = function() {
      switch(private$.terms[private$.terms$term == "depth", ]$param[[1L]]$attribute("standard_name"),
        "sea_floor_depth_below_geoid" = "altitude",
        "sea_floor_depth_below_geopotential_datum" = "height_above_geopotential_datum",
        "sea_floor_depth_below_reference_ellipsoid" = "height_above_reference_ellipsoid",
        "sea_floor_depth_below_mean_sea_level" = "height_above_mean_sea_level",
        "non_standard_name"
        )
    }
  ),
  public = list(
    #' @description Create a new instance of this class.
    #' @param var The name of the axis when creating a new axis. When reading an
    #'   axis from file, the [NCVariable] object that describes this instance.
    #' @param group The [CFGroup] that this instance will live in.
    #' @param values Optional. The values of the axis in a vector. The values
    #'   have to be numeric and monotonic.
    #' @param start Optional. Integer index where to start reading axis data
    #'   from file. The index may be `NA` to start reading data from the start.
    #' @param count Optional. Number of elements to read from file. This may be
    #'   `NA` to read to the end of the data.
    #' @param attributes Optional. A `data.frame` with the attributes of the
    #'   axis. When an empty `data.frame` (default) and argument `var` is an
    #'   `NCVariable` instance, attributes of the axis will be taken from the
    #'   netCDF resource.
    initialize = function(var, group, values, start = 1L, count = NA, attributes = data.frame()) {
      super$initialize(var, group, values = values, start = start, count = count, orientation =  "Z", attributes = attributes)

      if (!is.na(self$attribute("formula_terms")))
        private$.parameter_name <- self$attribute("standard_name")
    },

    #' @description Attach this verical axis to a group, including any
    #'   parameteric terms. If there is another object with the same name in
    #'   this group an error is thrown. For associated objects (such as bounds,
    #'   etc), if another object with the same name is otherwise identical to
    #'   the associated object then that object will be linked from the
    #'   variable, otherwise an error is thrown.
    #' @param grp An instance of [CFGroup].
    #' @param locations Optional. A `list` whose named elements correspond to
    #'   the names of objects associated with this axis, possibly including the
    #'   axis itself. Each list element has a single character string indicating
    #'   the group in the hierarchy where the object should be stored. As an
    #'   example, if the variable has axes "lon" and "lat" and they should be
    #'   stored in the parent group of `grp`, then specify `locations = list(lon
    #'   = "..", lat = "..")`. Locations can use absolute paths or relative
    #'   paths from group `grp`. The axis and associated objects that are not in
    #'   the list will be stored in group `grp`. If the argument `locations` is
    #'   not provided, all associated objects will be stored in this group.
    #' @return Self, invisibly.
    attach_to_group = function(grp, locations = list()) {
      # Parametric terms
      # FIXME

      # Now add the axis, boundary values and auxiliary coordinates to the group
      super$attach_to_group(grp, locations)
    },

    #' @description Detach the parametric terms from an underlying netCDF
    #' resource.
    #' @return Self, invisibly.
    detach = function() {
      # Detaching parametric terms leads to a loop because they are variables, having axes, having parametric terms...
      #lapply(private$.terms$param[-1L], function(t) t$detach()) # do not detach the first parametric term which is self
      super$detach()
      invisible(self)
    },

    #' @description Create a copy of this axis. The copy is completely separate
    #'   from this instance, meaning that the copies of both this instance and
    #'   all of its components are made as new instances.
    #' @param name The name for the new axis. If an empty string is passed, will
    #'   use the name of this axis.
    #' @param group The [CFGroup] where the copy of this axis will live.
    #' @return The newly created axis.
    copy = function(name = "", group) {
      if (self$has_resource) {
        ax <- CFAxisVertical$new(self$NC, group = group, values = private$.values, start = private$.NC_map$start,
                                 count = private$.NC_map$count, attributes = self$attributes)
        if (nzchar(name))
          ax$name <- name
      } else {
        if (!nzchar(name))
          name <- self$name
        ax <- CFAxisVertical$new(name, group = group, values = self$values, attributes = self$attributes)
      }
      private$copy_properties_into(ax)

      if (self$is_parametric)
        ax$set_parametric_terms(private$.parameter_name, private$.terms)

      ax
    },

    #' @description Create a copy of this axis but using the supplied values.
    #'   The attributes are copied to the new axis. Boundary values, parametric
    #'   coordinates and auxiliary coordinates are not copied.
    #'
    #'   After this operation the attributes of the newly created axes may not
    #'   be accurate, except for the "actual_range" attribute. The calling code
    #'   should set, modify or delete attributes as appropriate.
    #' @param name The name for the new axis. If an empty string is passed, will
    #'   use the name of this axis.
    #' @param group The [CFGroup] where the copy of this axis will live.
    #' @param values The values to the used with the copy of this axis.
    #' @return The newly created axis.
    copy_with_values = function(name = "", group, values) {
      if (!nzchar(name))
        name <- self$name
      CFAxisVertical$new(name, group = group, values = values, attributes = self$attributes)
    },

    #' @description Set the parametric terms for this axis. The name and the
    #'   terms have to fully describe a CF parametric vertical axis.
    #'
    #'   The terms must also agree with the other axes used by any data variable
    #'   that refers to this axis. That is not checked here so the calling code
    #'   must make that assertion.
    #' @param sn The "standard_name" of the parametric formulation. See the CF
    #'   documentation for details.
    #' @param terms A `data.frame` with columns `term`, `variable` and
    #'   `param` containing the terms of the formula to calculate the axis
    #'   values. Column `param` has the references to the variables that
    #'   hold the data for each term.
    set_parametric_terms = function(sn, terms) {
      # FIXME: Put in all the checks on terms and sn

      private$.terms <- terms
      private$.parameter_name <- sn
      self$set_attribute("formula_terms", "NC_CHAR", paste(terms$term, ": ", terms$variable, sep = "", collapse = " "))
      self$set_attribute("standard_name", "NC_CHAR", sn)
      private$.computed_values <- NULL
    },

    #' @description Append a vector of values at the end of the current values
    #'   of the axis. Boundary values are appended as well but if either this
    #'   axis or the `from` axis does not have boundary values, neither will the
    #'   resulting axis.
    #'
    #'   This method is not recommended for parametric vertical axes. Any
    #'   parametric terms will be deleted. If appending of parametric axes is
    #'   required, the calling code should first read out the parametric terms
    #'   and merge them with the parametric terms of the `from` axis before
    #'   setting them back for this axis.
    #' @param from An instance of `CFAxisVertical` whose values to append to the
    #'   values of this axis.
    #' @param group The [CFGroup] where the copy of this axis will live.
    #' @return A new `CFAxisVertical` instance with values from this axis and
    #'   the `from` axis appended.
    append = function(from, group) {
      if (super$can_append(from) && .c_is_monotonic(self$values, from$values)) {
        # The new axis has no parametric terms
        atts <- self$attributes
        atts <- atts[atts$name != "formula_terms", ]
        ax <- CFAxisVertical$new(self$name, group = group, values = c(self$values, from$values),
                                 attributes = atts)

        if (!is.null(private$.bounds)) {
          new_bnds <- private$.bounds$append(from$bounds, group)
          if (!is.null(new_bnds))
            ax$bounds <- new_bnds
        }

        ax
      } else
        stop("Axis values cannot be appended.", call. = FALSE)
    },

    #' @description Return an axis spanning a smaller coordinate range. This
    #'   method returns an axis which spans the range of indices given by the
    #'   `rng` argument. If this axis has parametric terms, these are not subset
    #'   here - they should be separately treated once all associated axes in
    #'   the terms have been subset. That happens automatically in `CFVariable`
    #'   methods which call the `subset_parametric_terms()` method.
    #' @param name The name for the new axis. If an empty string is passed
    #'   (default), will use the name of this axis.
    #' @param group The [CFGroup] where the copy of this axis will live.
    #' @param rng The range of indices whose values from this axis to include in
    #'   the returned axis. If the value of the argument is `NULL`, return a
    #'   copy of the axis.
    #' @return A new `CFAxisVertical` instance covering the indicated range of
    #'   indices. If the value of the argument `rng` is `NULL`, return a copy of
    #'   this axis as the new axis.
    subset = function(name = "", group, rng = NULL) {
      if (is.null(rng))
        self$copy(name, group = group)
      else {
        rng <- range(rng)
        if (self$has_resource) {
          nc <- private$to_nc_indices(rng[1L], rng[2L] - rng[1L] + 1L)
          ax <- CFAxisVertical$new(private$.NCobj, group = group, start = nc$start,
                                   count = nc$count, attributes = self$attributes)
          if (nzchar(name))
            ax$name <- name
        } else {
          if (!nzchar(name))
            name <- self$name
          ax <- CFAxisVertical$new(name, group = group, values = self$values[rng[1L]:rng[2L]],
                                   attributes = self$attributes)
        }
        private$copy_properties_into(ax, rng)
        if (!is.null(private$.terms))
          ax$set_parametric_terms(private$.parameter_name, private$.terms)
        ax
      }
    },

    #' @description Subset the parametric terms of this axis.
    #' @param original_axis_names Character vector of names of the axes prior to
    #'   a modifying operation in the owning data variable
    #' @param new_axes List of `CFAxis` instances to use for the subsetting.
    #' @param start The indices to start reading data from the file, as an
    #'   integer vector at least as long as the number of axis for the term.
    #' @param count The number of values to read from the file, as an integer
    #'   vector at least as long as the number of axis for the term.
    #' @param aux Optional. List with the parameters for an auxiliary grid
    #'   transformation. Default is `NULL`.
    #' @param ZT_dim Optional. Dimensions of the non-grid axes when an auxiliary
    #'   grid transformation is specified.
    #' @return Self, invisibly. The parametric terms will have been subset in
    #'   this axis.
    subset_parametric_terms = function(original_axis_names, new_axes, start, count, aux = NULL, ZT_dim = NULL) {
      terms <- private$.terms
      if (is.null(terms)) return()

      params <- terms$param
      new_params <- vector("list", length(params))
      for (p in seq_along(params)) {
        if (is.null(params[[p]])) next
        new_params[[p]] <- params[[p]]$subset(original_axis_names, new_axes, start, count, aux, ZT_dim)
      }

      terms$param <- new_params
      self$set_parametric_terms(self$attribute("standard_name"), terms)
      invisible(self)
    },

    #' @description The attributes of this axis that are written with the
    #'   GeoZarr coordinates of the axis. Attributes that are structural and are
    #'   managed by the GeoZarr convention are left out.
    #' @return A named `list` of attributes.
    geozarr_attributes = function() {
      atts <- super$geozarr_attributes()
      atts["positive"] <- NULL
      atts
    },

    #' @description Create the GeoZarr coordinate system axis for this axis,
    #'   inclusive of auxiliary coordinates, boundary values and the parametric
    #'   definition.
    #' @details A parametric axis is written according to the `cs` convention:
    #'   * Terms that are a single value, or that are short and vary along this
    #'   axis only, are included in the definition. Other terms are written to
    #'   Zarr arrays in `grp`, with the name of the netCDF variable. A term that
    #'   is not on file has a value of 0.
    #'   * All pressures or lengths have the same unit, that of the largest
    #'   term. Terms without a "units" attribute are taken to have that unit.
    #'   * The boundary values of terms are taken from the "formula_terms"
    #'   attribute of the boundary variable of this axis, or from the "bounds"
    #'   attribute of the term. If any term that varies along this axis does not
    #'   have them, no boundary values are written.
    #'   * The datum of computed heights is taken from the standard names of the
    #'   terms and the grid mapping of the data variable.
    #'
    #'   A warning is given and the axis is written with its plain coordinate
    #'   values, without parametric definition, when:
    #'   * The formula is not supported by the `cs` convention, such as
    #'   "ocean_double_sigma_coordinate".
    #'   * There is no data for term "p0", "ps", "depth" or "ztop", or for the
    #'   term that is held by the coordinates.
    #'   * A term does not have the axes of the data variable, as with
    #'   staggered grids.
    #'   * A term has a unit that is not a common unit of pressure or length, or
    #'   none of the terms has a unit.
    #'   * The coordinate values are not monotonic.
    #'   * The heights are relative to an ellipsoid.
    #'   * A Zarr array with the name of the term but a different shape exists.
    #' @param grp An instance of `zarr_group` where the axis will be located in
    #'   the Zarr store, as well as the terms of a parametric axis.
    #' @param external Character string. The path to `grp`, relative to the Zarr
    #'   array of the data variable.
    #' @param var The [CFVariable] that is being written. If `NULL` (default) or
    #'   a formula term, the parametric definition is not included.
    #' @return An instance of [geozarr::CoordinateSystemAxis].
    geozarr_axis = function(grp, external = "..", var = NULL) {
      if (is.null(var) || !self$is_parametric || inherits(var, "CFVerticalParametricTerm"))
        return(super$geozarr_axis(grp))

      crds <- tryCatch(private$geozarr_parametric(grp, external, var),
        ncdfCF_not_parametric = function(cnd) {
          warning('Vertical axis "', self$name, '" of data variable "', var$name,
                  '" is written without its parametric definition: ', conditionMessage(cnd), call. = FALSE)
          self$geozarr_coordinates(grp)
        })
      aux <- lapply(private$.aux, function(crd) crd$geozarr_coordinates(grp))
      geozarr::CoordinateSystemAxis$new(self$name, "Z", c(list(crds), aux))
    },

    #' @description Compile the definition of this parametric axis for export to
    #'   Zarr with the `cs` convention, without writing anything. Used
    #'   internally. See `geozarr_axis()` for the conditions under which there is
    #'   no definition; these signal a condition of class
    #'   "ncdfCF_not_parametric".
    #' @param var The [CFVariable] that is being written.
    #' @return A `list` with elements:
    #'   * "formula", "unit" and "id": the name of the formula, the unit of the
    #'   dimensional terms and the vertical CRS, `NULL` for pressures.
    #'   * "coordinates": a `list` with the "values", "bounds", "unit",
    #'   "direction" and "attributes" of the coordinates. There are no "values"
    #'   if the formula does not use them.
    #'   * "terms": a named `list` by term. Each element is a `list` with either
    #'   a "value", or with the "obj" that has the data, its "name", "dims" and
    #'   "shape", and the "scale" to convert it to the unit of the definition.
    #'   * "boundaries": a named `list` by varying term, each a `list` with the
    #'   [CFBounds] "obj" and the "values" in the unit and order of the
    #'   definition.
    parametric_definition = function(var) {
      private$compile_definition(var)
    },

    #' @description Create the GeoZarr coordinates for this vertical axis. If the
    #'   coordinate values are not regular and longer than a set minimum, write
    #'   the coordinates to the group as a new Zarr array if it does not yet
    #'   exist. This will also include boundary values.
    #' @param grp An instance of `zarr_group` where the coordinates will be
    #'   located in the Zarr store. The coordinates will be written to a new
    #'   Zarr array with the name based on the axis name if it is irregular and
    #'   long.
    #' @return An instance of [geozarr::Coordinates] or a descendant class.
    geozarr_coordinates = function(grp) {
      len <- self$length
      vals <- self$values

      unit <- self$attribute("units")
      if (is.na(unit) || !nzchar(unit)) unit <- "1"
      positive <- self$attribute("positive")
      dir <- if (is.na(positive)) "DOWN"
             else toupper(positive)

      # Attributes that are structural are managed by the convention used
      # so filter them out before writing. Leave a few that are descriptive of
      # the data
      atts <- self$geozarr_attributes()

      # Boundary values
      bnds <- private$.bounds$values
      if (!is.null(bnds)) {
        if (.is_regular(vals - bnds[1L,]) && .is_regular(bnds[2L,] - vals))
          # Regular, get up and down interval
          bnds <- c(bnds[1L,1L] - vals[1L], bnds[2L,1L] - vals[1L])
        else
          # Irregular, write array to the Zarr group
          private$.bounds$write_zarr(grp, paste0(self$name, "_bounds"), self$name)
      }

      # Irregular
      if (self$length > geozarr::geozarr_options()$max_explicit) {
        # Create a Zarr array for the axis coordinates if it does not already exist
        if (is.null(grp$children[[self$name]])) {
          ab <- zarr::array_builder$new()
          ab$shape <- len
          ab$data_type <- switch(storage.mode(vals),
                                 "double" = "float64",
                                 "integer" = "int32")
          ab$chunk_shape <- len
          if (len > zarr::zarr_options()$min_compress)
            ab$add_codec("blosc", list(clevel = 6L))
          meta <- ab$metadata()
          meta$attributes <- atts
          new_array <- try(grp$add_array(self$name, meta), silent = TRUE)
          if (inherits(new_array, "try-error"))
            stop("Could not create Zarr array with name", self$name, call. = FALSE)
          new_array$write(vals)
        }
      }

      geozarr::CoordinatesIrregular$new(self$name, dir, unit, vals, bnds)
    }
  ),
  active = list(
    #' @field friendlyClassName (read-only) A nice description of the class.
    friendlyClassName = function(value) {
      if (missing(value))
        if (is.null(private$.terms)) "Vertical axis"
        else "Vertical axis (parametric)"
    },

    #' @field formula_terms (read-only) A `data.frame` with the "formula_terms"
    #' to calculate the parametric axis values.
    formula_terms = function(value) {
      if (missing(value))
        private$.terms
    },

    #' @field is_parametric (read-only) Logical flag that indicates if the
    #'   coordinates of the axis are parametric.
    is_parametric = function(value) {
      if (missing(value))
        !is.na(self$attribute("formula_terms"))
    },

    #' @field parametric_coordinates (read-only) Retrieve the parametric
    #' coordinates of this vertical axis as a [CFVariable].
    parametric_coordinates = function(value) {
      if (missing(value))
        private$compute()
    },

    #' @field computed_name (read-only) The name of the computed parameterised
    #' coordinates. If the parameterised coordinates have not been computed yet
    #' the computed name is an empty string.
    computed_name = function(value) {
      if (missing(value)) {
        private$.name_computed
      }
    },

    #' @field computed_units (read-only) Return the units of the computed
    #' parameterised coordinates, if computed, otherwise return `NULL`. This
    #' will access the standard names table.
    computed_units = function(value) {
      if (missing(value)) {
        if (is.null(private$.computed_values))
          NULL
        else if (private$.name_computed == "non_standard_name")
          "unknown units"
        else
          CF$standard_names$find(private$.name_computed)$units
      }
    }
  )
)
