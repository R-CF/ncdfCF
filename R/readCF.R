#' Open a netCDF resource
#'
#' This function will read the metadata of a netCDF resource and interpret the
#' netCDF dimensions, variables and attributes to generate the corresponding CF
#' objects. The data for the CF variables is not read, please see [CFVariable]
#' for methods to read the variable data.
#'
#' A netCDF resource with a discrete sampling geometry, identified by a valid
#' `featureType` attribute, is read as one or more [CFFeatureCollection]
#' instances in the `collection` field of the returned [CFDataset]. All data
#' variables in such a resource belong to a collection, so no [CFVariable]
#' instances are created. If no collection can be built from the resource, a
#' warning is given and the resource is read as generic netCDF data.
#'
#' A resource may hold several collections, all of the same feature type (CF
#' 9.1). Collections are identified by the dimensions that link their
#' variables: the dimensions of a variable, and the dimensions related by the
#' count or index variable of a ragged array. Each set of linked dimensions
#' with its variables is a collection. Variables without dimensions are part
#' of the collections whose variables refer to them in their `coordinates`
#' attribute. When a resource has more than one set of linked dimensions, sets
#' that do not form a collection are ignored with a warning, as are sets that
#' form a single feature (a collection without an instance dimension) but
#' have no variables without dimensions: such a feature has no instance
#' variables to identify it.
#'
#' @param resource The name of the netCDF resource to open, either a local file
#'   name or a remote URI.
#' @param write `TRUE` if the file is to be opened for writing, `FALSE`
#'   (default) for read-only access. Ignored for online resources, which are
#'   always opened for read-only access.
#' @return An `CFDataset` instance, or an error if the resource was not found or
#'   errored upon reading.
#' @export
#' @importFrom stats setNames
#' @examples
#' fn <- system.file("extdata",
#'   "pr_day_EC-Earth3-CC_ssp245_r1i1p1f1_gr_20230101-20231231_vncdfCF.nc",
#'   package = "ncdfCF")
#' (ds <- open_ncdf(fn))
open_ncdf <- function(resource, write = FALSE) {
  # Parameter check
  if (length(resource) != 1L && !is.character(resource))
    stop("Argument `resource` must be a single character string pointing to a netCDF resource", call. = FALSE) # nocov
  if (length(write) != 1L && !is.logical(write))
    stop("Argument `write` must be a single logical value", call. = FALSE) #nocov
  write <- write && file.exists(resource)

  res <- NCResource$new(resource, write)
  if (nchar(res$error))
    stop(res$error, call. = FALSE)
  h <- res$handle
  g <- RNetCDF::file.inq.nc(h)

  ds <- CFDataset$new(resource = res, format = g$format)

  # Read all netCDF groups recursively
  root <- .readGroup(ds, h, vector("integer"))

  # Discrete sampling geometry: all data variables belong to the feature
  # collection (CF 9.4), so no generic CF objects are built. If the collection
  # cannot be built, the resource is read as generic netCDF data.
  ft <- root$attribute("featureType")
  if (!is.na(ft) && tolower(ft) %in% tolower(c("point", "timeSeries", "trajectory", "profile", "timeSeriesProfile", "trajectoryProfile"))) {
    ds$collection <- tryCatch(.dsg_collections(root, ft),
      error = function(e) {
        warning("Could not read the discrete sampling geometry, reading as generic netCDF data: ",
                conditionMessage(e), call. = FALSE)
        NULL
      })
    if (!is.null(ds$collection)) {
      ds$file_type <- "discrete sampling geometry"
      ds$root <- root
      return(ds)
    }
  }

  # Axes for all domain dimensions, from coordinate variables or discrete
  axes <- .buildAxes(root)

  # Auxiliary CVs and scalar CVs
  .makeCoordinates(root, axes)

  # Ancillary variables
  .makeAncillary(root, axes)

  # Cell measure variables
  .makeCellMeasures(root, axes)

  # Coordinate reference systems
  .makeCRS(root)

  if (is.null(l3bgrp <- root$subgroups[["level-3_binned_data"]])) {
    # Try to identify the type of the file
    ds$file_type <- if (!is.na(mip_era <- root$attribute("mip_era")))
      mip_era
    else if (!is.na(crd <- root$attribute("project_id")) && crd == "CORDEX")
      "CORDEX"
    else "Generic netCDF data"

    # Configure any parametric vertical axes
    .configureParametricTerms(axes)

    vars <- .buildVariables(root, axes)
  } else {
    # L3b
    units <- root$attribute("units")
    if (!is.na(units)) {
      units <- strsplit(units, ":")[[1L]]
      nm <- names(l3bgrp$NC$NCvars)
      if (all(c("BinList", "BinIndex", units[1L]) %in% nm)) {
        ds$file_type <- "NASA level-3 binned data"
        l3bgrp$add_CF_object(CFVariableL3b$new(l3bgrp, units))
      }
    }
  }

  ds$root <- root
  ds
}

#' Examine a netCDF resource
#'
#' This function will read a netCDF resource and return a list of identifying
#' information, including data variables, axes and global attributes. Upon
#' returning the netCDF resource is closed.
#'
#' If you find that you need other information to be included in the result,
#' [open an issue](https://github.com/R-CF/ncdfCF/issues).
#'
#' @param resource The name of the netCDF resource to open, either a local file
#'   name or a remote URI.
#'
#' @return A list with elements "variables", "axes" and global "attributes",
#' each a `data.frame`.
#' @export
#' @examples
#' fn <- system.file("extdata",
#'   "pr_day_EC-Earth3-CC_ssp245_r1i1p1f1_gr_20230101-20231231_vncdfCF.nc",
#'   package = "ncdfCF")
#' peek_ncdf(fn)
peek_ncdf <- function(resource) {
  ds <- open_ncdf(resource)
  grps <- ds$has_subgroups()
  if (inherits(ds, "CFDataset")) {
    list(uri = ds$uri,
         type = ds$file_type,
         variables  = do.call(rbind, lapply(ds$variables(), function(v) v$peek())),
         axes       = do.call(rbind, lapply(ds$axes(), function(a) a$peek())),
         attributes = ds$attributes())
  } else list() # nocov
}

#' Read a group from a netCDF dataset
#'
#' Variable, dimension, UDT and attribute information are read for the group, as
#' well as all subgroups.
#'
#' @param parent The parent `CFGroup` of this group. `CFDataset` for the root
#'   group.
#' @param h The handle to the corresponding group in the netCDF resource.
#' @param parent_dims The dimids that have been seen at higher levels.
#'
#' @return Either the `CFGroup` instance invisibly or a try-error instance.
#' @noRd
.readGroup <- function(parent, h, parent_dims) {
  g <- RNetCDF::grp.inq.nc(h)

  # Global attributes
  atts <- if (g$ngatts) .readAttributes(h, "NC_GLOBAL", g$ngatts)
          else data.frame()

  if (inherits(parent, "CFDataset")) {
    par <- parent
    res <- parent$resource
  } else {
    par <- parent$NC
    res <- parent$NC$resource
  }
  ncgrp <- NCGroup$new(id = as.integer(g$self), name = g$name, attributes = atts,
                       parent = par, resource = res)
  grp <- CFGroup$new(ncgrp, parent = parent)
  ncgrp$CF <- grp

  # Read all the raw NC variables in the group
  if (length(g$varids))
    lapply(g$varids, function (v) .readNCVariable(ncgrp, g$self, v))

  # Dimensions by dimid
  if (length(g$dimids) && length(new_dims <- g$dimids[!(g$dimids %in% parent_dims)]))
    lapply(new_dims, function (d) {
      dmeta <- RNetCDF::dim.inq.nc(h, d)
      NCDimension$new(dmeta$id, dmeta$name, dmeta$length, dmeta$unlim, ncgrp)
    })

  # UDTs
  if (length(g$typeids))
    ncgrp$NCudts <- lapply(g$typeids, function(t) RNetCDF::type.inq.nc(h, t, fields = TRUE))

  # Subgroups
  if (length(g$grps)) {
    sub <- lapply(g$grps, function(z) .readGroup(grp, z, g$dimids))
    names(sub) <- sapply(sub, function(z) z$name)
    grp$add_subgroups(sub)
    ncgrp$subgroups <- lapply(sub, function(s) s$NC)
  }

  grp
}

#' Read a raw NC variable from a group, everything except its data
#' @param grp The NC group to read from
#' @param h The NC group handle
#' @param vid The id of the variable to read.
#' @return A new NCVariable instance
#' @noRd
.readNCVariable <- function(grp, h, vid) {
  vmeta <- RNetCDF::var.inq.nc(h, vid)
  NCVariable$new(id = as.integer(vmeta$id), name = vmeta$name, group = grp,
                 vtype = vmeta$type, dimids = vmeta$dimids,
                 attributes = .readAttributes(h, vmeta$name, vmeta$natts),
                 netcdf4 = vmeta[-(1L:6L)])
}

# List all the NCvars in the NC group and any sub-groups
.listNCvars <- function(g) {
  vars <- g$NCvars
  if (length(g$subgroups)) {
    v <- lapply(g$subgroups, .listNCvars)
    vars <- append(vars, unlist(v))
  }
  vars
}

#' Build the axes for all domain dimensions in the resource
#'
#' Axes are identified by dimension id, which is unique across the resource.
#' A coordinate variable (a 1D NC variable with the same name as its dimension)
#' becomes an axis in the group of the coordinate variable. A domain dimension
#' without a coordinate variable becomes a [CFAxisDiscrete] in the group where
#' the dimension is defined. Dimensions that do not index the domain of any
#' variable - the string-length dimension of `NC_CHAR` variables and the vertex
#' dimension of boundary variables - do not get an axis.
#' @param root The root CF group.
#' @return A list with the axes, in no particular order. Scalar axes are not
#'   included.
#' @noRd
.buildAxes <- function(root) {
  ncvars <- .listNCvars(root$NC)

  # Coordinate variables
  cvs <- Filter(function(v) v$ndims == 1L && v$name == v$group$find_dim_by_id(v$dimids)$name, ncvars)
  axes <- lapply(cvs, function(v) .makeAxis(v$group$CF, v))

  # Discrete axes for domain dimensions without a coordinate variable
  bnds <- .boundsVariables(ncvars)
  dom <- lapply(ncvars, function(v) if (!(v$fullname %in% bnds)) .domainDimids(v))
  need <- setdiff(unlist(dom), sapply(cvs, function(v) v$dimids))
  if (length(need))
    axes <- c(axes, .makeDiscreteAxes(root$NC, need))

  axes
}

# The dimension ids of a NC variable that index its domain: all dimensions
# except the string-length dimension of a NC_CHAR variable, which is the first
# dimension in R order.
.domainDimids <- function(v) {
  d <- v$dimids
  if (v$vtype == "NC_CHAR" && length(d)) d[-1L] else d
}

# Full names of the NC variables that are referenced from a "bounds" or
# "climatology" attribute of another NC variable.
.boundsVariables <- function(ncvars) {
  unlist(lapply(ncvars, function(v) {
    nm <- v$attribute("bounds")
    clim <- length(nm) > 1L || !is.character(nm) || is.na(nm) # "bounds" attribute may have other information such as lat/long
    if (clim)
      nm <- v$attribute("climatology")
    if (is.character(nm) && length(nm) == 1L && !is.na(nm)) {
      obj <- v$group$find_by_name(nm)
      if (inherits(obj, "NCVariable")) obj$fullname
      else if (!clim) # An unmatched climatology is reported when the time axis is made
        warning("Unmatched `bounds` value '", nm, "' found in variable '", v$name, "'", call. = FALSE)
    }
  }), use.names = FALSE)
}

# Create a CFAxisDiscrete for each dimension in `dimids`, in the CF group where
# the dimension is defined. Argument `nc` is the NC group to start the search
# from, descending into subgroups.
.makeDiscreteAxes <- function(nc, dimids) {
  axes <- lapply(nc$NCdims, function(d) {
    if (d$id %in% dimids) {
      ax <- CFAxisDiscrete$new(d$name, nc$CF, count = d$length)
      ax$dimid <- d$id
      ax
    }
  })
  c(axes[lengths(axes) > 0L], unlist(lapply(nc$subgroups, .makeDiscreteAxes, dimids = dimids)))
}

# Create an `CFAxis` from an NC variable and dimension
#
# This method creates the various kinds of axes.
#
# @param grp CF group to place the axis in.
# @param var `NCVariable` instance to create the axis from.
#
# @return An instance of `CFAxis`.
# @noRd
.makeAxis <- function(grp, var) {
  # Dimension values - can't handle integer64
  vals <- try(if (var$vtype %in% c("NC_INT64", "NCUINT64"))
    RNetCDF::var.get.nc(var$group$handle, var$name, collapse = FALSE, unpack = TRUE, fitnum = FALSE)
  else
    RNetCDF::var.get.nc(var$group$handle, var$name, collapse = FALSE, unpack = TRUE, fitnum = TRUE), silent = TRUE)
  if (inherits(vals, "try-error")) {
    # No dimension values so it's an identity axis
    d <- var$group$find_dim_by_id(var$dimids[[1L]])
    return(CFAxisDiscrete$new(var, grp, count = d$length))
  } else if (length(dim(vals)) == 1L)
    dim(vals) <- NULL

  # Character coordinates, with or without attributes
  if (var$vtype %in% c("NC_CHAR", "NC_STRING"))
    return(CFAxisCharacter$new(var, grp, values = vals))

  # Does `var` have attributes?
  if (!nrow(var$attributes))
    return(CFAxisNumeric$new(var, grp, values = vals))

  # Read some useful attributes
  orient   <- var$attribute("axis")
  standard <- var$attribute("standard_name")
  units    <- var$attribute("units")

  # See if we can make time
  tax <- try(CFAxisTime$new(var, grp, vals), silent = TRUE)
  if (!inherits(tax, "try-error")) return(tax)

  # Read the boundary values
  bnds <- .readBounds(grp, var$attribute("bounds"))

  # Create the axis based on units
  axis <- if (!is.na(units)) {
    if (grepl("^degree(s?)(_?)(east|E)$", units))
      CFAxisLongitude$new(var, grp, values = vals)
    else if (grepl("^degree(s?)(_?)(north|N)$", units))
      CFAxisLatitude$new(var, grp, values = vals)
    else if (requireNamespace("units", quietly = TRUE) && units::ud_are_convertible(units, "bar"))
      CFAxisVertical$new(var, grp, values = vals)
    else
      NULL
  }
  if (is.null(axis) && !is.na(standard)) {
    axis <- switch(standard,
                   "longitude" = CFAxisLongitude$new(var, grp, values = vals),
                   "latitude"  = CFAxisLatitude$new(var, grp, values = vals),
                   "projection_x_coordinate" = CFAxisNumeric$new(var, grp, values = vals, orientation = "X"),
                   "projection_y_coordinate" = CFAxisNumeric$new(var, grp, values = vals, orientation = "Y"),
                   NULL)
    if (is.null(axis) && (standard %in% Z_parametric_standard_names || !is.na(var$attribute("positive"))))
      axis <- CFAxisVertical$new(var, grp, values = vals)
  }
  if (is.na(orient)) orient <- ""
  if (is.null(axis)) {
    axis <- CFAxisNumeric$new(var, grp, values = vals, orientation = orient)
  }

  axis$bounds <- bnds
  axis
}

#' Make CF constructs for "coordinates" references
#'
#' NC variables are scanned for a "coordinates" attribute (which must reference
#' a data variable, domain variable or geometry container variable). If not
#' already present, the NC variable referenced is converted into one of 3
#' objects, depending on context: 1. An axis for a scalar coordinate variable in
#' the group where its NC variable is located; 2. A label variable in the group
#' where its NC variable is located; multiple label coordinates (such as in the
#' case of taxon name and identifier) are stored in a single label variable; 3.
#' A long-lat auxiliary coordinate variable when both a longitude and latitude
#' NC variable are found, in the group of the longitude NC variable.
#' @param grp The CF group to scan.
#' @param axes List of available CF axes to use with the long-lat grids.
#' @return Nothing. `CFAxis`, `CFLabel` and `CFAuxiliaryLongLat` instances are
#'   created in the CF groups corresponding to where the NC variables are found.
#'   These will later be picked up when `CFVariable` instances are created.
#' @noRd
.makeCoordinates <- function(grp, axes) {
  vars <- grp$NC$NCvars
  if (length(vars) > 0L) {
    # Scan each unused NCVariable for the "coordinates" attribute and process.
    # The NCVariable must have dimensions.
    for (refid in seq_along(vars)) {
      v <- vars[[refid]]
      if (length(vdimids <- v$dimids) && !is.na(coords <- v$attribute("coordinates"))) {
        coords <- strsplit(coords, " ", fixed = TRUE)[[1L]]
        varLon <- varLat <- bndsLon <- bndsLat <- NA
        for (cid in seq_along(coords)) {
          found_one <- FALSE
          aux <- grp$NC$find_dimvar_by_name(coords[cid])
          if (!is.null(aux)) {
            nd <- aux$ndims
            bounds <- aux$attribute("bounds")

            # If aux is a 2D NCVariable having an attribute "units" with value
            # "degrees_east" or "degrees_north" it is a longitude or latitude,
            # respectively. Record the fact and move on.
            # This also allows for higher-dimensional NCVariables but those
            # additional dimensions will get dropped.
            if (nd >= 2L && !is.na(units <- aux$attribute("units"))) {
              if (grepl("^degree(s?)(_?)(east|E)$", units)) {
                varLon <- aux
                bndsLon <- .readBounds(aux$group$CF, bounds, 2L)
                found_one <- TRUE
              } else if (grepl("^degree(s?)(_?)(north|N)$", units)) {
                varLat <- aux
                bndsLat <- .readBounds(aux$group$CF, bounds, 2L)
                found_one <- TRUE
              }
            }

            if (!found_one) {
              if (nd > 0L && aux$vtype %in% c("NC_CHAR", "NC_STRING")) {
                # Label
                CFLabel$new(aux, aux$group$CF)
                found_one <- TRUE
              } else if (nd < 2L) {
                # Scalar or auxiliary coordinate with a single dimension: make an axis out of it if it doesn't already exist.
                if (is.null(grp$find_by_name(aux$name))) {
                  .makeAxis(aux$group$CF, aux)
                  found_one <- TRUE
                }
              }
            }
          }

          if (!found_one && !length(aux$CF))
            warning("Unmatched `coordinates` value '", coords[cid], "' found in variable '", v$name, "'", call. = FALSE)
        }

        # Make a CFAuxiliaryLongLat if we have found a varLon and a varLat and
        # they have identical dimensions, in the varLon CF group, but only if it
        # doesn't already exist.
        if ((inherits(varLon, "NCVariable") && inherits(varLat, "NCVariable")) &&
            identical(varLon$dimids, varLat$dimids) &&
            is.null(varLon$group$CF$find_by_name(paste(varLon$name, varLat$name, sep = "_")))) {
          ax <- .buildVariableAxisList(varLon, axes)
          lon <- CFVariable$new(varLon, NULL, ax) # Don't add the auxiliary grids to the output
          lat <- CFVariable$new(varLat, NULL, ax) # group else they'll be considered data variables
          ll <- CFAuxiliaryLongLat$new(lon, lat, bndsLon, bndsLat)
          varLon$group$CF$add_CF_object(ll)
        }
      }
    }
  }

  # Descend into subgroups
  if (length(grp$subgroups))
    lapply(grp$subgroups, function(g) .makeCoordinates(g, axes))
}

#' Make CF constructs for "ancillary_variables" references
#'
#' NC variables are scanned for an "ancillary_variables" attribute (which must
#' reference data variables). If not already present, the NC variable referenced
#' is converted into a data variable and associated with the referring data
#' variable (and not separately).
#' @param grp The group to scan.
#' @param axes List of available CF axes to use with the ancillary variables.
#' @return Nothing. `CFVariable` instances are created in the groups where the
#'   NC variables are found. These will later be picked up when referring
#'   `CFVariable` instances are created.
#' @noRd
.makeAncillary <- function(grp, axes) {
  vars <- grp$NC$NCvars
  if (length(vars) > 0L)
    for (refid in seq_along(vars)) {
      v <- vars[[refid]]
      if (!is.na(ancillary <- v$attribute("ancillary_variables"))) {
        ancillary <- strsplit(ancillary, " ", fixed = TRUE)[[1L]]
        for (aid in seq_along(ancillary)) {
          anc <- grp$NC$find_by_name(ancillary[aid])
          if (is.null(anc))
            warning("Unmatched `ancillary_variables` value '", ancillary[aid], "' found in variable '", v$name, "'", call. = FALSE)
          else if (!length(anc$CF))
            CFVariable$new(anc, anc$group$CF, .buildVariableAxisList(anc, axes))
        }
      }
    }

  # Descend into subgroups
  if (length(grp$subgroups))
    lapply(grp$subgroups, function(g) .makeAncillary(g, axes))
}

#' @description Configure the formula terms of a parametric vertical axis. If
#'   the vertical axis has a `formula_terms` attribute it has a parametric
#'   coordinate space that is calculated from the formula terms. This method
#'   sets up the axis instance to calculate the physical coordinate space
#'   (but it does not do the actual calculation; access the
#'   `parametric_coordinates` field of the vertical axis to get the physical
#'   coordinates).
#' @param axes List of `CFAxis` instances to use with the formula term objects.
#' @return Nothing. Any parametric vertical axes in the argument `axes` will be
#'   modified in place.
#' @noRd
.configureParametricTerms <- function(axes) {
  lapply(axes, function(ax) {
    if (inherits(ax, "CFAxisVertical") && !is.na(ft <- ax$attribute("formula_terms"))) {
      ft <- trimws(strsplit(ft, " ")[[1L]], whitespace = ":")
      dim(ft) <- c(2, length(ft) * 0.5)
      rownames(ft) <- c("term", "variable")
      ft <- as.data.frame(t(ft))
      ft$param <- lapply(ft$variable, function(v) {
        if (v == ax$name) NULL
        else {
          ncvar <- ax$NC$group$find_by_name(v)
          if (is.null(ncvar)) {
            # Term not on file: no data, so a value of 0, not added to a group
            CFVerticalParametricTerm$new(v, NULL, list())
          } else {
            local_axes <- .buildVariableAxisList(ncvar, axes)
            CFVerticalParametricTerm$new(ncvar, ax$group, local_axes)
          }
        }
      })
      ax$set_parametric_terms(ax$attribute("standard_name"), ft)
      .claimTermBounds(ax, ft)
    }
  })
}

# Make a CFBounds instance for the boundary variables of the formula terms `ft`
# of vertical axis `ax`, so that they are not taken for data variables. These
# are named in the "formula_terms" of the boundary variable of the axis or in the
# "bounds" attribute of the terms.
.claimTermBounds <- function(ax, ft) {
  grp <- ax$NC$group
  bnds <- if (!is.na(nm <- ax$attribute("bounds"))) grp$find_by_name(nm)
  bnds_ft <- if (inherits(bnds, "NCVariable") && !is.na(a <- bnds$attribute("formula_terms")))
    strsplit(trimws(gsub(":", " ", a, fixed = TRUE)), "\\s+")[[1L]][c(FALSE, TRUE)]
  term_bnds <- lapply(ft$variable, function(v) {
    var <- grp$find_by_name(v)
    if (inherits(var, "NCVariable") && !is.na(b <- var$attribute("bounds"))) b
  })
  # The same variable may be a term of both the coordinates and the boundaries
  for (nm in setdiff(c(bnds_ft, unlist(term_bnds)), ft$variable)) {
    var <- grp$find_by_name(nm)
    if (inherits(var, "NCVariable") && !length(var$CF))
      .readBounds(ax$group, nm)
  }
}

#' Make CF constructs for "cell_measures" references
#'
#' NC variables are scanned for a "cell_measures" attribute (which must be a
#' data variable or domain variable). The NC variable referenced is converted
#' into a `CFCellMeasure` instance, in the CF group associated with that NC
#' variable.
#'
#' The "cell_measures" may also be located in an external file. It is up to the
#' caller to link to any such external file.
#'
#' @param grp The CF group to scan.
#' @param axes List of available CF axes to use with the cell measure variables.
#'
#' @return Nothing. `CFCellMeasure` instances are created in the group where the
#'   referenced NC variable is found. These will later be picked up when
#'   CFvariables are created.
#' @noRd
.makeCellMeasures <- function(grp, axes) {
  vars <- grp$NC$NCvars
  if (length(vars) > 0L) {
    # Scan each unused NCVariable for the "cell_measures" attribute and process.
    for (refid in seq_along(vars)) {
      v <- vars[[refid]]
      if (!length(v$CF) && !is.na(meas <- v$attribute("cell_measures"))) {
        meas <- trimws(strsplit(meas, " ", fixed = TRUE)[[1L]], whitespace = "[ \t\r\n\\:]")
        meas <- meas[which(nzchar(meas))]
        for (m in 1:(length(meas) * 0.5)) {
          nm <- grp$NC$find_by_name(meas[m * 2L])
          if (is.null(nm)) {
            # External variable
            root <- grp$root
            ev <- root$attribute("external_variables")
            if (is.na(ev) || !(meas[m * 2L] %in% trimws(strsplit(ev, " ", fixed = TRUE)[[1L]]))) {
              warning("Unmatched `cell_measures` value '", meas[m * 2L], "' found in variable '", v$name, "'.", call. = FALSE)
            } else
              root$add_CF_object(CFCellMeasure$new(meas[m * 2L - 1L], meas[m * 2L]), silent = TRUE)
          } else if (!length(nm$CF)) {
            # Cell measures variable is internal and not yet created
            ax <- .buildVariableAxisList(nm, axes)
            cm <- CFCellMeasure$new(meas[m * 2L - 1L], meas[m * 2L], nm, ax)
            nm$group$CF$add_CF_object(cm)
          }
        }
      }
    }
  }

  # Descend into subgroups
  if (grp$has_subgroups)
    lapply(grp$subgroups, function(g) .makeCellMeasures(g, axes))
}

#' Make CRS instances for "grid_mapping" references
#'
#' NC variables are scanned for a "grid_mapping_name" attribute. The NC variable
#' referenced is converted into a CFGridMapping instance in the group where its
#' NC variable is located.
#' @param grp The CF group to scan.
#' @return Nothing. CFGridMapping instances are created in the groups where the
#'   NC variables are found. These will later be picked up when CFvariables are
#'   created.
#' @noRd
.makeCRS <- function(grp) {
  vars <- grp$NC$NCvars
  if (length(vars) > 0L) {
    # Scan each unused NCVariable for the "grid_mapping_name" property and process.
    for (refid in seq_along(vars)) {
      v <- vars[[refid]]
      if (!length(v$CF) && !is.na(gm <- v$attribute("grid_mapping_name")))
        CFGridMapping$new(v, grp)
    }
  }

  # Descend into subgroups
  if (grp$has_subgroups)
    lapply(grp$subgroups, function(g) .makeCRS(g))
}

# Utility function to read bounds values
# grp - the current CF group being processed
# bounds - the name of the boundary variable, or NA if no bounds attribute present
# owner_dims - the number of dimensions of the owning object: 1 for an axis, 2 for an aux CV grid
.readBounds <- function(grp, bounds, owner_dims = 1L) {
  if (is.na(bounds)) NULL
  else {
    NCbounds <- grp$NC$find_by_name(bounds)
    if (is.null(NCbounds)) NULL
    else CFBounds$new(NCbounds, group = grp, owner_dims = owner_dims)
  }
}

#' Build CF variables from unused dimensional NC variables
#'
#' NC variables with dimensions that do not have their `CF` property set will be
#' made into a `CFVariable`. This method is invoked recursively to travel
#' through all groups of the netCDF resource.
#'
#' @param grp The CF group to scan for unused NC variables.
#' @param axes List of available CF axes to use with the CF variables.
#' @return List of created CF variables.
#' @noRd
.buildVariables <- function(grp, axes) {
  ncvars <- grp$NC$NCvars
  if (length(ncvars) > 0L) {
    # Create variable for each unused NCVariable with dimensions
    vars <- lapply(ncvars, function(v) {
      varLon <- varLat <- ll <- NULL
      if (!length(v$CF) && v$ndims > 0L) {
        all_ax <- dim_ax <- .buildVariableAxisList(v, axes)
        ax_names <- names(dim_ax)

        # Add references to any "coordinates" of the variable
        if (!is.na(coords <- v$attribute("coordinates"))) {
          coords <- strsplit(coords, " ", fixed = TRUE)[[1L]]
          for (cid in seq_along(coords)) {
            cv <- coords[cid]
            if (cv %in% ax_names) next
            aux <- grp$find_by_name(cv)
            if (!is.null(aux) && !inherits(aux, "CFVariable")) {
              clss <- class(aux)
              if (aux$length == 1L)
                all_ax[[aux$name]] <- aux
              else if (clss[1L] == "CFLabel" || "CFAxis" %in% clss) {
                did <- if (aux$data_type == "NC_CHAR") aux$dimid[2L] else aux$dimid
                ndx <- which(sapply(dim_ax, function(x) x$dimid == did))
                if (length(ndx)) all_ax[[ndx]]$auxiliary <- aux
                else {
                  warning("Unmatched `coordinates` value '", cv, "' found in variable '", v$name, "'.", call. = FALSE)
                }
              } else {
                warning("Unmatched `coordinates` value '", cv, "' found in variable '", v$name, "'.", call. = FALSE)
              }
            } else {
              ll <- grp$NC$find_by_name(cv)
              if (!is.null(ll)) {
                units <- ll$attribute("units")
                if (!is.na(units)) {
                  if (grepl("^degree(s?)(_?)(east|E)$", units)) varLon <- ll
                  else if (grepl("^degree(s?)(_?)(north|N)$", units)) varLat <- ll
                }
              } else
                warning("Unmatched `coordinates` value '", cv, "' found in variable '", v$name, "'.", call. = FALSE)
            }
          } # coords

          if (inherits(varLon, "NCVariable") && inherits(varLat, "NCVariable"))
            ll <- varLon$group$CF$find_by_name(paste(varLon$name, varLat$name, sep = "_"))
          else ll <- NULL
        } # coordinates

        # Make the CFVariable
        var <- CFVariable$new(v, grp, all_ax)
        if (!is.null(ll)) var$gridLongLat <- ll

        # Add references to any "ancillary_variables" of the variable
        if (!is.na(ancillary <- v$attribute("ancillary_variables"))) {
          ancillary <- strsplit(ancillary, " ", fixed = TRUE)[[1L]]
          for (aid in seq_along(ancillary)) {
            anc <- grp$find_by_name(ancillary[aid])
            if (inherits(anc, "CFVariable"))
              var$add_ancillary_variable(anc)
          }
        } # ancillary variables

        # Add cell_measures
        if (!is.na(cm <- v$attribute("cell_measures"))) {
          cms <- strsplit(cm, " ", fixed = TRUE)[[1L]]
          len <- as.integer(length(cms) * 0.5)
          for (i in 1L:len) {
            cmv <- grp$find_by_name(cms[i * 2L])
            if (inherits(cmv, "CFCellMeasure")) {
              var$add_cell_measure(cmv)
              cmv$register(var)
            }
          }
        }

        # Add grid mapping
        gm <- v$attribute("grid_mapping")
        if (!is.na(gm)) {
          gm <- grp$find_by_name(gm)
          if (inherits(gm, "CFGridMapping"))
            var$crs <- gm
        }

        var
      }
    })
    vars <- vars[lengths(vars) > 0L]
  } else vars <- list()

  # Descend into subgroups
  if (length(grp$subgroups))
    vars <- append(vars, unlist(lapply(grp$subgroups, function(g) .buildVariables(g, axes))))

  vars
}

#' Build a list of axes that a NC variable references. These are being
#' referenced by a dimid from the NC variable. The string-length dimension of a
#' `NC_CHAR` variable is not included. When a dimension has axes in multiple
#' groups, the axis nearest to the NC variable is selected: in its own group,
#' else in the closest ancestor group, else the first one found.
#'
#' @param ncvar The NC variable to build the axis list for.
#' @param axes List of available CF axes to use with the CF variables.
#' @return List of axes for the NC variable, `NULL` with a warning if an axis
#'   is not found for a dimension.
#' @noRd
.buildVariableAxisList <- function(ncvar, axes) {
  dids <- .domainDimids(ncvar)
  if (!length(dids)) return(list())

  xids <- vapply(axes, function(x) as.integer(x$dimid[1L]), integer(1L))
  ax <- lapply(dids, function(did) {
    cand <- axes[which(xids == did)]
    if (length(cand) < 2L) return(cand[1L][[1L]])
    g <- ncvar$group
    while (inherits(g, "NCGroup")) {
      here <- Filter(function(a) a$group$fullname == g$fullname, cand)
      if (length(here)) return(here[[1L]])
      g <- g$parent
    }
    cand[[1L]]
  })
  if (any(miss <- vapply(ax, is.null, logical(1L)))) {
    warning(paste0("Possible variable '", ncvar$name, "' cannot be constructed because of unknown axis identifier ", dids[miss][1L]))
    return(NULL)
  }
  names(ax) <- sapply(ax, function(x) x$name)
  ax
}

# Read the attributes for a group or a variable
.readAttributes <- function(h, name, num) {
  if (num < 1L) return(data.frame())
  atts <- do.call(rbind, lapply(0L:(num - 1L), function (a) as.data.frame(RNetCDF::att.inq.nc(h, name, a))))
  atts$value <- lapply(0L:(num - 1L), function (a) RNetCDF::att.get.nc(h, name, a, fitnum = TRUE))
  atts
}
