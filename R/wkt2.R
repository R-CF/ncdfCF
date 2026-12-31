# All functions in this file return a string that describes an component of a
# coordinate reference system, following the OGC standard available at:
# https://docs.ogc.org/is/18-010r11/18-010r11.pdf.

# The epsg_* data.frames used in the functions are contained in sysdata.rda and
# thus automatically loaded with the package.

.wkt2_id <- function(epsg_code) {
  paste0('ID["EPSG",', epsg_code, ']')
}

.wkt2_uom <- function(epsg_code, id = FALSE) {
  details <- epsg_uom[epsg_uom$uom_code == epsg_code, ]
  auth <- if (id) paste0(',', .wkt2_id(epsg_code)) else ''
  paste0(toupper(details$unit_of_meas_type), 'UNIT["', details$unit_of_meas_name, '",',
         details$factor_b / details$factor_c, auth, ']')
}

.wkt2_ellipsoid = function(epsg_code) {
  details <- epsg_ell[epsg_ell$ellipsoid_code == epsg_code, ]

  invf <- if (is.numeric(details$inv_flattening))
    details$inv_flattening
  else if (isTRUE(all.equal(details$semi_major_axis, details$semi_minor_axis)))
    0
  else
    details$semi_major_axis / (details$semi_major_axis - details$semi_minor_axis)

  paste0('ELLIPSOID["', details$ellipsoid_name, '",',
         details$semi_major_axis, ',', invf, ',',
         .wkt2_uom(details$uom_code), ',',
         .wkt2_id(details$ellipsoid_code), ']')
}

.wkt2_pm <- function(epsg_code) {
  details <- epsg_pm[epsg_pm$prime_meridian_code == epsg_code, ]
  paste0('PRIMEM["', details$prime_meridian_name, '",',
         details$greenwich_longitude, ',',
         .wkt2_uom(details$uom_code), ',',
         .wkt2_id(details$prime_meridian_code), ']')
}

.wkt2_datum_ensemble <- function(details) {
  members <- epsg_datum_ensemble[epsg_datum_ensemble$datum_ensemble_code == details$datum_code, ]

  mem <- vector("character", nrow(members))
  for (m in 1:nrow(members))
    mem[m] <- paste0('MEMBER["', members[m, "member_name"], '",',
                     .wkt2_id(members[m, "member_code"]), ']')

  m1 <- epsg_datum[epsg_datum$datum_code == members[1L, "member_code"], ]
  if (m1$datum_type == "vertical") {
    ell <- ''
    pm <- ''
  } else {
    ell <- paste0(.wkt2_ellipsoid(m1$ellipsoid_code), ',')
    pm <- paste0(',', .wkt2_pm(m1$prime_meridian_code))
  }

  paste0('ENSEMBLE["', details$datum_name, '",', paste(mem, collapse = ","), ',',
         ell, 'ENSEMBLEACCURACY[', members[1L, "ensemble_accuracy"], '],',
         .wkt2_id(details$datum_code), ']', pm)
}

.wkt2_datum_geo <- function(epsg_code = NULL, name = NULL) {
  details <- epsg_datum[epsg_datum$datum_code == epsg_code, ]
  if (details$datum_type == "ensemble") return(.wkt2_datum_ensemble(details))

  epoch <- if (is.na(details$frame_reference_epoch)) ''
  else paste0('ANCHOREPOCH[', details$frame_reference_epoch, '],')

  paste0('DATUM["', details$datum_name, '",',
         .wkt2_ellipsoid(details$ellipsoid_code), ',', epoch,
         .wkt2_id(details$datum_code), '],',
         .wkt2_pm(details$prime_meridian_code))
}

.wkt2_datum_vert <- function(epsg_code) {
  details <- epsg_datum[epsg_datum$datum_code == epsg_code, ]
  if (details$datum_type == "ensemble") return(.wkt2_datum_ensemble(details))

  paste0('VDATUM["', details$datum_name, '",', .wkt2_id(epsg_code), ']')
}

.wkt2_operation_parameters <- function(epsg_code) {
  details <- epsg_proj_op_values[epsg_proj_op_values$coord_op_code == epsg_code, ]

  params <- vector("character", nrow(details))
  for (p in 1:nrow(details)) {
    params[p] <- paste0('PARAMETER["', details[p, "parameter_name"], '",',
                        details[p, "parameter_value"], ',',
                        .wkt2_uom(details[p, "uom_code"]), ',',
                        .wkt2_id(details[p, "parameter_code"]), ']')
  }
  paste0(params, collapse = ",")
}

# Coordinate system
.wkt2_coordsys <- function(epsg_code) {
  details <- epsg_coordsys[epsg_coordsys$coord_sys_code == epsg_code, ]
  ax_details <- epsg_axes[epsg_axes$coord_sys_code == details$coord_sys_code, ]

  cs <- paste0('CS[', details$coord_sys_type, ',', details$dimension, '],')

  # if uom_code is not unique, add axis units to every axis
  add_axis_units <- length(unique(ax_details$uom_code)) > 1L

  # Describe axes
  axes <- vector("character", nrow(ax_details))
  for (ax in 1:nrow(ax_details)) {
    x <- paste0('AXIS["', ax_details[ax, "coord_axis_name"], ' (',
                ax_details[ax, "coord_axis_abbreviation"], ')",',
                ax_details[ax, "coord_axis_orientation"],
                ',ORDER[', ax, ']')
    if (add_axis_units)
      x <- paste0(x, ',', .wkt2_uom(ax_details[ax, "uom_code"]))
    axes[ax] <- paste0(x, ']')
  }
  axes <- paste(axes, collapse = ',')

  if (add_axis_units) paste0(cs, axes)
  else paste0(cs, axes, ',', .wkt2_uom(ax_details[1L, ]$uom_code))
}

# Conversion, aka projection
.wkt2_conversion <- function(epsg_code) {
  details <- epsg_proj_ops[epsg_proj_ops$coord_op_code == epsg_code, ]
  paste0('CONVERSION["', details$coord_op_name, '",METHOD["',
         details$coord_op_method_name, '",',
         .wkt2_id(details$coord_op_method_code), '],',
         .wkt2_operation_parameters(epsg_code), ',',
         .wkt2_id(epsg_code), ']')
}

.wkt2_crs_base <- function(epsg_code) {
  details <- epsg_geo_crs[epsg_geo_crs$coord_ref_sys_code == epsg_code, ]
  keyword <- if (details$coord_ref_sys_kind == "geocentric") 'BASEGEODCRS["' else 'BASEGEOGCRS["'

  paste0(keyword, details$coord_ref_sys_name, '",',
         .wkt2_datum_geo(details$datum_code), ',',
         .wkt2_id(details$coord_ref_sys_code), ']')
}

.wkt2_crs_geo <- function(epsg_code) {
  details <- epsg_geo_crs[epsg_geo_crs$coord_ref_sys_code == epsg_code, ]
  if (!nrow(details)) return('')

  keyword <- if (details$coord_ref_sys_kind == "geocentric") 'GEODCRS["' else 'GEOGCRS["'

  paste0(keyword, details$coord_ref_sys_name, '",',
         .wkt2_datum_geo(details$datum_code), ',',
         .wkt2_coordsys(details$coord_sys_code), ',',
         .wkt2_id(details$coord_ref_sys_code), ']')
}

.wkt2_crs_proj <- function(epsg_code) {
  details <- epsg_proj_crs[epsg_proj_crs$coord_ref_sys_code == epsg_code, ]
  if (!nrow(details)) return('')

  paste0('PROJCRS["', details$coord_ref_sys_name, '",',
         .wkt2_crs_base(details$base_crs_code), ',',
         .wkt2_conversion(details$projection_conv_code), ',',
         .wkt2_coordsys(details$coord_sys_code), ',',
         .wkt2_id(details$coord_ref_sys_code), ']')
}

.wkt2_crs_vert <- function(epsg_code) {
  details <- epsg_vert_crs[epsg_vert_crs$coord_ref_sys_code == epsg_code, ]
  if (!nrow(details)) return('')

  datum_code <- if (is.na(details$datum_code)) {
    dd <- epsg_vert_crs[epsg_vert_crs$coord_ref_sys_code == details$base_crs_code, ]
    if (is.na(dd$datum_code)) {
      epsg_vert_crs[epsg_vert_crs$coord_ref_sys_code == dd$base_crs_code, "datum_code"]
    } else dd$datum_code
  } else details$datum_code

  paste0('VERTCRS["', details$coord_ref_sys_name, '",',
         .wkt2_datum_vert(datum_code), ',',
         .wkt2_coordsys(details$coord_sys_code), ',',
         .wkt2_id(epsg_code), ']')
}

.wkt2_crs_compound <- function(epsg_code) {
  details <- epsg_cmpd_crs[epsg_cmpd_crs$coord_ref_sys_code == epsg_code, ]
  if (!nrow(details)) return('')

  horz <- .wkt2_crs_geo(details$cmpd_horizcrs_code)
  if (!nzchar(horz))
    horz <- .wkt2_crs_proj(details$cmpd_horizcrs_code)
  vert <- .wkt2_crs_vert(details$cmpd_vertcrs_code)

  paste0('COMPOUNDCRS["', details$coord_ref_sys_name, '",', horz, ',',
         vert, ',', .wkt2_id(details$coord_ref_sys_code), ']')
}

# The first component CRS in a COMPOUNDCRS string that starts with any of
# `keywords`, or an empty string if there is none.
.wkt2_component <- function(wkt, keywords) {
  pos <- regexpr(paste0("(?<![A-Z])(", paste(keywords, collapse = "|"), ")\\["), wkt, perl = TRUE)
  if (pos < 0L) return("")
  chars <- strsplit(substring(wkt, pos), "", fixed = TRUE)[[1L]]
  quoted <- cumsum(chars == '"') %% 2L == 1L # brackets in names do not count
  depth <- cumsum((chars == "[" & !quoted) - (chars == "]" & !quoted))
  end <- which(depth == 0L & chars == "]" & !quoted)
  if (length(end)) paste(chars[seq_len(end[1L])], collapse = "") else ""
}

# The WKT2 string of CRS `crs` for data variable `var`, for export to Zarr. When
# `var` has a parametric vertical axis, the vertical component of a compound CRS
# is left out: it applies to the computed coordinates.
.wkt2_zarr <- function(crs, var) {
  wkt <- crs$wkt2(.wkt2_axis_info(var))
  parametric <- any(vapply(var$axes, function(ax) ax$is_parametric, logical(1L)))
  if (parametric && startsWith(wkt, "COMPOUNDCRS["))
    .wkt2_component(wkt, c("PROJCRS", "GEOGCRS", "GEODCRS", "GEOGRAPHICCRS", "GEODETICCRS",
                           "PROJECTEDCRS", "BOUNDCRS", "ENGCRS"))
  else wkt
}

# The vertical CRS of heights computed from parametric coordinates, as a `list`
# with element "wkt2" and, for a well-known CRS, "code":
# * `names`: standard names of the formula terms and of the computed coordinates,
#   which tell what surface the heights are relative to.
# * `unit`: the unit of the heights, "m", "km" or "cm".
# * `crs`: the CFGridMapping of the data variable, or NULL.
# Returns NULL for heights above an ellipsoid. These do not form a vertical CRS.
.wkt2_heights <- function(names, unit, crs = NULL) {
  att <- function(nm) if (is.null(crs)) NA_character_ else crs$attribute(nm)

  # A vertical CRS given with the data
  if (!is.na(wkt <- att("crs_wkt")) && nzchar(vert <- .wkt2_component(wkt, "VERTCRS")) &&
      unit == "m" && grepl('UNIT["metre",1', vert, fixed = TRUE))
    return(list(wkt2 = vert))

  surface <- "vertical datum"
  for (nm in names[!is.na(names)]) {
    found <- c("reference_ellipsoid" = "ellipsoid", "geopotential_datum" = "geopotential datum",
               "mean_sea_level" = "Mean Sea Level", "geoid" = "geoid", "altitude" = "geoid")
    found <- found[vapply(names(found), grepl, logical(1L), x = nm, fixed = TRUE)]
    if (length(found)) {
      surface <- found[[1L]]
      break
    }
  }
  if (surface == "ellipsoid") return(NULL)

  datum <- switch(surface,
                  "geoid" = att("geoid_name"),
                  "geopotential datum" = att("geopotential_datum_name"),
                  "Mean Sea Level" = surface,
                  NA_character_)
  if (!is.na(datum) && unit == "m") {
    codes <- epsg_datum$datum_code[epsg_datum$datum_type == "vertical" &
                                   epsg_datum$datum_name %in% c(datum, paste(datum, "geoid"))]
    # Coordinate system 6499: gravity-related height, up, in metres
    code <- epsg_vert_crs$coord_ref_sys_code[epsg_vert_crs$datum_code %in% codes &
                                             epsg_vert_crs$coord_sys_code %in% 6499L]
    if (length(code) == 1L)
      return(list(code = paste0("EPSG:", code), wkt2 = .wkt2_crs_vert(code)))
  }

  if (is.na(datum)) datum <- paste("Unspecified", surface)
  uom <- c(m = '"metre",1', km = '"kilometre",1000', cm = '"centimetre",0.01')[[unit]]
  list(wkt2 = paste0('VERTCRS["Height above ', sub("^Unspecified", "unspecified", datum), '",VDATUM["', datum,
                     '"],CS[vertical,1],AXIS["gravity-related height (H)",up,LENGTHUNIT[', uom, ']]]'))
}
