#' Collection of features in a discrete sampling geometry
#'
#' @description This class represents the features in a netCDF resource that
#'   uses a discrete sampling geometry (DSG), as defined in chapter 9 of the CF
#'   Metadata Conventions. A single class covers all feature types (`point`,
#'   `timeSeries`, `trajectory`, `profile`, `timeSeriesProfile`,
#'   `trajectoryProfile`) and all storage representations (orthogonal and
#'   incomplete multidimensional arrays, contiguous and indexed ragged arrays).
#'
#'   The collection consists of related tables. The *instance table* has one
#'   row per feature (e.g. the stations of a `timeSeries`) with the instance
#'   variables as columns; the *observation table* has one row per observation
#'   with the data variables as columns. The nested feature types
#'   (`timeSeriesProfile`, `trajectoryProfile`) have a *profile table* in
#'   between. A `point` collection has only an observation table: each
#'   observation is a feature. A file with a single feature has an instance
#'   table of one row.
#'
#'   The structure of the collection - which observations belong to which
#'   feature, the identifiers and the coordinates - is read when the netCDF
#'   resource is opened. Data variables are read only when requested, and then
#'   only the part of the data that covers the requested features.
#'
#'   An instance of this class is created by [open_ncdf()] when the netCDF
#'   resource has a valid `featureType` attribute. It is available from the
#'   `collection` field of the [CFDataset]. A netCDF resource may hold several
#'   collections, all of the same feature type, see [open_ncdf()]. The name of
#'   a collection is the name of its instance dimension, e.g. "station", or
#'   the name of its observation dimension for a `point` collection. A
#'   collection of a single feature has no instance dimension and is named
#'   after the dimension of its elements, e.g. "time" for a single time
#'   series.
#'
#' @details The structure is derived from the netCDF variables in the root
#'   group of the resource. Ragged arrays are identified by the
#'   `sample_dimension` attribute of a count variable (contiguous) or the
#'   `instance_dimension` attribute of an index variable (indexed). In the
#'   absence of these, the data is in a multidimensional representation and
#'   the tables follow from the dimensions of the variable with the most
#'   dimensions. Padded positions of an incomplete multidimensional
#'   representation, where all coordinate variables that span the dimensions
#'   of two tables have missing values, are removed.
#'
#'   Variables without dimensions are ignored, except in a resource with a
#'   single feature where they are the instance variables. Variables with
#'   dimensions that are not part of the tables of the collection are ignored
#'   with a warning: the CF Metadata Conventions require all data variables in
#'   the resource to be of the feature type of the collection.
#'
#'   Creating the collection fails with an error when:
#'   * the `featureType` attribute does not have one of the six values defined
#'   by the CF Metadata Conventions (letter case is ignored);
#'   * the tables found in the resource do not agree with the feature type;
#'   * ragged and multidimensional representations are mixed in a way that
#'   does not form a single chain of tables;
#'   * a count variable sums to more observations than its sample dimension
#'   holds.
#'
#'   Method `subset()` fails with an error when an argument is not named,
#'   when its name matches no coordinate or, as an axis, more than one
#'   coordinate, when the range does not have two values, when a range given
#'   as timestamps is for a coordinate that is not a time coordinate or has
#'   timestamps that cannot be interpreted, or when a range is neither
#'   numeric nor timestamps.
#'
#'   Methods `instances()`, `profiles()` and `observations()` fail with an
#'   error when the collection has no such table (a `point` collection has no
#'   instance table, only the nested feature types have a profile table), when
#'   `vars` names a variable that is not in the table, or when `instances`
#'   matches none of the features.
#'
#' @docType class
#' @export
CFFeatureCollection <- R6::R6Class("CFFeatureCollection",
  inherit = CFObject,
  private = list(
    # The canonical feature type.
    .featureType = "",

    # The levels of the collection, from top (instances) to bottom
    # (observations). Each element is a list with fields `dim` (dimension name,
    # NA for a scalar top level), `n` (number of rows), `id` (name of the
    # cf_role variable, or NA), `coords` and `vars` (names of the coordinate
    # and other variables at the level).
    .levels = list(),

    # The links between the levels: `length(.levels) - 1` character strings,
    # each one of "single", "orthogonal", "incomplete", "contiguous" or
    # "indexed".
    .links = character(0),

    # For each level, an integer matrix with one row per row in the level and
    # one column per (non-scalar) dimension of the level and the levels above
    # it, giving the index along that dimension.
    .rows = list(),

    # The NC variables of the collection, by name.
    .ncvars = list(),

    # The values of the coordinate and identifier variables, by name, read
    # when the collection is created.
    .cache = list(),

    # A CFTime instance, with a single offset, for each variable that has
    # valid CF time units, by name.
    .times = list(),

    # Feature types and the number of levels they have.
    .types = c(point = 1L, timeSeries = 2L, trajectory = 2L, profile = 2L,
               timeSeriesProfile = 3L, trajectoryProfile = 3L),

    # The domain dimension names of a NC variable, in R order.
    dimnames_of = function(v) {
      vapply(.domainDimids(v), function(id) v$group$find_dim_by_id(id)$name, character(1L))
    },

    # Length of the dimension with name `nm`.
    dimlength = function(nm) {
      private$.ncgrp$NCdims[[nm]]$length
    },

    # The root NC group, from which all variables and dimensions are taken.
    .ncgrp = NULL,

    # Build the chain of levels and links from the NC variables. Returns a
    # list with the dimension names (top to bottom, NA for a scalar top) and
    # the link modes.
    build_chain = function(vars) {
      count_vars <- Filter(function(v) !is.na(v$attribute("sample_dimension")), vars)
      index_vars <- Filter(function(v) !is.na(v$attribute("instance_dimension")), vars)

      if (length(count_vars) || length(index_vars)) {
        # Ragged: a map from child dimension to parent dimension
        links <- c(
          lapply(count_vars, function(v) list(child = v$attribute("sample_dimension"),
                                              parent = private$dimnames_of(v), mode = "contiguous", var = v)),
          lapply(index_vars, function(v) list(child = private$dimnames_of(v),
                                              parent = v$attribute("instance_dimension"), mode = "indexed", var = v))
        )
        children <- vapply(links, function(l) l$child, character(1L))
        parents <- vapply(links, function(l) l$parent, character(1L))
        bottom <- setdiff(children, parents)
        if (length(bottom) != 1L || anyDuplicated(children))
          stop("Ragged array variables do not form a single chain of levels", call. = FALSE)
        dims <- bottom
        modes <- character(0)
        private$.link_vars <- list()
        repeat {
          ndx <- match(dims[1L], children)
          if (is.na(ndx)) break
          dims <- c(parents[ndx], dims)
          modes <- c(links[[ndx]]$mode, modes)
          private$.link_vars <- c(list(links[[ndx]]$var), private$.link_vars)
        }
      } else {
        # Multidimensional: the variable with the most dimensions sets the levels
        nd <- vapply(vars, function(v) length(.domainDimids(v)), integer(1L))
        if (!length(nd) || max(nd) == 0L)
          stop("No variables with dimensions found", call. = FALSE)
        dims <- rev(private$dimnames_of(vars[[which.max(nd)]]))
        modes <- rep("multi", length(dims) - 1L)
        private$.link_vars <- vector("list", length(modes))
      }

      expected <- private$.types[[private$.featureType]]
      if (length(dims) == expected - 1L) {
        dims <- c(NA_character_, dims)
        modes <- c("single", modes)
        private$.link_vars <- c(list(NULL), private$.link_vars)
      } else if (length(dims) != expected)
        stop("The structure of the data does not agree with featureType '", private$.featureType, "'", call. = FALSE)

      list(dims = unname(dims), modes = unname(modes))
    },

    # NC variables of the ragged links, aligned with .links.
    .link_vars = list(),

    # Read the full data of a NC variable, using the cache.
    full_values = function(nm) {
      if (is.null(private$.cache[[nm]]))
        private$.cache[[nm]] <- private$.ncvars[[nm]]$get_data()
      private$.cache[[nm]]
    },

    # The values of variable `nm` for the rows in index matrix `R`. Data is
    # read from the cache, or else from the resource for the box covering the
    # rows.
    extract = function(nm, R) {
      v <- private$.ncvars[[nm]]
      vd <- private$dimnames_of(v)
      if (!length(vd))
        return(rep(private$full_values(nm), nrow(R)))

      if (!nrow(R)) {
        # No rows: an empty vector of the type of the variable
        one <- rep(1L, length(vd))
        arr <- if (!is.null(private$.cache[[nm]])) private$.cache[[nm]]
               else if (v$vtype == "NC_CHAR") v$get_data(c(1L, one), c(NA, one))
               else v$get_data(one, one)
        return(as.vector(arr)[0L])
      }

      idx <- R[, vd, drop = FALSE]
      if (!is.null(private$.cache[[nm]])) {
        arr <- private$.cache[[nm]]
        mins <- rep(1L, length(vd))
      } else {
        mins <- apply(idx, 2L, min)
        cnt <- apply(idx, 2L, max) - mins + 1L
        if (v$vtype == "NC_CHAR")
          arr <- v$get_data(c(1L, mins), c(NA, cnt))
        else
          arr <- v$get_data(mins, cnt)
      }
      rel <- sweep(idx, 2L, mins - 1L)
      if (length(vd) == 1L) as.vector(arr)[rel[, 1L]]
      else arr[rel]
    },

    # Build the row index matrices of all levels.
    build_rows = function() {
      levels <- private$.levels
      top <- levels[[1L]]
      R <- if (is.na(top$dim)) matrix(integer(0), nrow = 1L, ncol = 0L)
           else matrix(seq_len(top$n), ncol = 1L, dimnames = list(NULL, top$dim))
      rows <- list(R)

      for (k in seq_along(private$.links)) {
        lvl <- levels[[k + 1L]]
        P <- rows[[k]]
        mode <- private$.links[k]
        if (mode %in% c("contiguous", "indexed")) {
          pdim <- levels[[k]]$dim
          lv <- private$.link_vars[[k]]$get_data()
          if (mode == "contiguous") {
            lv[is.na(lv)] <- 0L
            parent <- rep.int(seq_along(lv), lv)
            if (length(parent) > lvl$n)
              stop("Count variable '", private$.link_vars[[k]]$name,
                   "' sums to more than the length of dimension '", lvl$dim, "'", call. = FALSE)
            child <- seq_along(parent)
          } else {
            parent <- as.integer(lv) + 1L
            child <- seq_along(parent)
          }
          prow <- match(parent, P[, pdim])
          ok <- !is.na(prow)
          R <- cbind(P[prow[ok], , drop = FALSE], child[ok])
        } else {
          # Single feature or multidimensional: every parent row has n children
          np <- nrow(P)
          R <- cbind(P[rep(seq_len(np), each = lvl$n), , drop = FALSE], rep(seq_len(lvl$n), times = np))
        }
        colnames(R)[ncol(R)] <- lvl$dim

        # Incomplete multidimensional: drop padded rows
        if (mode == "multi") {
          pad <- Filter(function(nm) {
            vd <- private$dimnames_of(private$.ncvars[[nm]])
            lvl$dim %in% vd && length(vd) > 1L
          }, lvl$coords)
          if (length(pad)) {
            keep <- Reduce(`|`, lapply(pad, function(nm) !is.na(private$extract(nm, R))))
            R <- R[keep, , drop = FALSE]
            private$.links[k] <- "incomplete"
          } else
            private$.links[k] <- "orthogonal"
        }
        rows[[k + 1L]] <- R
      }
      private$.rows <- rows
    },

    # The row index matrices of all levels, restricted to the rows related to
    # index `m` along the dimension of level `k`: the rows of that level and
    # the levels below it, and their parent rows in the levels above.
    scope_rows = function(k, m) {
      dk <- private$.levels[[k]]$dim
      if (is.na(dk)) return(private$.rows)
      Rk <- private$.rows[[k]]
      Rk <- Rk[Rk[, dk] %in% m, , drop = FALSE]
      lapply(seq_along(private$.rows), function(j) {
        R <- private$.rows[[j]]
        dj <- private$.levels[[j]]$dim
        if (j >= k) R[R[, dk] %in% m, , drop = FALSE]
        else if (!is.na(dj)) R[R[, dj] %in% Rk[, dj], , drop = FALSE]
        else R
      })
    },

    # The levels whose rows are features: all levels but the observations,
    # or the single level of a point collection.
    feature_levels = function() {
      n <- length(private$.levels)
      if (n == 1L) 1L else seq_len(n - 1L)
    },

    # The feature type of the features at level `k`.
    level_type = function(k) {
      if (k == 2L && length(private$.levels) == 3L) "profile" else private$.featureType
    },

    # The identifier values of the features at level `k`, aligned with the
    # index along the dimension of the level.
    ids = function(k) {
      lvl <- private$.levels[[k]]
      if (!is.na(lvl$id)) as.vector(private$.cache[[lvl$id]])
      else if (is.na(lvl$dim)) 1L
      else seq_len(lvl$n)
    },

    # Names of all variables in the collection, with their level and role.
    var_table = function() {
      do.call(rbind, lapply(seq_along(private$.levels), function(k) {
        lvl <- private$.levels[[k]]
        nm <- c(lvl$id, lvl$coords, lvl$vars)
        role <- c(rep("identifier", length(lvl$id)), rep("coordinate", length(lvl$coords)),
                  rep("variable", length(lvl$vars)))
        keep <- !is.na(nm)
        data.frame(name = nm[keep], level = rep(k, sum(keep)), role = role[keep])
      }))
    },

    # Validate argument `vars` for the table at level `level`.
    check_vars = function(vars, level) {
      lv <- private$.levels[[level]]$vars
      if (is.null(vars))
        lv
      else if (!all(vars %in% lv))
        stop("Variable(s) not found in the ", private$table_names()[level], " table: ",
             paste(setdiff(vars, lv), collapse = ", "), call. = FALSE)
      else vars
    },

    # A data.table for rows `R` of level `level`, with the columns of the
    # levels above and variables `vars` of the level.
    make_table = function(level, R, vars) {
      lvl <- private$.levels[[level]]
      cols <- c(unlist(lapply(private$.levels[seq_len(level - 1L)], function(l) c(l$id, l$coords, l$vars))),
                lvl$id, lvl$coords, vars)
      cols <- cols[!is.na(cols)]
      out <- lapply(cols, function(nm) private$values_of(nm, R))
      names(out) <- cols
      data.table::as.data.table(out)
    },

    # The axis of coordinate `nm`: "X", "Y", "Z", "T" or "" when unknown.
    axis_of = function(nm) {
      v <- private$.ncvars[[nm]]
      ax <- toupper(v$attribute("axis"))
      if (!is.na(ax) && ax %in% c("X", "Y", "Z", "T")) return(ax)
      sn <- v$attribute("standard_name")
      if (!is.na(sn)) {
        if (sn %in% c("longitude", "grid_longitude", "projection_x_coordinate")) return("X")
        if (sn %in% c("latitude", "grid_latitude", "projection_y_coordinate")) return("Y")
        if (sn == "time") return("T")
        if (sn %in% c("depth", "altitude", "height", "air_pressure", "sea_water_pressure")) return("Z")
      }
      if (!is.na(v$attribute("positive"))) "Z" else ""
    },

    # The coordinates of the collection with their level and axis.
    coord_table = function() {
      ct <- lapply(seq_along(private$.levels), function(k) {
        cs <- private$.levels[[k]]$coords
        if (length(cs))
          data.frame(name = cs, level = k, axis = vapply(cs, private$axis_of, character(1L), USE.NAMES = FALSE))
      })
      do.call(rbind, c(list(data.frame(name = character(0), level = integer(0), axis = character(0))), ct))
    },

    # A CFTime instance for time coordinate `nm` with offsets `x`, or NULL
    # when the coordinate has no valid time units.
    cftime = function(nm, x = 0) {
      v <- private$.ncvars[[nm]]
      units <- v$attribute("units")
      if (is.na(units) || !grepl(" since ", units, fixed = TRUE)) return(NULL)
      cal <- v$attribute("calendar")
      cal <- if (is.na(cal) || cal == "gregorian") "standard" else cal
      tryCatch(CFtime::CFtime(units, cal, x), error = function(e) NULL)
    },

    # A CFTime instance with the distinct values of `x`, in increasing order,
    # for time variable `nm`, or NULL when `nm` is not a time variable.
    time_of = function(nm, x) {
      if (is.null(private$.times[[nm]])) return(NULL)
      private$cftime(nm, sort(unique(x[!is.na(x)])))
    },

    # The values of variable `nm` for the rows in index matrix `R`, with the
    # values of a time variable as timestamps.
    values_of = function(nm, R) {
      x <- private$extract(nm, R)
      tm <- private$time_of(nm, x)
      if (is.null(tm)) x
      else {
        ts <- tm$as_timestamp()
        if (is.null(ts)) rep(NA_character_, length(x))
        else ts[match(x, tm$offsets)]
      }
    },

    # The extent of the coordinates at levels `levels`, for rows `rows`.
    extent_of = function(rows, levels) {
      ct <- private$coord_table()
      ct <- ct[ct$level %in% levels, , drop = FALSE]
      rng <- vapply(seq_len(nrow(ct)), function(i) {
        x <- private$extract(ct$name[i], rows[[ct$level[i]]])
        x <- x[!is.na(x)]
        if (!length(x)) return(c(NA_character_, NA_character_))
        r <- range(x)
        tm <- if (!is.null(private$.times[[ct$name[i]]])) private$cftime(ct$name[i], r)
        if (is.null(tm)) format(r) else tm$format()
      }, character(2L))
      units <- vapply(ct$name, function(nm) {
        u <- private$.ncvars[[nm]]$attribute("units")
        if (is.na(u)) "" else u
      }, character(1L), USE.NAMES = FALSE)
      data.frame(name = ct$name, axis = ct$axis, table = private$table_names()[ct$level],
                 min = rng[1L, , drop = TRUE], max = rng[2L, , drop = TRUE], units = units)
    },

    # Convert a range argument for coordinate `nm` to numeric offsets.
    as_range = function(nm, axis, r, key) {
      if (length(r) != 2L)
        stop("The range for '", key, "' must have two values.", call. = FALSE)
      if (is.character(r) || inherits(r, c("Date", "POSIXt"))) {
        tm <- private$.times[[nm]]
        if (is.null(tm))
          stop("'", key, "' is not a time coordinate, its range must be numeric.", call. = FALSE)
        ts <- if (is.character(r)) r else format(r, "%Y-%m-%dT%H:%M:%S")
        r <- suppressWarnings(CFtime::parse_timestamps(tm, ts))$offset
        if (anyNA(r))
          stop("The range for '", key, "' has invalid timestamps.", call. = FALSE)
      } else if (!is.numeric(r))
        stop("The range for '", key, "' must be numeric or timestamps.", call. = FALSE)
      sort(r)
    },

    # Restrict the row index matrices to the rows at level `k` in `Kk`,
    # propagating to the rows of the other levels: rows below that refer to a
    # removed row are removed and rows above that no row refers to anymore
    # are removed.
    propagate = function(rows, k, Kk) {
      key <- function(R, cols)
        if (length(cols)) do.call(paste, c(lapply(cols, function(cl) R[, cl]), sep = "\r"))
        else rep("", nrow(R))
      lapply(seq_along(rows), function(j) {
        R <- rows[[j]]
        if (j == k) return(Kk)
        cols <- if (j > k) colnames(Kk) else colnames(R)
        R[key(R, cols) %in% key(Kk, cols), , drop = FALSE]
      })
    },

    # Restrict the row index matrices `rows` with the coordinate ranges in
    # list `conds`, whose names are axis letters or coordinate names.
    restrict = function(rows, conds) {
      nms <- names(conds)
      if (!length(conds) || is.null(nms) || !all(nzchar(nms)))
        stop("Coordinate ranges must be given as named arguments.", call. = FALSE)
      ct <- private$coord_table()
      for (i in seq_along(conds)) {
        key <- nms[i]
        sel <- if (key %in% ct$name) which(ct$name == key)
               else which(nzchar(ct$axis) & ct$axis == toupper(key))
        if (!length(sel))
          stop("No coordinate found for '", key, "'.", call. = FALSE)
        if (length(sel) > 1L)
          stop("Axis '", key, "' matches more than one coordinate: ",
               paste(ct$name[sel], collapse = ", "), ". Use the name of the coordinate.", call. = FALSE)
        nm <- ct$name[sel]
        k <- ct$level[sel]
        r <- private$as_range(nm, ct$axis[sel], conds[[i]], key)
        x <- private$extract(nm, rows[[k]])
        keep <- !is.na(x) & x >= r[1L] & x <= r[2L]
        rows <- private$propagate(rows, k, rows[[k]][keep, , drop = FALSE])
      }
      rows
    },

    # The names of the tables of the collection, one per level.
    table_names = function() {
      switch(length(private$.levels), "observation", c("feature", "observation"),
             c("feature", "profile", "observation"))
    },

    # The level of table `tbl` ("feature", "profile", "observation"), or an
    # error when the collection has no such table.
    level_of = function(tbl) {
      k <- match(tbl, private$table_names())
      if (is.na(k)) {
        what <- if (tbl == "feature") "an instance table" else "a profile table"
        stop("A ", private$.featureType, " collection does not have ", what, ".", call. = FALSE)
      }
      k
    },

    # The levels of the collection as a data.frame, for testing.
    level_table = function() {
      lv <- private$.levels
      .str <- function(x) if (length(x)) paste(x, collapse = ", ") else ""
      data.frame(dimension = vapply(lv, function(l) if (is.na(l$dim)) "" else l$dim, character(1L)),
                 rows = vapply(private$.rows, nrow, integer(1L)),
                 link = c("", private$.links),
                 id = vapply(lv, function(l) if (is.na(l$id)) "" else l$id, character(1L)),
                 coordinates = vapply(lv, function(l) .str(l$coords), character(1L)),
                 variables = vapply(lv, function(l) .str(l$vars), character(1L)))
    },

    # Select the rows of level `level` for top-level instances `instances`.
    select_rows = function(level, instances) {
      R <- private$.rows[[level]]
      if (is.null(instances) || is.na(private$.levels[[1L]]$dim))
        return(R)

      top <- private$.levels[[1L]]
      if (is.numeric(instances) && (is.na(top$id) || !is.numeric(private$.cache[[top$id]])))
        sel <- as.integer(instances)
      else
        sel <- which(private$.cache[[top$id]] %in% instances)
      R <- R[R[, top$dim] %in% sel, , drop = FALSE]
      if (!nrow(R))
        stop("Argument `instances` does not match any instance.", call. = FALSE)
      R
    }
  ),
  public = list(
    #' @description Create a new feature collection from variables in the
    #'   root group of a netCDF resource. This method is called by
    #'   [open_ncdf()]; it is not useful to call it directly.
    #' @param grp The root [CFGroup] of the data set.
    #' @param featureType The value of the `featureType` attribute.
    #' @param vars A list with the [NCVariable] instances of the collection.
    #' @return An instance of this class.
    initialize = function(grp, featureType, vars) {
      ft <- names(private$.types)[match(tolower(featureType), tolower(names(private$.types)))]
      if (is.na(ft))
        stop("Unknown featureType '", featureType, "'", call. = FALSE)
      super$initialize("features")
      private$.group <- grp
      private$.featureType <- ft
      self$set_attribute("featureType", "NC_CHAR", ft)

      nc <- grp$NC
      private$.ncgrp <- nc

      chain <- private$build_chain(vars)
      dims <- chain$dims
      private$.name <- dims[!is.na(dims)][1L]
      private$.links <- chain$modes

      # Assign the variables to levels
      structural <- vapply(private$.link_vars, function(v) if (is.null(v)) "" else v$name, character(1L))
      coord_names <- unique(unlist(lapply(vars, function(v) {
        crds <- v$attribute("coordinates")
        if (is.na(crds)) character(0) else strsplit(crds, " ", fixed = TRUE)[[1L]]
      })))
      levels <- lapply(dims, function(d) list(dim = d, n = if (is.na(d)) 1L else private$dimlength(d),
                                              id = NA_character_, coords = character(0L),
                                              vars = character(0L)))
      ignored <- character(0L)
      for (v in vars) {
        if (v$name %in% structural) next
        vd <- private$dimnames_of(v)
        if (!length(vd)) {
          if (!is.na(dims[1L])) next   # scalar variables only with a single feature
          lv <- 1L
        } else {
          lv <- match(vd, dims)
          if (anyNA(lv)) {             # not part of the collection
            ignored <- c(ignored, v$name)
            next
          }
          lv <- max(lv)
        }
        nm <- v$name
        private$.ncvars[[nm]] <- v
        if (!is.na(v$attribute("cf_role"))) {
          levels[[lv]]$id <- nm
          private$full_values(nm)
        } else if (nm %in% coord_names || !is.na(v$attribute("axis")) || nm %in% vd) {
          levels[[lv]]$coords <- c(levels[[lv]]$coords, nm)
          private$full_values(nm)
        } else
          levels[[lv]]$vars <- c(levels[[lv]]$vars, nm)
      }
      if (length(ignored))
        warning("Variables not part of the discrete sampling geometry are ignored: ",
                paste(ignored, collapse = ", "), call. = FALSE)
      private$.levels <- levels
      for (nm in names(private$.ncvars))
        private$.times[[nm]] <- private$cftime(nm)
      private$build_rows()
    },

    #' @description Summary of the feature collection printed to the console.
    #' @param ... Ignored.
    print = function(...) {
      cat("<Feature collection> ", self$name, " (", private$.featureType, ")\n", sep = "")
      tbl <- private$table_names()
      label <- c(feature = "Features", profile = "Profiles", observation = "Observations")[tbl]
      w <- max(nchar(label))
      for (k in seq_along(tbl)) {
        id <- private$.levels[[k]]$id
        cat(formatC(label[k], width = -w), ":", nrow(private$.rows[[k]]),
            if (!is.na(id)) paste("  identifier:", id), "\n")
      }
      # One line each for the coordinates and the other variables of each
      # table, leaving out lines that have nothing to report
      tname <- c(feature = "Feature", profile = "Profile", observation = "Observation")[tbl]
      lines <- unlist(lapply(seq_along(tbl), function(k) {
        lvl <- private$.levels[[k]]
        c(if (length(lvl$coords)) setNames(.condense_names(lvl$coords), paste(tname[k], "coordinates")),
          if (length(lvl$vars)) setNames(.condense_names(lvl$vars), paste(tname[k], "variables")))
      }))
      if (length(lines)) {
        cat("\n")
        w <- max(nchar(names(lines)))
        for (i in seq_along(lines))
          cat(formatC(names(lines)[i], width = -w), ":", lines[i], "\n")
      }
      invisible(self)
    },

    #' @description The instance table of the collection: one row per
    #'   feature, with its identifier, coordinates and other instance
    #'   variables. A `point` collection has no instance table.
    #' @param vars Character vector with the names of the instance variables
    #'   to include, other than the identifier and the coordinates. The default
    #'   `NULL` includes all instance variables.
    #' @return A `data.table`.
    instances = function(vars = NULL) {
      k <- private$level_of("feature")
      private$make_table(k, private$.rows[[k]], private$check_vars(vars, k))
    },

    #' @description The profile table of a `timeSeriesProfile` or
    #'   `trajectoryProfile` collection: one row per profile, with the columns
    #'   of its feature followed by the identifier, coordinates and other
    #'   variables of the profile.
    #' @param vars Character vector with the names of the profile variables to
    #'   include, other than the identifier and the coordinates. The default
    #'   `NULL` includes all profile variables.
    #' @param instances Optional. The features to extract; see method
    #'   `observations()`.
    #' @return A `data.table`.
    profiles = function(vars = NULL, instances = NULL) {
      k <- private$level_of("profile")
      private$make_table(k, private$select_rows(k, instances), private$check_vars(vars, k))
    },

    #' @description The observation table of the collection: one row per
    #'   observation, with the columns of its feature (and profile) followed by
    #'   the coordinates and data variables of the observation. Data variables
    #'   are read from the netCDF resource for the covering extent of the
    #'   selected rows only. Variables with CF time units, coordinates or not,
    #'   are given as timestamps in their calendar; the offsets are available
    #'   from the `time` field of the [CFFeatureVariable].
    #' @param vars Character vector with the names of the data variables to
    #'   include. The default `NULL` includes all data variables.
    #' @param instances Optional. The features to extract. Either the values
    #'   of the identifier variable or, for an identifier that is not numeric,
    #'   the positions of the features. The default `NULL` extracts all
    #'   features.
    #' @return A `data.table`.
    observations = function(vars = NULL, instances = NULL) {
      k <- length(private$.levels)
      private$make_table(k, private$select_rows(k, instances), private$check_vars(vars, k))
    },

    #' @description The observation table of the collection, the same as
    #'   method `observations()`.
    #' @param vars,instances See method `observations()`.
    #' @return A `data.table`.
    data.table = function(vars = NULL, instances = NULL) {
      self$observations(vars, instances)
    },

    #' @description The variables of the collection: identifiers, coordinates
    #'   and other variables of all tables.
    #' @return A named list of [CFFeatureVariable] instances.
    variables = function() {
      vt <- private$var_table()
      vars <- lapply(seq_len(nrow(vt)), function(i)
        CFFeatureVariable$new(self, vt$name[i], vt$level[i], vt$role[i]))
      names(vars) <- vt$name
      vars
    },

    #' @description The features of the collection. In a nested collection,
    #'   these are the stations or trajectories; their profiles are available
    #'   from the features themselves. A [CFFeature] is created
    #'   for each feature, so for a large collection it may be more efficient
    #'   to use `find_by_name()` with the identifier of the feature of
    #'   interest.
    #' @return A named list of [CFFeature] instances.
    features = function() {
      d <- private$.levels[[1L]]$dim
      idx <- if (is.na(d)) 1L else unique(private$.rows[[1L]][, d])
      f <- lapply(idx, function(m) CFFeature$new(self, 1L, m))
      names(f) <- vapply(f, function(x) x$name, character(1L))
      f
    },

    #' @description Subset the collection on the values of its coordinates.
    #'   Each argument restricts the rows of the table of its coordinate to
    #'   those with a value in the given range. The restriction carries to the
    #'   other tables: observations (and profiles) of a removed feature are
    #'   removed, and features left without observations are removed. A spatial range thus selects
    #'   stations in a `timeSeries` collection, but observations in a
    #'   `trajectory` collection.
    #' @param ... Named arguments, each a vector of two values giving the
    #'   inclusive range of a coordinate. The name is the axis of the
    #'   coordinate ("X", "Y", "Z" or "T"; see the `extent` field) or the name
    #'   of the coordinate. The range of a time coordinate may be given as
    #'   timestamps, as character strings, `Date` or `POSIXct` values, which
    #'   are interpreted in the calendar of the coordinate.
    #' @return A new instance of this class with the selected rows. Data is
    #'   not read: the subset shares the structure of this collection.
    subset = function(...) {
      rows <- private$restrict(private$.rows, list(...))
      v <- self$clone()
      vp <- .private(v)
      vp$.rows <- rows
      v
    },

    #' @description Find a variable or a feature by its name. Variables are
    #'   searched first, then the identifiers of the features and, in a nested
    #'   collection, the profiles, so in a nested collection this finds a
    #'   station or trajectory as well as a profile. Numeric identifiers are
    #'   matched on their character representation.
    #' @param name The name of a variable, or the identifier of a feature: a
    #'   value of the variable with a `cf_role` attribute.
    #' @return A [CFFeatureVariable] or [CFFeature] instance, or `NULL` when
    #'   there is no variable or feature with the name.
    find_by_name = function(name) {
      name <- as.character(name[1L])
      vt <- private$var_table()
      if (!is.na(i <- match(name, vt$name)))
        return(CFFeatureVariable$new(self, name, vt$level[i], vt$role[i]))

      for (k in private$feature_levels()) {
        lvl <- private$.levels[[k]]
        if (is.na(lvl$id)) next
        m <- match(name, as.character(private$ids(k)))
        if (!is.na(m)) return(CFFeature$new(self, k, m))
      }
      NULL
    },

    #' @description Write the collection to a Zarr store as a table, using
    #'   the `table` convention of package `zarr.conventions`. The table is
    #'   created in a new group below `grp`. This method is called by
    #'   `CFDataset$zarr()` for the entire collection, which also sets the
    #'   global attributes of the netCDF resource on `grp`, but it may also be
    #'   called on a subset of the collection.
    #'
    #'   The table is the observation table of the collection: one row per
    #'   observation, with a column for every variable of the collection, as
    #'   in method `observations()` with all variables. The values of the
    #'   variables of the features (and profiles) are repeated for each of
    #'   their observations. Features without observations are therefore not
    #'   written.
    #'
    #'   The `featureType` of the collection is set on the group of the table,
    #'   the attributes of the netCDF variables on the nodes of their columns,
    #'   except the attributes that describe how the data is stored in netCDF:
    #'   the ragged array attributes `sample_dimension` and
    #'   `instance_dimension`, `coordinates`, `_ChunkSizes`, and the packing and
    #'   missing value attributes `scale_factor`, `add_offset`, `_FillValue`,
    #'   `missing_value` and `_Unsigned`. Columns have the data type of their
    #'   netCDF variable, except that packed data is unpacked to the data type
    #'   of its packing attributes, and integer data that does not fit the R
    #'   integer type (unsigned 32-bit and 64-bit integers) is written as
    #'   double precision floating point values. Missing values are encoded by
    #'   the `table` convention. The `valid_min`, `valid_max` and `valid_range`
    #'   attributes are recorded as a single `valid_range` attribute, in
    #'   unpacked units; data outside of the valid range is missing in the
    #'   table. A `description` attribute becomes the description of the
    #'   column.
    #'
    #'   The `cf_role` attributes are retained: they identify the columns that
    #'   identify the features. Variables with CF time units are written as
    #'   their numeric offsets, with their `units` and `calendar` attributes.
    #' @details An error is thrown when package `zarr.conventions` is not
    #'   installed, when the collection has no observations, or when `grp`
    #'   already has a node with the name of the table.
    #' @param grp The `zarr_group` below which to create the group of the table.
    #' @param name Optional. The name of the group of the table. The default
    #'   is the name of the collection.
    #' @return The `zarr_convention_table` instance of the table, invisibly.
    write_zarr = function(grp, name = self$name) {
      .check_package("zarr.conventions")
      R <- private$.rows[[length(private$.rows)]]
      if (!nrow(R))
        stop("The feature collection has no observations to write.", call. = FALSE)
      if (!is.null(grp$children[[name]]))
        stop("The Zarr group already has a node named '", name, "'.", call. = FALSE)

      tgrp <- grp$add_group(name)
      tgrp$set_attribute("featureType", private$.featureType)
      tgrp$save()

      tbl <- zarr.conventions::zarr_table$new(tgrp)
      on.exit(tbl$release())
      for (v in self$variables()) {
        nm <- v$name
        nc <- private$.ncvars[[nm]]
        atts <- v$attributes_as_list(.dsg_omit_attributes)
        vr <- .cf_missing_encoding(nc)$valid_range
        if (!is.null(vr)) atts$valid_range <- as.list(vr)

        # The data type of the NC variable or, for packed data, of the packing
        # attributes (CF 8.1). Integer data read as double (unsigned and 64-bit
        # integers) is written as double.
        type <- nc$vtype
        if (nc$is_packed) {
          type <- c(nc$attribute("scale_factor", "type"), nc$attribute("add_offset", "type"))
          type <- type[!is.na(type)][1L]
        }
        dt <- netcdf_to_zarr_data_type[[type]]
        x <- private$extract(nm, R)
        if (is.double(x) && !dt %in% c("float32", "float64")) dt <- "float64"
        tbl$add_column(nm, x, description = atts$description, data_type = dt)

        node <- tbl$column_node(nm)
        for (a in setdiff(names(atts), "description"))
          node$set_attribute(a, atts[[a]])
        node$save()
      }
      invisible(tbl)
    }
  ),
  active = list(
    #' @field friendlyClassName (read-only) A nice description of the class.
    friendlyClassName = function(value) {
      if (missing(value))
        "Feature collection"
    },

    #' @field extent (read-only) A `data.frame` with the extent of the
    #'   coordinates of the collection: name, axis ("X", "Y", "Z", "T", or ""
    #'   when the axis cannot be determined), table ("feature", "profile" or
    #'   "observation"), minimum and maximum value and units. Minimum and maximum are formatted as character strings,
    #'   for a time coordinate as timestamps in its calendar.
    extent = function(value) {
      if (missing(value))
        private$extent_of(private$.rows, seq_along(private$.levels))
    },

    #' @field featureType (read-only) The feature type of the collection.
    featureType = function(value) {
      if (missing(value))
        private$.featureType
    },

    #' @field size (read-only) The number of rows in the tables of the
    #'   collection: a named integer vector with elements `features`, `profiles`
    #'   (nested feature types only) and `observations`.
    size = function(value) {
      if (missing(value))
        setNames(vapply(private$.rows, nrow, integer(1L)), paste0(private$table_names(), "s"))
    }
  )
)

# Build the feature collections of the NC variables, other than bounds
# variables, in the root group `grp` of a netCDF resource, for feature type `featureType`. Returns a named list with
# the collections.
#
# The variables are partitioned into collections by the dimensions that link
# them: the dimensions of a variable are linked, and so are the dimensions of
# a ragged array (the dimension of a count or index variable and its
# `sample_dimension` or `instance_dimension`). A set of linked dimensions with
# its variables is a collection. Variables without dimensions are part of the
# collections whose variables refer to them in their `coordinates` attribute.
#
# With only one set of linked dimensions, all variables are passed to the
# collection, as before. With more than one set, a set that does not build a
# collection, or that builds a single feature without any variables without
# dimensions, is not a collection: its variables are ignored with a warning.
# When no set builds a collection, the error of the first set is thrown.
.dsg_collections <- function(grp, featureType) {
  nc <- grp$NC
  bnds <- .boundsVariables(nc$NCvars)
  vars <- Filter(function(v) !(v$fullname %in% bnds), nc$NCvars)
  vdims <- lapply(vars, function(v)
    vapply(.domainDimids(v), function(id) nc$find_dim_by_id(id)$name, character(1L)))

  # Link the dimensions: every dimension refers to the first dimension of its
  # set
  dims <- names(nc$NCdims)
  set_of <- setNames(dims, dims)
  for (i in seq_along(vars)) {
    ragged <- c(vars[[i]]$attribute("sample_dimension"), vars[[i]]$attribute("instance_dimension"))
    d <- intersect(c(vdims[[i]], ragged), dims)
    set_of[set_of %in% set_of[d]] <- set_of[d[1L]]
  }

  has_dims <- lengths(vdims) > 0L
  var_set <- set_of[vapply(vdims, `[`, character(1L), 1L)]
  sets <- unique(var_set[has_dims])
  if (length(sets) < 2L) {
    fc <- CFFeatureCollection$new(grp, featureType, vars)
    return(setNames(list(fc), fc$name))
  }

  scalars <- vars[!has_dims]
  out <- list()
  ignored <- character(0L)
  err <- NULL
  for (s in sets) {
    sv <- vars[has_dims & var_set %in% s]
    refs <- unlist(lapply(sv, function(v) {
      crds <- v$attribute("coordinates")
      if (is.na(crds)) character(0L) else strsplit(crds, " ", fixed = TRUE)[[1L]]
    }))
    sc <- Filter(function(v) v$name %in% refs, scalars)
    fc <- tryCatch(CFFeatureCollection$new(grp, featureType, c(sv, sc)), error = function(e) {
      err <<- err %||% e
      NULL
    })
    if (is.null(fc) || (!length(sc) && is.na(.private(fc)$.levels[[1L]]$dim)))
      ignored <- c(ignored, vapply(sv, function(v) v$name, character(1L)))
    else
      out[[fc$name]] <- fc
  }
  if (!length(out)) stop(err)
  if (length(ignored))
    warning("Variables not part of the discrete sampling geometry are ignored: ",
            paste(ignored, collapse = ", "), call. = FALSE)
  out
}

# Attributes that are not written to a Zarr table: those that describe how the
# data is stored in netCDF (ragged arrays, coordinates, chunking, packing,
# missing values and the valid range, which is written as a single
# `valid_range` in unpacked units), and those that the `table` convention
# manages on the nodes of its columns.
.dsg_omit_attributes <- c("sample_dimension", "instance_dimension", "coordinates", "_ChunkSizes",
                          "scale_factor", "add_offset", "_FillValue", "missing_value", "_Unsigned",
                          "valid_min", "valid_max", "valid_range",
                          "zarr_conventions", "type", "encoding-type", "categories", "ordered", "axes")

# Condense a vector of names for printing: all names when there are few, else
# the first and last names with "..." in between and the total count.
.condense_names <- function(x, head = 3L, tail = 2L) {
  n <- length(x)
  if (n <= head + tail + 1L) paste(x, collapse = ", ")
  else paste0(paste(c(x[seq_len(head)], "...", x[(n - tail + 1L):n]), collapse = ", "), " (", n, ")")
}
