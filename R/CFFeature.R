#' @include CFObject.R
NULL

# Access to the private environment of an R6 object of a sibling class in this
# package. Used by the classes of a discrete sampling geometry, which share the
# structure held by their CFFeatureCollection.
.private <- function(obj) obj$.__enclos_env__$private

#' A feature in a discrete sampling geometry
#'
#' @description This class represents a single feature of a
#'   [CFFeatureCollection]: one station of a `timeSeries`, one trajectory, one
#'   profile, and so on. In relational terms, a feature is a row of the
#'   instance table, together with the rows of the observation table (and, in a
#'   nested feature type, the profile table) that refer to it. In a nested
#'   feature type, a station or trajectory has features of its own: its
#'   profiles.
#'
#'   A feature has no data of its own. Its properties are the values of its
#'   instance variables and, for a profile, those of its station or
#'   trajectory. Its
#'   observations are read from the netCDF resource on request, through the
#'   collection that it belongs to.
#'
#'   Instances of this class are created by the collection, through methods
#'   `features()` and `find_by_name()`, or by the `[[` operator on a
#'   [CFDataset]; it is not useful to call the constructor directly.
#'
#' @details Methods `profiles()`, `observations()` and `data.table()` fail
#'   with an error when `vars` names a variable that is not in the table.
#'   Method `profiles()` fails with an error when the feature is not a station
#'   or trajectory of a nested feature type. Method `subset()` fails with an error under the
#'   conditions given for that method in [CFFeatureCollection].

#'
#' @docType class
#' @export
CFFeature <- R6::R6Class("CFFeature",
  inherit = CFObject,
  cloneable = FALSE,
  private = list(
    # The collection that this feature is part of.
    .collection = NULL,

    # The level of the feature in the collection and its index along the
    # dimension of the level (1 for a scalar level).
    .level = 0L,
    .index = 0L,

    # The row index matrices of all levels, restricted to this feature.
    # Computed on first use.
    .rows = NULL,

    # The private environment of the collection.
    cp = function() .private(private$.collection),

    # The rows of all levels for this feature.
    scope = function() {
      if (is.null(private$.rows))
        private$.rows <- private$cp()$scope_rows(private$.level, private$.index)
      private$.rows
    }
  ),
  public = list(
    #' @description Create a new feature. This method is called by the
    #'   [CFFeatureCollection] that the feature belongs to.
    #' @param collection The [CFFeatureCollection] of the feature.
    #' @param level The level of the feature in the collection.
    #' @param index The index of the feature along the dimension of the level.
    #' @return An instance of this class.
    initialize = function(collection, level, index) {
      super$initialize("feature")
      private$.collection <- collection
      private$.level <- level
      private$.index <- index
      private$.name <- as.character(private$cp()$ids(level)[index])
    },

    #' @description Summary of the feature printed to the console.
    #' @param ... Ignored.
    print = function(...) {
      cat("<Feature>", self$featureType, self$name, "\n")
      R <- private$scope()
      nlev <- length(R)
      if (private$.level + 1L < nlev)
        cat("Profiles     :", nrow(R[[private$.level + 1L]]), "\n")
      if (private$.level < nlev)
        cat("Observations :", nrow(R[[nlev]]), "\n")
      p <- self$properties
      if (length(p)) {
        cat("\nProperties:\n")
        vals <- vapply(p, function(v) format(v), character(1L))
        print(data.frame(property = names(p), value = vals), row.names = FALSE, right = FALSE)
      }
      invisible(self)
    },

    #' @description The features of this feature. Only the stations or
    #'   trajectories of a nested feature type have features, their profiles.
    #' @return A named list of [CFFeature] instances, empty when this feature
    #'   has no features of its own.
    features = function() {
      cp <- private$cp()
      k <- private$.level + 1L
      if (!(k %in% cp$feature_levels())) return(list())
      d <- cp$.levels[[k]]$dim
      f <- lapply(unique(private$scope()[[k]][, d]), function(m) CFFeature$new(private$.collection, k, m))
      names(f) <- vapply(f, function(x) x$name, character(1L))
      f
    },

    #' @description The variables of the collection, with their values
    #'   restricted to this feature.
    #' @return A named list of [CFFeatureVariable] instances.
    variables = function() {
      vt <- private$cp()$var_table()
      vars <- lapply(seq_len(nrow(vt)), function(i)
        CFFeatureVariable$new(private$.collection, vt$name[i], vt$level[i], vt$role[i], self))
      names(vars) <- vt$name
      vars
    },

    #' @description Find a variable or a feature of this feature by its name.
    #'   Variables are searched first, with their values restricted to this
    #'   feature, then the identifiers of the features below this feature.
    #' @param name The name of a variable, or the identifier of a feature.
    #' @return A [CFFeatureVariable] or [CFFeature] instance, or `NULL` when
    #'   there is no variable or feature with the name.
    find_by_name = function(name) {
      name <- as.character(name[1L])
      cp <- private$cp()
      vt <- cp$var_table()
      if (!is.na(i <- match(name, vt$name)))
        return(CFFeatureVariable$new(private$.collection, name, vt$level[i], vt$role[i], self))

      R <- private$scope()
      for (k in setdiff(cp$feature_levels(), seq_len(private$.level))) {
        lvl <- cp$.levels[[k]]
        if (is.na(lvl$id)) next
        m <- match(name, as.character(cp$ids(k)))
        if (!is.na(m) && m %in% R[[k]][, lvl$dim])
          return(CFFeature$new(private$.collection, k, m))
      }
      NULL
    },

    #' @description Subset the feature on the values of its coordinates, as
    #'   with method `subset()` of [CFFeatureCollection].
    #' @param ... Named arguments, each a vector of two values giving the
    #'   inclusive range of a coordinate, by axis or by name.
    #' @return A new instance of this class with the selected rows, or `NULL`
    #'   when the subset leaves the feature without rows.
    subset = function(...) {
      rows <- private$cp()$restrict(private$scope(), list(...))
      if (!nrow(rows[[private$.level]])) return(NULL)
      f <- CFFeature$new(private$.collection, private$.level, private$.index)
      vp <- .private(f)
      vp$.rows <- rows
      f
    },

    #' @description The profiles of a station or trajectory of a nested
    #'   feature type, as a table in the format of method `profiles()` of
    #'   [CFFeatureCollection].
    #' @param vars Character vector with the names of the profile variables to
    #'   include, other than the identifier and the coordinates. The default
    #'   `NULL` includes all profile variables.
    #' @return A `data.table`.
    profiles = function(vars = NULL) {
      cp <- private$cp()
      k <- cp$level_of("profile")
      if (private$.level != 1L)
        stop("Only the stations or trajectories of a nested feature type have profiles.", call. = FALSE)
      cp$make_table(k, private$scope()[[k]], cp$check_vars(vars, k))
    },

    #' @description The observations of the feature, as a table in the format
    #'   of method `observations()` of [CFFeatureCollection].
    #' @param vars Character vector with the names of the data variables to
    #'   include. The default `NULL` includes all data variables.
    #' @return A `data.table`.
    observations = function(vars = NULL) {
      cp <- private$cp()
      k <- length(cp$.levels)
      cp$make_table(k, private$scope()[[k]], cp$check_vars(vars, k))
    },

    #' @description The observations of the feature, the same as method
    #'   `observations()`.
    #' @param vars See method `observations()`.
    #' @return A `data.table`.
    data.table = function(vars = NULL) {
      self$observations(vars)
    }
  ),
  active = list(
    #' @field friendlyClassName (read-only) A nice description of the class.
    friendlyClassName = function(value) {
      if (missing(value))
        "Feature"
    },

    #' @field collection (read-only) The [CFFeatureCollection] of the feature.
    collection = function(value) {
      if (missing(value))
        private$.collection
    },

    #' @field extent (read-only) A `data.frame` with the extent of the
    #'   coordinates of the feature, in the format of the `extent` field of
    #'   [CFFeatureCollection].
    extent = function(value) {
      if (missing(value))
        private$cp()$extent_of(private$scope(), seq_along(private$scope()))
    },

    #' @field featureType (read-only) The feature type of the feature. In a
    #'   nested collection, this is the type of the collection for its
    #'   stations or trajectories and "profile" for their profiles.
    featureType = function(value) {
      if (missing(value))
        private$cp()$level_type(private$.level)
    },

    #' @field feature_id (read-only) The identifier of the feature, the value
    #'   of the variable with the `cf_role` attribute of its table. When the
    #'   table has no such variable, the position of the feature in the
    #'   table.
    feature_id = function(value) {
      if (missing(value))
        private$cp()$ids(private$.level)[private$.index]
    },

    #' @field parent (read-only) The station or trajectory of a profile in a
    #'   nested collection, `NULL` for other features.
    parent = function(value) {
      if (missing(value)) {
        if (private$.level == 1L) return(NULL)
        k <- private$.level - 1L
        d <- private$cp()$.levels[[k]]$dim
        m <- if (is.na(d)) 1L else private$scope()[[k]][1L, d]
        CFFeature$new(private$.collection, k, m)
      }
    },

    #' @field properties (read-only) A named list with the values of the
    #'   identifier, coordinates and other variables of the feature and, for a
    #'   profile, of its station or trajectory. Values of variables with CF
    #'   time units are timestamps.
    properties = function(value) {
      if (missing(value)) {
        cp <- private$cp()
        k <- private$.level
        R <- private$scope()[[k]][1L, , drop = FALSE]
        cols <- unlist(lapply(cp$.levels[seq_len(k)], function(l) c(l$id, l$coords, l$vars)))
        cols <- cols[!is.na(cols)]
        p <- lapply(cols, function(nm) cp$values_of(nm, R))
        names(p) <- cols
        p
      }
    }
  )
)
