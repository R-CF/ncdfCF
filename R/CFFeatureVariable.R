#' @include CFObject.R
NULL

#' A variable in a discrete sampling geometry
#'
#' @description This class represents a variable of a [CFFeatureCollection]:
#'   an identifier, coordinate or other variable of one of the tables of the
#'   collection: the instance, profile or observation table. In relational
#'   terms, it is a column of its table, with the attributes of the netCDF
#'   variable as its metadata.
#'
#'   A variable is either scoped to its collection, giving the values for all
#'   rows of its table, or to a single [CFFeature], giving the values for the
#'   rows of its table that belong to the feature. For an instance variable of
#'   a feature, that is a single value.
#'
#'   Instances of this class are created by methods `variables()` and
#'   `find_by_name()` of [CFFeatureCollection] and [CFFeature], or by the `[[`
#'   operator on a [CFDataset]; it is not useful to call the constructor
#'   directly.
#'
#' @docType class
#' @export
CFFeatureVariable <- R6::R6Class("CFFeatureVariable",
  inherit = CFObject,
  cloneable = FALSE,
  private = list(
    # The collection of the variable, its level and role, and the feature it
    # is scoped to, if any.
    .collection = NULL,
    .level = 0L,
    .role = "",
    .feature = NULL,

    # The row index matrices of a subset of the variable, or NULL.
    .rows = NULL,

    # The row index matrices of all levels in the scope of the variable.
    scope = function() {
      if (!is.null(private$.rows)) private$.rows
      else if (!is.null(private$.feature)) .private(private$.feature)$scope()
      else .private(private$.collection)$.rows
    }
  ),
  public = list(
    #' @description Create a new variable. This method is called by the
    #'   [CFFeatureCollection] or [CFFeature] that the variable is taken from.
    #' @param collection The [CFFeatureCollection] of the variable.
    #' @param name The name of the variable.
    #' @param level The level of the variable in the collection.
    #' @param role The role of the variable: "identifier", "coordinate" or
    #'   "variable".
    #' @param feature Optional. The [CFFeature] that the variable is scoped to.
    #' @return An instance of this class.
    initialize = function(collection, name, level, role, feature = NULL) {
      nc <- .private(collection)$.ncvars[[name]]
      super$initialize("variable", attributes = nc$attributes[-1L])
      self$delete_attribute(c("_ChunkSizes", "coordinates"))
      private$.name <- name
      private$.collection <- collection
      private$.level <- level
      private$.role <- role
      private$.feature <- feature
    },

    #' @description Summary of the variable printed to the console.
    #' @param ... Arguments passed on to `print_attributes()`.
    print = function(...) {
      cat("<Feature variable>", private$.name, "\n")
      cat("Role  :", private$.role, "\n")
      cat("Table :", .private(private$.collection)$table_names()[private$.level], "\n")
      if (!is.null(private$.feature))
        cat("Feature:", private$.feature$name, "\n")
      self$print_attributes(...)
      invisible(self)
    },

    #' @description The values of the variable, for all rows of its table in
    #'   the collection or in the feature that the variable is scoped to. Data
    #'   variables are read from the netCDF resource for the covering extent of
    #'   those rows only.
    #' @return A vector with the values of the variable. For a variable with
    #'   CF time units, a character vector of timestamps in the calendar of the
    #'   variable; the offsets are available from the `time` field.
    values = function() {
      .private(private$.collection)$values_of(private$.name, private$scope()[[private$.level]])
    },

    #' @description The values of the variable as a table, together with the
    #'   identifiers, coordinates and other variables of the feature (and
    #'   profile) of each row and the identifier and coordinates of its own
    #'   table.
    #' @return A `data.table`.
    data.table = function() {
      vars <- if (private$.role == "variable") private$.name else character(0)
      .private(private$.collection)$make_table(private$.level, private$scope()[[private$.level]], vars)
    },

    #' @description Subset the variable on the values of coordinates of its
    #'   table and of the tables of its features, as with method `subset()` of
    #'   [CFFeatureCollection].
    #' @param ... Named arguments, each a vector of two values giving the
    #'   inclusive range of a coordinate, by axis or by name.
    #' @return A new instance of this class with the selected rows.
    subset = function(...) {
      rows <- .private(private$.collection)$restrict(private$scope(), list(...))
      v <- CFFeatureVariable$new(private$.collection, private$.name, private$.level, private$.role, private$.feature)
      vp <- .private(v)
      vp$.rows <- rows
      v
    }
  ),
  active = list(
    #' @field friendlyClassName (read-only) A nice description of the class.
    friendlyClassName = function(value) {
      if (missing(value))
        "Feature variable"
    },

    #' @field extent (read-only) A `data.frame` with the extent of the
    #'   coordinates of the table of the variable and of the tables of its
    #'   features, for the rows in the scope of the variable, in the format of the `extent`
    #'   field of [CFFeatureCollection].
    extent = function(value) {
      if (missing(value))
        .private(private$.collection)$extent_of(private$scope(), seq_len(private$.level))
    },

    #' @field time (read-only) For a variable with CF time units, the
    #'   `CFTime` instance that manages its values: the distinct values of the
    #'   variable in its scope, in increasing order. `NULL` for other
    #'   variables.
    time = function(value) {
      if (missing(value)) {
        cp <- .private(private$.collection)
        if (is.null(cp$.times[[private$.name]])) return(NULL)
        cp$time_of(private$.name, cp$extract(private$.name, private$scope()[[private$.level]]))
      }
    },

    #' @field table (read-only) The table of the collection that the variable
    #'   is a column of: "feature", "profile" or "observation".
    table = function(value) {
      if (missing(value))
        .private(private$.collection)$table_names()[private$.level]
    },

    #' @field role (read-only) The role of the variable: "identifier",
    #'   "coordinate" or "variable".
    role = function(value) {
      if (missing(value))
        private$.role
    },

    #' @field feature (read-only) The [CFFeature] that the variable is scoped
    #'   to, or `NULL` when the variable is scoped to its collection.
    feature = function(value) {
      if (missing(value))
        private$.feature
    }
  )
)
