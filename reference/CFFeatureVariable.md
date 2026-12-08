# A variable in a discrete sampling geometry

This class represents a variable of a
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md):
an identifier, coordinate or other variable of one of the tables of the
collection: the instance, profile or observation table. In relational
terms, it is a column of its table, with the attributes of the netCDF
variable as its metadata.

A variable is either scoped to its collection, giving the values for all
rows of its table, or to a single
[CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md),
giving the values for the rows of its table that belong to the feature.
For an instance variable of a feature, that is a single value.

Instances of this class are created by methods `variables()` and
`find_by_name()` of
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
and [CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md),
or by the `[[` operator on a
[CFDataset](https://r-cf.github.io/ncdfCF/reference/CFDataset.md); it is
not useful to call the constructor directly.

## Super class

[`CFObject`](https://r-cf.github.io/ncdfCF/reference/CFObject.md) -\>
`CFFeatureVariable`

## Active bindings

- `friendlyClassName`:

  (read-only) A nice description of the class.

- `extent`:

  (read-only) A `data.frame` with the extent of the coordinates of the
  table of the variable and of the tables of its features, for the rows
  in the scope of the variable, in the format of the `extent` field of
  [CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

- `time`:

  (read-only) For a variable with CF time units, the `CFTime` instance
  that manages its values: the distinct values of the variable in its
  scope, in increasing order. `NULL` for other variables.

- `table`:

  (read-only) The table of the collection that the variable is a column
  of: "feature", "profile" or "observation".

- `role`:

  (read-only) The role of the variable: "identifier", "coordinate" or
  "variable".

- `feature`:

  (read-only) The
  [CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md) that
  the variable is scoped to, or `NULL` when the variable is scoped to
  its collection.

## Methods

### Public methods

- [`CFFeatureVariable$new()`](#method-CFFeatureVariable-initialize)

- [`CFFeatureVariable$print()`](#method-CFFeatureVariable-print)

- [`CFFeatureVariable$values()`](#method-CFFeatureVariable-values)

- [`CFFeatureVariable$data.table()`](#method-CFFeatureVariable-data.table)

- [`CFFeatureVariable$subset()`](#method-CFFeatureVariable-subset)

Inherited methods

- [`CFObject$append_attribute()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-append_attribute)
- [`CFObject$attach_to_group()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-attach_to_group)
- [`CFObject$attribute()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-attribute)
- [`CFObject$attributes_as_list()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-attributes_as_list)
- [`CFObject$attributes_identical()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-attributes_identical)
- [`CFObject$delete_attribute()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-delete_attribute)
- [`CFObject$detach()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-detach)
- [`CFObject$print_attributes()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-print_attributes)
- [`CFObject$set_attribute()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-set_attribute)
- [`CFObject$write_attributes()`](https://r-cf.github.io/ncdfCF/reference/CFObject.html#method-write_attributes)

------------------------------------------------------------------------

### `CFFeatureVariable$new()`

Create a new variable. This method is called by the
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
or [CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md)
that the variable is taken from.

#### Usage

    CFFeatureVariable$new(collection, name, level, role, feature = NULL)

#### Arguments

- `collection`:

  The
  [CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
  of the variable.

- `name`:

  The name of the variable.

- `level`:

  The level of the variable in the collection.

- `role`:

  The role of the variable: "identifier", "coordinate" or "variable".

- `feature`:

  Optional. The
  [CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md) that
  the variable is scoped to.

#### Returns

An instance of this class.

------------------------------------------------------------------------

### `CFFeatureVariable$print()`

Summary of the variable printed to the console.

#### Usage

    CFFeatureVariable$print(...)

#### Arguments

- `...`:

  Arguments passed on to `print_attributes()`.

------------------------------------------------------------------------

### `CFFeatureVariable$values()`

The values of the variable, for all rows of its table in the collection
or in the feature that the variable is scoped to. Data variables are
read from the netCDF resource for the covering extent of those rows
only.

#### Usage

    CFFeatureVariable$values()

#### Returns

A vector with the values of the variable. For a variable with CF time
units, a character vector of timestamps in the calendar of the variable;
the offsets are available from the `time` field.

------------------------------------------------------------------------

### `CFFeatureVariable$data.table()`

The values of the variable as a table, together with the identifiers,
coordinates and other variables of the feature (and profile) of each row
and the identifier and coordinates of its own table.

#### Usage

    CFFeatureVariable$data.table()

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeatureVariable$subset()`

Subset the variable on the values of coordinates of its table and of the
tables of its features, as with method
[`subset()`](https://rdrr.io/r/base/subset.html) of
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

#### Usage

    CFFeatureVariable$subset(...)

#### Arguments

- `...`:

  Named arguments, each a vector of two values giving the inclusive
  range of a coordinate, by axis or by name.

#### Returns

A new instance of this class with the selected rows.
