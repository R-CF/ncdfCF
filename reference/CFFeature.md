# A feature in a discrete sampling geometry

This class represents a single feature of a
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md):
one station of a `timeSeries`, one trajectory, one profile, and so on.
In relational terms, a feature is a row of the instance table, together
with the rows of the observation table (and, in a nested feature type,
the profile table) that refer to it. In a nested feature type, a station
or trajectory has features of its own: its profiles.

A feature has no data of its own. Its properties are the values of its
instance variables and, for a profile, those of its station or
trajectory. Its observations are read from the netCDF resource on
request, through the collection that it belongs to.

Instances of this class are created by the collection, through methods
`features()` and `find_by_name()`, or by the `[[` operator on a
[CFDataset](https://r-cf.github.io/ncdfCF/reference/CFDataset.md); it is
not useful to call the constructor directly.

## Details

Methods `profiles()`, `observations()` and `data.table()` fail with an
error when `vars` names a variable that is not in the table. Method
`profiles()` fails with an error when the feature is not a station or
trajectory of a nested feature type. Method
[`subset()`](https://rdrr.io/r/base/subset.html) fails with an error
under the conditions given for that method in
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

## Super class

[`CFObject`](https://r-cf.github.io/ncdfCF/reference/CFObject.md) -\>
`CFFeature`

## Active bindings

- `friendlyClassName`:

  (read-only) A nice description of the class.

- `collection`:

  (read-only) The
  [CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
  of the feature.

- `extent`:

  (read-only) A `data.frame` with the extent of the coordinates of the
  feature, in the format of the `extent` field of
  [CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

- `featureType`:

  (read-only) The feature type of the feature. In a nested collection,
  this is the type of the collection for its stations or trajectories
  and "profile" for their profiles.

- `feature_id`:

  (read-only) The identifier of the feature, the value of the variable
  with the `cf_role` attribute of its table. When the table has no such
  variable, the position of the feature in the table.

- `parent`:

  (read-only) The station or trajectory of a profile in a nested
  collection, `NULL` for other features.

- `properties`:

  (read-only) A named list with the values of the identifier,
  coordinates and other variables of the feature and, for a profile, of
  its station or trajectory. Values of variables with CF time units are
  timestamps.

## Methods

### Public methods

- [`CFFeature$new()`](#method-CFFeature-initialize)

- [`CFFeature$print()`](#method-CFFeature-print)

- [`CFFeature$features()`](#method-CFFeature-features)

- [`CFFeature$variables()`](#method-CFFeature-variables)

- [`CFFeature$find_by_name()`](#method-CFFeature-find_by_name)

- [`CFFeature$subset()`](#method-CFFeature-subset)

- [`CFFeature$profiles()`](#method-CFFeature-profiles)

- [`CFFeature$observations()`](#method-CFFeature-observations)

- [`CFFeature$data.table()`](#method-CFFeature-data.table)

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

### `CFFeature$new()`

Create a new feature. This method is called by the
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
that the feature belongs to.

#### Usage

    CFFeature$new(collection, level, index)

#### Arguments

- `collection`:

  The
  [CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
  of the feature.

- `level`:

  The level of the feature in the collection.

- `index`:

  The index of the feature along the dimension of the level.

#### Returns

An instance of this class.

------------------------------------------------------------------------

### `CFFeature$print()`

Summary of the feature printed to the console.

#### Usage

    CFFeature$print(...)

#### Arguments

- `...`:

  Ignored.

------------------------------------------------------------------------

### `CFFeature$features()`

The features of this feature. Only the stations or trajectories of a
nested feature type have features, their profiles.

#### Usage

    CFFeature$features()

#### Returns

A named list of CFFeature instances, empty when this feature has no
features of its own.

------------------------------------------------------------------------

### `CFFeature$variables()`

The variables of the collection, with their values restricted to this
feature.

#### Usage

    CFFeature$variables()

#### Returns

A named list of
[CFFeatureVariable](https://r-cf.github.io/ncdfCF/reference/CFFeatureVariable.md)
instances.

------------------------------------------------------------------------

### `CFFeature$find_by_name()`

Find a variable or a feature of this feature by its name. Variables are
searched first, with their values restricted to this feature, then the
identifiers of the features below this feature.

#### Usage

    CFFeature$find_by_name(name)

#### Arguments

- `name`:

  The name of a variable, or the identifier of a feature.

#### Returns

A
[CFFeatureVariable](https://r-cf.github.io/ncdfCF/reference/CFFeatureVariable.md)
or CFFeature instance, or `NULL` when there is no variable or feature
with the name.

------------------------------------------------------------------------

### `CFFeature$subset()`

Subset the feature on the values of its coordinates, as with method
[`subset()`](https://rdrr.io/r/base/subset.html) of
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

#### Usage

    CFFeature$subset(...)

#### Arguments

- `...`:

  Named arguments, each a vector of two values giving the inclusive
  range of a coordinate, by axis or by name.

#### Returns

A new instance of this class with the selected rows, or `NULL` when the
subset leaves the feature without rows.

------------------------------------------------------------------------

### `CFFeature$profiles()`

The profiles of a station or trajectory of a nested feature type, as a
table in the format of method `profiles()` of
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

#### Usage

    CFFeature$profiles(vars = NULL)

#### Arguments

- `vars`:

  Character vector with the names of the profile variables to include,
  other than the identifier and the coordinates. The default `NULL`
  includes all profile variables.

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeature$observations()`

The observations of the feature, as a table in the format of method
`observations()` of
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md).

#### Usage

    CFFeature$observations(vars = NULL)

#### Arguments

- `vars`:

  Character vector with the names of the data variables to include. The
  default `NULL` includes all data variables.

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeature$data.table()`

The observations of the feature, the same as method `observations()`.

#### Usage

    CFFeature$data.table(vars = NULL)

#### Arguments

- `vars`:

  See method `observations()`.

#### Returns

A `data.table`.
