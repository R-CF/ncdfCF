# Collection of features in a discrete sampling geometry

This class represents the features in a netCDF resource that uses a
discrete sampling geometry (DSG), as defined in chapter 9 of the CF
Metadata Conventions. A single class covers all feature types (`point`,
`timeSeries`, `trajectory`, `profile`, `timeSeriesProfile`,
`trajectoryProfile`) and all storage representations (orthogonal and
incomplete multidimensional arrays, contiguous and indexed ragged
arrays).

The collection consists of related tables. The *instance table* has one
row per feature (e.g. the stations of a `timeSeries`) with the instance
variables as columns; the *observation table* has one row per
observation with the data variables as columns. The nested feature types
(`timeSeriesProfile`, `trajectoryProfile`) have a *profile table* in
between. A `point` collection has only an observation table: each
observation is a feature. A file with a single feature has an instance
table of one row.

The structure of the collection - which observations belong to which
feature, the identifiers and the coordinates - is read when the netCDF
resource is opened. Data variables are read only when requested, and
then only the part of the data that covers the requested features.

An instance of this class is created by
[`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md)
when the netCDF resource has a valid `featureType` attribute. It is
available from the `collection` field of the
[CFDataset](https://r-cf.github.io/ncdfCF/reference/CFDataset.md). A
netCDF resource may hold several collections, all of the same feature
type, see
[`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md).
The name of a collection is the name of its instance dimension, e.g.
"station", or the name of its observation dimension for a `point`
collection. A collection of a single feature has no instance dimension
and is named after the dimension of its elements, e.g. "time" for a
single time series.

## Details

The structure is derived from the netCDF variables in the root group of
the resource. Ragged arrays are identified by the `sample_dimension`
attribute of a count variable (contiguous) or the `instance_dimension`
attribute of an index variable (indexed). In the absence of these, the
data is in a multidimensional representation and the tables follow from
the dimensions of the variable with the most dimensions. Padded
positions of an incomplete multidimensional representation, where all
coordinate variables that span the dimensions of two tables have missing
values, are removed.

Variables without dimensions are ignored, except in a resource with a
single feature where they are the instance variables. Variables with
dimensions that are not part of the tables of the collection are ignored
with a warning: the CF Metadata Conventions require all data variables
in the resource to be of the feature type of the collection.

Creating the collection fails with an error when:

- the `featureType` attribute does not have one of the six values
  defined by the CF Metadata Conventions (letter case is ignored);

- the tables found in the resource do not agree with the feature type;

- ragged and multidimensional representations are mixed in a way that
  does not form a single chain of tables;

- a count variable sums to more observations than its sample dimension
  holds.

Method [`subset()`](https://rdrr.io/r/base/subset.html) fails with an
error when an argument is not named, when its name matches no coordinate
or, as an axis, more than one coordinate, when the range does not have
two values, when a range given as timestamps is for a coordinate that is
not a time coordinate or has timestamps that cannot be interpreted, or
when a range is neither numeric nor timestamps.

Methods `instances()`, `profiles()` and `observations()` fail with an
error when the collection has no such table (a `point` collection has no
instance table, only the nested feature types have a profile table),
when `vars` names a variable that is not in the table, or when
`instances` matches none of the features.

## Super class

[`CFObject`](https://r-cf.github.io/ncdfCF/reference/CFObject.md) -\>
`CFFeatureCollection`

## Active bindings

- `friendlyClassName`:

  (read-only) A nice description of the class.

- `extent`:

  (read-only) A `data.frame` with the extent of the coordinates of the
  collection: name, axis ("X", "Y", "Z", "T", or "" when the axis cannot
  be determined), table ("feature", "profile" or "observation"), minimum
  and maximum value and units. Minimum and maximum are formatted as
  character strings, for a time coordinate as timestamps in its
  calendar.

- `featureType`:

  (read-only) The feature type of the collection.

- `size`:

  (read-only) The number of rows in the tables of the collection: a
  named integer vector with elements `features`, `profiles` (nested
  feature types only) and `observations`.

## Methods

### Public methods

- [`CFFeatureCollection$new()`](#method-CFFeatureCollection-initialize)

- [`CFFeatureCollection$print()`](#method-CFFeatureCollection-print)

- [`CFFeatureCollection$instances()`](#method-CFFeatureCollection-instances)

- [`CFFeatureCollection$profiles()`](#method-CFFeatureCollection-profiles)

- [`CFFeatureCollection$observations()`](#method-CFFeatureCollection-observations)

- [`CFFeatureCollection$data.table()`](#method-CFFeatureCollection-data.table)

- [`CFFeatureCollection$variables()`](#method-CFFeatureCollection-variables)

- [`CFFeatureCollection$features()`](#method-CFFeatureCollection-features)

- [`CFFeatureCollection$subset()`](#method-CFFeatureCollection-subset)

- [`CFFeatureCollection$find_by_name()`](#method-CFFeatureCollection-find_by_name)

- [`CFFeatureCollection$write_zarr()`](#method-CFFeatureCollection-write_zarr)

- [`CFFeatureCollection$clone()`](#method-CFFeatureCollection-clone)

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

### `CFFeatureCollection$new()`

Create a new feature collection from variables in the root group of a
netCDF resource. This method is called by
[`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md);
it is not useful to call it directly.

#### Usage

    CFFeatureCollection$new(grp, featureType, vars)

#### Arguments

- `grp`:

  The root [CFGroup](https://r-cf.github.io/ncdfCF/reference/CFGroup.md)
  of the data set.

- `featureType`:

  The value of the `featureType` attribute.

- `vars`:

  A list with the
  [NCVariable](https://r-cf.github.io/ncdfCF/reference/NCVariable.md)
  instances of the collection.

#### Returns

An instance of this class.

------------------------------------------------------------------------

### `CFFeatureCollection$print()`

Summary of the feature collection printed to the console.

#### Usage

    CFFeatureCollection$print(...)

#### Arguments

- `...`:

  Ignored.

------------------------------------------------------------------------

### `CFFeatureCollection$instances()`

The instance table of the collection: one row per feature, with its
identifier, coordinates and other instance variables. A `point`
collection has no instance table.

#### Usage

    CFFeatureCollection$instances(vars = NULL)

#### Arguments

- `vars`:

  Character vector with the names of the instance variables to include,
  other than the identifier and the coordinates. The default `NULL`
  includes all instance variables.

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeatureCollection$profiles()`

The profile table of a `timeSeriesProfile` or `trajectoryProfile`
collection: one row per profile, with the columns of its feature
followed by the identifier, coordinates and other variables of the
profile.

#### Usage

    CFFeatureCollection$profiles(vars = NULL, instances = NULL)

#### Arguments

- `vars`:

  Character vector with the names of the profile variables to include,
  other than the identifier and the coordinates. The default `NULL`
  includes all profile variables.

- `instances`:

  Optional. The features to extract; see method `observations()`.

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeatureCollection$observations()`

The observation table of the collection: one row per observation, with
the columns of its feature (and profile) followed by the coordinates and
data variables of the observation. Data variables are read from the
netCDF resource for the covering extent of the selected rows only.
Variables with CF time units, coordinates or not, are given as
timestamps in their calendar; the offsets are available from the `time`
field of the
[CFFeatureVariable](https://r-cf.github.io/ncdfCF/reference/CFFeatureVariable.md).

#### Usage

    CFFeatureCollection$observations(vars = NULL, instances = NULL)

#### Arguments

- `vars`:

  Character vector with the names of the data variables to include. The
  default `NULL` includes all data variables.

- `instances`:

  Optional. The features to extract. Either the values of the identifier
  variable or, for an identifier that is not numeric, the positions of
  the features. The default `NULL` extracts all features.

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeatureCollection$data.table()`

The observation table of the collection, the same as method
`observations()`.

#### Usage

    CFFeatureCollection$data.table(vars = NULL, instances = NULL)

#### Arguments

- `vars, instances`:

  See method `observations()`.

#### Returns

A `data.table`.

------------------------------------------------------------------------

### `CFFeatureCollection$variables()`

The variables of the collection: identifiers, coordinates and other
variables of all tables.

#### Usage

    CFFeatureCollection$variables()

#### Returns

A named list of
[CFFeatureVariable](https://r-cf.github.io/ncdfCF/reference/CFFeatureVariable.md)
instances.

------------------------------------------------------------------------

### `CFFeatureCollection$features()`

The features of the collection. In a nested collection, these are the
stations or trajectories; their profiles are available from the features
themselves. A
[CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md) is
created for each feature, so for a large collection it may be more
efficient to use `find_by_name()` with the identifier of the feature of
interest.

#### Usage

    CFFeatureCollection$features()

#### Returns

A named list of
[CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md)
instances.

------------------------------------------------------------------------

### `CFFeatureCollection$subset()`

Subset the collection on the values of its coordinates. Each argument
restricts the rows of the table of its coordinate to those with a value
in the given range. The restriction carries to the other tables:
observations (and profiles) of a removed feature are removed, and
features left without observations are removed. A spatial range thus
selects stations in a `timeSeries` collection, but observations in a
`trajectory` collection.

#### Usage

    CFFeatureCollection$subset(...)

#### Arguments

- `...`:

  Named arguments, each a vector of two values giving the inclusive
  range of a coordinate. The name is the axis of the coordinate ("X",
  "Y", "Z" or "T"; see the `extent` field) or the name of the
  coordinate. The range of a time coordinate may be given as timestamps,
  as character strings, `Date` or `POSIXct` values, which are
  interpreted in the calendar of the coordinate.

#### Returns

A new instance of this class with the selected rows. Data is not read:
the subset shares the structure of this collection.

------------------------------------------------------------------------

### `CFFeatureCollection$find_by_name()`

Find a variable or a feature by its name. Variables are searched first,
then the identifiers of the features and, in a nested collection, the
profiles, so in a nested collection this finds a station or trajectory
as well as a profile. Numeric identifiers are matched on their character
representation.

#### Usage

    CFFeatureCollection$find_by_name(name)

#### Arguments

- `name`:

  The name of a variable, or the identifier of a feature: a value of the
  variable with a `cf_role` attribute.

#### Returns

A
[CFFeatureVariable](https://r-cf.github.io/ncdfCF/reference/CFFeatureVariable.md)
or [CFFeature](https://r-cf.github.io/ncdfCF/reference/CFFeature.md)
instance, or `NULL` when there is no variable or feature with the name.

------------------------------------------------------------------------

### `CFFeatureCollection$write_zarr()`

Write the collection to a Zarr store as a table, using the `table`
convention of package `zarr.conventions`. The table is created in a new
group below `grp`. This method is called by `CFDataset$zarr()` for the
entire collection, which also sets the global attributes of the netCDF
resource on `grp`, but it may also be called on a subset of the
collection.

The table is the observation table of the collection: one row per
observation, with a column for every variable of the collection, as in
method `observations()` with all variables. The values of the variables
of the features (and profiles) are repeated for each of their
observations. Features without observations are therefore not written.

The `featureType` of the collection is set on the group of the table,
the attributes of the netCDF variables on the nodes of their columns,
except the attributes that describe how the data is stored in netCDF:
the ragged array attributes `sample_dimension` and `instance_dimension`,
`coordinates`, `_ChunkSizes`, and the packing and missing value
attributes `scale_factor`, `add_offset`, `_FillValue`, `missing_value`
and `_Unsigned`. Columns have the data type of their netCDF variable,
except that packed data is unpacked to the data type of its packing
attributes, and integer data that does not fit the R integer type
(unsigned 32-bit and 64-bit integers) is written as double precision
floating point values. Missing values are encoded by the `table`
convention. The `valid_min`, `valid_max` and `valid_range` attributes
are recorded as a single `valid_range` attribute, in unpacked units;
data outside of the valid range is missing in the table. A `description`
attribute becomes the description of the column.

The `cf_role` attributes are retained: they identify the columns that
identify the features. Variables with CF time units are written as their
numeric offsets, with their `units` and `calendar` attributes.

#### Usage

    CFFeatureCollection$write_zarr(grp, name = self$name)

#### Arguments

- `grp`:

  The `zarr_group` below which to create the group of the table.

- `name`:

  Optional. The name of the group of the table. The default is the name
  of the collection.

#### Details

An error is thrown when package `zarr.conventions` is not installed,
when the collection has no observations, or when `grp` already has a
node with the name of the table.

#### Returns

The `zarr_convention_table` instance of the table, invisibly.

------------------------------------------------------------------------

### `CFFeatureCollection$clone()`

The objects of this class are cloneable with this method.

#### Usage

    CFFeatureCollection$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
