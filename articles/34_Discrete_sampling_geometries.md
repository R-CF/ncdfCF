# 4. Discrete sampling geometries

Most of the data that `ncdfCF` deals with is *gridded*: a data variable
is an array whose dimensions are axes, such as longitude, latitude and
time, and every cell of the array has a value. Typical examples of such
data are climate projection model output and satellite imagery. Many
direct observations, however, do not cover a grid. A weather station
records a time series of multiple physical parameters at one location,
an ocean glider records along the track that it travels, a ship lowers
an instrument to record a profile from the surface down. The CF Metadata
Conventions call such data [*discrete sampling geometries*
(DSG)](https://cfconventions.org/cf-conventions/cf-conventions.html#discrete-sampling-geometries).

This article explains the concepts and terminology of DSG, the six types
of features that CF defines, and how `ncdfCF` gives access to DSG data
through three classes: `CFFeatureCollection`, `CFFeature` and
`CFFeatureVariable`.

## Concepts and terminology

The most useful way to think about DSG data is as a set of related
tables, as in a relational database. A netCDF file stores the tables as
regular variables, and CF defines its own vocabulary for the parts, but
conceptually there are tables, rows, columns and keys.

![Figure 1: Relational view of a timeSeries collection. A feature is one
row of the instance table together with the rows of the element table
that refer to it.](dsg-relational.svg)

*Figure 1: Relational view of a `timeSeries` collection. A feature is
one row of the instance table together with the rows of the element
table that refer to it.*

| CF term | Meaning | Tabular equivalent |
|----|----|----|
| **collection** | All the features in a netCDF resource. CF requires all of them to be of the same type. | The database: a set of tables and their relationships. |
| **featureType** | The type of the features in the collection, given by the global attribute `featureType`. | The schema: which coordinates are constant within a feature and which vary. |
| **feature** | One coherent set of observations: one time series at one station, one trajectory, one profile. | A row of the instance table together with all rows of the element table that refer to it. |
| **instance** | One individual feature. CF uses “instance” and “feature” almost interchangeably; *instance* is used for the dimension and the variables that are indexed per feature. | A row of the instance table. |
| **element** | A single observation within a feature. | A row of the element table. |
| **instance dimension** | The netCDF dimension that indexes the features. | The surrogate key of the instance table. |
| **element dimension**, **sample dimension** | The netCDF dimension that indexes the observations. In ragged arrays it is called the sample dimension. | The surrogate key of the element table. |
| **instance variable** | A variable with one value per feature, such as the name, location or elevation of a station. | A column of the instance table. |
| **data variable** | A variable with the observed values, such as air temperature. | A column of the element table. |
| **coordinate** | A variable that locates the observations in space or time. Depending on the feature type, a coordinate is an instance variable (the location of a station) or a column of the element table (the time of an observation, the position of a glider). | A column, in the instance table or the element table. |
| **identifier** | The instance variable with the `cf_role` attribute: `timeseries_id`, `trajectory_id` or `profile_id`. | The natural key of the instance table. |
| **count variable**, **index variable** | The variables that link observations to their feature in ragged arrays: the number of observations per feature, or the feature of each observation. | The foreign key between the tables. |

`ncdfCF` uses the same tables: the **instance table** with one row per
feature, the **observation table** with one row per observation and, for
the nested feature types, a **profile table** in between. How the tables
are linked in the netCDF file is the **storage representation** of the
collection, described below; `ncdfCF` reads all representations into the
same tables.

## The six feature types

CF defines six feature types. They differ in the shape that the
observations of a single feature take in space and time, which is what
the word *geometry* in the name refers to: a feature is a set of
discrete samples along a point, a line or a surface in space-time.

![Figure 2: The sampling geometry of the six feature types. Green dots
are the individual observations.](dsg-feature-types.svg)

*Figure 2: The sampling geometry of the six feature types. Green dots
are the individual observations.*

| featureType | A feature is… | Constant within a feature | Varies within a feature | Levels |
|----|----|----|----|:--:|
| `point` | a single observation; there is no grouping | (nothing) | x, y, z, t | 1 |
| `timeSeries` | a series of observations at one location, such as a weather station | x, y, (z) | t | 2 |
| `trajectory` | a series of observations along a path, such as a glider or a ship track | (nothing) | x, y, (z), t | 2 |
| `profile` | a set of observations along a vertical line at one time, such as a CTD cast | x, y, t | z | 2 |
| `timeSeriesProfile` | a series of profiles at one location, such as a mooring | x, y | z, t (per profile) | 3 |
| `trajectoryProfile` | a series of profiles along a path, such as a glider that dives and climbs | (nothing) | x, y, t (per profile), z | 3 |

The table shows what distinguishes the feature types in relational
terms: which coordinates are columns of the instance table (they are
*functionally dependent* on the feature) and which are columns of the
element table. A `timeSeries` and a `trajectory` have the same two
tables and may even be stored identically; the difference is that the
location of a station is fixed while that of a glider is not.

The two **nested** feature types have three tables. In a
`timeSeriesProfile` the instance table holds the stations, the profile
table the profiles of each station and the observation table the
observations of each profile. CF considers the station to be the
feature, but the profiles are features in their own right as well.

![Figure 3: The three tables of a timeSeriesProfile collection. Each
profile refers to its station, each observation to its
profile.](dsg-nested.svg)

*Figure 3: The three tables of a `timeSeriesProfile` collection. Each
profile refers to its station, each observation to its profile.*

A netCDF resource may hold a **single feature**, such as one glider
deployment. CF then allows the instance dimension to be omitted, and the
instance variables are scalars. `ncdfCF` treats such a resource as a
collection whose instance table has a single row.

## Storage representations

CF allows the observations of a collection to be stored in four ways.
They are physical layouts of the same tables, and `ncdfCF` reads all of
them into the same structure, so in daily use you do not need to know
which one a netCDF resource uses. They do explain some of the variables
that you see when you look at a DSG resource with a netCDF tool, though.

![Figure 4: The four storage representations of three stations with 3, 4
and 2 observations.](dsg-storage.svg)

*Figure 4: The four storage representations of three stations with 3, 4
and 2 observations.*

- **Orthogonal multidimensional array**: A data variable is a matrix
  with the instance dimension and the element dimension. All features
  have the same element coordinates, for instance all stations report at
  the same times, so the element coordinate is a vector on the element
  dimension alone.
- **Incomplete multidimensional array**: As above, but each feature has
  its own element coordinates, stored in a matrix as well. Features with
  fewer observations are padded with missing values. `ncdfCF` removes
  the padding.
- **Contiguous ragged array**: The observations of all features are
  stored one after the other in vectors on the sample dimension, the
  observations of one feature in a contiguous block. A *count variable*
  on the instance dimension, recognised by its `sample_dimension`
  attribute, gives the length of each block.
- **Indexed ragged array**: The observations are stored in vectors on
  the sample dimension in any order, typically the order in which they
  were received. An *index variable* on the sample dimension, recognised
  by its `instance_dimension` attribute, gives the feature of each
  observation.

In a nested collection the two links between the tables each have their
own representation. A common layout for a `timeSeriesProfile`, used in
the example of this article, links the profiles to their station with an
index variable and the observations to their profile with a count
variable.

## DSG in `ncdfCF`

When
[`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md)
opens a netCDF resource with a valid `featureType` global attribute, it
reads the resource as a feature collection. All data variables in such a
resource belong to the collection (CF requires it), so no `CFVariable`
instances are created. The `collection` field of the `CFDataset` is a
list of the collections in the resource, named after their instance
dimension. Most resources hold a single collection:

``` r

ds <- open_ncdf(stations)
ds
#> <Dataset> file214d6ab4e12b 
#> Resource   : /tmp/Rtmp79hqbO/file214d6ab4e12b.nc 
#> Format     : netcdf4 
#> Collection : discrete sampling geometry 
#> Collections: station 
#> Conventions: CF-1.13 
#> Has groups : FALSE 
#> 
#> Attributes:
#>  name        type    length value     
#>  Conventions NC_CHAR  7     CF-1.13   
#>  featureType NC_CHAR 10     timeSeries
names(ds$collection)
#> [1] "station"
fc <- ds$collection$station
fc
#> <Feature collection> station (timeSeries)
#> Features     : 3   identifier: station_id 
#> Observations : 9 
#> 
#> Feature coordinates     : lon, lat, alt 
#> Observation coordinates : time 
#> Observation variables   : tas
```

Printing the collection shows its tables: the number of features and
observations, the identifier of the features, and the coordinates and
other variables of each table. Long lists of variables are shortened,
with `...` between the first and the last names. A variable belongs to
the table of its dimensions: `lon`, `lat` and `alt` are on the station
dimension, `time` and `tas` on the observation dimension. A variable is
a coordinate when it is named in the `coordinates` attribute of a data
variable or has an `axis` attribute, so the station elevation `alt` is a
coordinate of the stations. Count and index variables are part of the
structure, not of the data, and are not listed.

### Three classes

![Figure 5: The DSG classes in ncdfCF and their links to other
objects.](dsg-classes.svg)

*Figure 5: The DSG classes in `ncdfCF` and their links to other
objects.*

- **`CFFeatureCollection`** holds the tables of the collection: which
  rows of the tables belong together, and the values of the identifiers
  and coordinates. This structure is read when the resource is opened.
  Data variables are read only when they are requested, and then only
  for the extent that covers the requested rows.
- **`CFFeature`** is a single feature: a station, a trajectory, a
  profile. It is a lightweight handle into its collection, created when
  it is requested. A collection may hold tens or hundreds of thousands
  of features and creating an object for each of them would be wasteful.
- **`CFFeatureVariable`** is a variable of the collection: a column of
  one of the tables, with the attributes of the netCDF variable. Its
  values are given for the whole collection or for a single feature.

All three classes inherit from `CFObject`, so they have a `name` and
`attributes`, and methods such as `attribute()` and `print_attributes()`
that work as with any other `ncdfCF` object.

### Finding variables and features

The `[[` operator on a `CFDataset` looks for an object by name. In a DSG
data set it finds the variables of the collection and, failing that, a
feature by its identifier. In a nested collection both stations and
profiles are found by their identifier. Numeric identifiers are matched
on their character representation.

``` r

ds[["tas"]]
#> <Feature variable> tas 
#> Role  : variable 
#> Table : observation 
#> 
#> Attributes:
#>  name          type    length value                     
#>  units         NC_CHAR  4     degC                      
#>  standard_name NC_CHAR 15     air_temperature           
#>  long_name     NC_CHAR 26     daily mean air temperature
ds[["CAT02"]]
#> <Feature> timeSeries CAT02 
#> Observations : 4 
#> 
#> Properties:
#>  property   value
#>  station_id CAT02
#>  lon        2.82 
#>  lat        41.98
#>  alt        76
```

The collection itself has the same `find_by_name()` method, and lists
all of its variables and its features with `variables()` and
`features()`:

``` r

names(fc$variables())
#> [1] "station_id" "lon"        "lat"        "alt"        "time"      
#> [6] "tas"
names(fc$features())
#> [1] "CAT01" "CAT02" "CAT03"
```

### Several collections in one resource

A netCDF resource may hold more than one collection, as long as all
collections are of the feature type of the resource. A file may, for
instance, hold a network of weather stations and a set of buoys, each
with its own instance dimension, identifiers and observations.
[`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md)
finds the collections from the dimensions that link the variables: the
dimensions of a variable, and the dimensions linked by the count or
index variable of a ragged array. Each set of linked dimensions is a
collection, with its own tables and storage representation. A collection
of a single feature has no instance dimension; it is named after the
dimension of its observations and takes the scalar variables that its
data variables refer to in their `coordinates` attribute.

The `[[` operator searches the collections in turn, so variables and
features are found by name without having to know their collection.
Names of variables are unique in a netCDF resource, but the identifiers
of features in different collections need not be: the first match is
returned.

A name that is neither a variable nor a feature falls through to the
netCDF objects, as with any other data set. This gives access to the
count and index variables, for instance:

``` r

ds[["row_size"]]
#> <netCDF variable> [4] row_size
#> Group        : / 
#> Data type    : NC_INT 
#> Dimension ids: 0 
#> 
#> Attributes:
#>  name             type    length value                             
#>  sample_dimension NC_CHAR  3     obs                               
#>  long_name        NC_CHAR 34     number of observations per station
```

## Working with a collection

### Extracting data

Each table of the collection has its own method: `instances()`,
`profiles()` (nested feature types only) and `observations()`. They
return a `data.table`. The observation table has one row per
observation, and the identifiers, coordinates and other variables of the
station are repeated on each of its rows, so that the table is ready for
analysis:

``` r

fc$observations()
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT01  0.62 41.62   155 2024-07-01  27.1
#> 2:      CAT01  0.62 41.62   155 2024-07-02  28.4
#> 3:      CAT01  0.62 41.62   155 2024-07-03  29.0
#> 4:      CAT02  2.82 41.98    76 2024-07-01  25.3
#> 5:      CAT02  2.82 41.98    76 2024-07-02  26.0
#> 6:      CAT02  2.82 41.98    76 2024-07-03  26.8
#> 7:      CAT02  2.82 41.98    76 2024-07-04  27.5
#> 8:      CAT03  1.25 41.12    68 2024-07-03  26.1
#> 9:      CAT03  1.25 41.12    68 2024-07-04  26.9
```

The instance table lists the stations. Argument `vars` limits the
variables of a table and argument `instances` selects features by their
identifier. Method
[`data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html) is
a synonym for `observations()`, as with other `ncdfCF` objects, and the
`size` field gives the number of rows in each table:

``` r

fc$instances()
#>    station_id   lon   lat   alt
#>        <char> <num> <num> <num>
#> 1:      CAT01  0.62 41.62   155
#> 2:      CAT02  2.82 41.98    76
#> 3:      CAT03  1.25 41.12    68
fc$observations(instances = c("CAT01", "CAT03"))
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT01  0.62 41.62   155 2024-07-01  27.1
#> 2:      CAT01  0.62 41.62   155 2024-07-02  28.4
#> 3:      CAT01  0.62 41.62   155 2024-07-03  29.0
#> 4:      CAT03  1.25 41.12    68 2024-07-03  26.1
#> 5:      CAT03  1.25 41.12    68 2024-07-04  26.9
fc$size
#>     features observations 
#>            3            9
```

Time is given as timestamps in the calendar of the time coordinate; see
the section on time below.

### Extent

The `extent` field lists the coordinates of the collection with their
axis, table, range and units. Minimum and maximum are character strings,
and timestamps for time coordinates.

``` r

fc$extent
#>   name axis       table        min        max                 units
#> 1  lon    X     feature       0.62       2.82          degrees_east
#> 2  lat    Y     feature      41.12      41.98         degrees_north
#> 3  alt          feature         68        155                     m
#> 4 time    T observation 2024-07-01 2024-07-04 days since 2024-07-01
```

The axis is taken from the `axis` attribute of the coordinate or, when
it is absent, from its `standard_name` or `positive` attributes. The
station elevation `alt` has none of these, so it has no axis. Like any
coordinate, it can still be used for subsetting by its name.

### Subsetting

Method
[`subset()`](https://rspatial.github.io/terra/reference/subset.html)
selects the rows of a collection on the values of its coordinates. Each
argument is a range of two values for one coordinate, named by the axis
(`X`, `Y`, `Z` or `T`) or by the name of the coordinate. The range of a
time coordinate may be given as timestamps. The result is a new
collection; the original is not changed and no data is read.

``` r

w <- fc$subset(X = c(0, 2))
w
#> <Feature collection> station (timeSeries)
#> Features     : 2   identifier: station_id 
#> Observations : 5 
#> 
#> Feature coordinates     : lon, lat, alt 
#> Observation coordinates : time 
#> Observation variables   : tas
w$observations()
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT01  0.62 41.62   155 2024-07-01  27.1
#> 2:      CAT01  0.62 41.62   155 2024-07-02  28.4
#> 3:      CAT01  0.62 41.62   155 2024-07-03  29.0
#> 4:      CAT03  1.25 41.12    68 2024-07-03  26.1
#> 5:      CAT03  1.25 41.12    68 2024-07-04  26.9
```

A range applies to the table of its coordinate. In a `timeSeries` the
location is a property of the station, so a spatial range selects
stations, as above. Time is a coordinate of the observations, so a time
range selects observations, and stations without observations in the
range drop out of the result:

``` r

fc$subset(T = c("2024-07-03", "2024-07-04"))$observations()
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT01  0.62 41.62   155 2024-07-03  29.0
#> 2:      CAT02  2.82 41.98    76 2024-07-03  26.8
#> 3:      CAT02  2.82 41.98    76 2024-07-04  27.5
#> 4:      CAT03  1.25 41.12    68 2024-07-03  26.1
#> 5:      CAT03  1.25 41.12    68 2024-07-04  26.9
```

A coordinate without axis is selected by its name:

``` r

fc$subset(alt = c(0, 100))$instances()
#>    station_id   lon   lat   alt
#>        <char> <num> <num> <num>
#> 1:      CAT02  2.82 41.98    76
#> 2:      CAT03  1.25 41.12    68
```

In a `trajectory` the position is a coordinate of the observations, so
the same spatial range selects observations along the track:

``` r

gl <- open_ncdf(glider)
gl$collection$obs$subset(X = c(2.11, 2.2))$observations()
#>    trajectory_id                time   lon   lat  psal
#>           <char>              <char> <num> <num> <num>
#> 1:     glider_01 2024-07-01T01:00:00  2.12 41.31  38.0
#> 2:     glider_01 2024-07-01T02:00:00  2.15 41.33  38.0
#> 3:     glider_01 2024-07-01T03:00:00  2.19 41.34  38.1
```

Subsets can be chained, and
[`subset()`](https://rspatial.github.io/terra/reference/subset.html)
exists on features and variables too, with the same arguments. Ranges
are inclusive.

## Working with features

A `CFFeature` gives the identity of the feature, its properties and its
observations.

``` r

st <- ds[["CAT02"]]
st
#> <Feature> timeSeries CAT02 
#> Observations : 4 
#> 
#> Properties:
#>  property   value
#>  station_id CAT02
#>  lon        2.82 
#>  lat        41.98
#>  alt        76
st$properties
#> $station_id
#> [1] "CAT02"
#> 
#> $lon
#> [1] 2.82
#> 
#> $lat
#> [1] 41.98
#> 
#> $alt
#> [1] 76
st$data.table()
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT02  2.82 41.98    76 2024-07-01  25.3
#> 2:      CAT02  2.82 41.98    76 2024-07-02  26.0
#> 3:      CAT02  2.82 41.98    76 2024-07-03  26.8
#> 4:      CAT02  2.82 41.98    76 2024-07-04  27.5
```

The **properties** of a feature are the values of its instance
variables. CF has no attributes for individual features: what describes
a station are the values of its instance variables, while descriptive
metadata such as units belong to the variables. The same holds for a
single-feature file, where the global attributes of the data set
describe the one feature.

In a nested collection a station has its profiles as features of its
own, available as objects with `features()` and as a table with
`profiles()`, and each profile knows its station:

``` r

mo <- open_ncdf(moorings)
mo$collection$station
#> <Feature collection> station (timeSeriesProfile)
#> Features     : 2   identifier: station_id 
#> Profiles     : 3   identifier: profile_id 
#> Observations : 8 
#> 
#> Feature coordinates     : lon, lat 
#> Profile coordinates     : time 
#> Observation coordinates : depth 
#> Observation variables   : temp
m1 <- mo[["M1"]]
names(m1$features())
#> [1] "101" "103"
m1$profiles()
#>    station_id   lon   lat profile_id       time
#>        <char> <num> <num>      <int>     <char>
#> 1:         M1   3.2  41.8        101 2024-07-01
#> 2:         M1   3.2  41.8        103 2024-07-02
p <- mo[["103"]]
p$featureType
#> [1] "profile"
p$parent$name
#> [1] "M1"
p$data.table()
#>    station_id   lon   lat profile_id       time depth  temp
#>        <char> <num> <num>      <int>     <char> <num> <num>
#> 1:         M1   3.2  41.8        103 2024-07-02     0  24.4
#> 2:         M1   3.2  41.8        103 2024-07-02    10  21.1
```

Field `featureType` gives the type of a feature: the stations or
trajectories of a nested collection have the type of the collection,
their profiles are of type “profile”. `find_by_name()` on a feature
finds variables, with their values restricted to the feature, and the
features below it, but not features elsewhere in the collection.
[`subset()`](https://rspatial.github.io/terra/reference/subset.html) of
a feature returns the feature with the selected rows, or `NULL` when
none remain:

``` r

st$subset(T = c("2024-07-03", "2024-07-31"))$data.table()
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT02  2.82 41.98    76 2024-07-03  26.8
#> 2:      CAT02  2.82 41.98    76 2024-07-04  27.5
st$subset(T = c("2024-08-01", "2024-08-31"))
#> NULL
```

## Working with variables

A `CFFeatureVariable` is a column of one of the tables. It has the
attributes of its netCDF variable, without the `coordinates` attribute
whose information is held by the collection, a `role` (“identifier”,
“coordinate” or “variable”) and a `table` (“feature”, “profile” or
“observation”).

``` r

tas <- ds[["tas"]]
tas
#> <Feature variable> tas 
#> Role  : variable 
#> Table : observation 
#> 
#> Attributes:
#>  name          type    length value                     
#>  units         NC_CHAR  4     degC                      
#>  standard_name NC_CHAR 15     air_temperature           
#>  long_name     NC_CHAR 26     daily mean air temperature
tas$attribute("units")
#> [1] "degC"
tas$values()
#> [1] 27.1 28.4 29.0 25.3 26.0 26.8 27.5 26.1 26.9
```

Method
[`values()`](https://rspatial.github.io/terra/reference/values.html)
gives the bare values,
[`data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html) the
values together with the identifiers and coordinates of their rows. A
variable taken from a feature is restricted to that feature:

``` r

st$find_by_name("tas")$values()
#> [1] 25.3 26.0 26.8 27.5
tas$subset(T = c("2024-07-02", "2024-07-03"))$data.table()
#>    station_id   lon   lat   alt       time   tas
#>        <char> <num> <num> <num>     <char> <num>
#> 1:      CAT01  0.62 41.62   155 2024-07-02  28.4
#> 2:      CAT01  0.62 41.62   155 2024-07-03  29.0
#> 3:      CAT02  2.82 41.98    76 2024-07-02  26.0
#> 4:      CAT02  2.82 41.98    76 2024-07-03  26.8
#> 5:      CAT03  1.25 41.12    68 2024-07-03  26.1
```

The `extent` of a variable covers the coordinates of its table and of
the tables of its features, for the rows in its scope.

## Time

Variables with CF time units, coordinates or not, are managed by package
`CFtime`, as with the `CFAxisTime` class of gridded data. Their values
are given as timestamps in the calendar of the variable, by
[`values()`](https://rspatial.github.io/terra/reference/values.html), by
the [`data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html)
methods and in the properties of features. The timestamps use the
resolution of the data: whole days are given as dates, finer times as
full timestamps.

``` r

gl[["time"]]$values()
#> [1] "2024-07-01T00:00:00" "2024-07-01T01:00:00" "2024-07-01T02:00:00"
#> [4] "2024-07-01T03:00:00" "2024-07-01T04:00:00" "2024-07-01T05:00:00"
```

The `time` field of a time variable returns its `CFTime` instance, which
manages the distinct values of the variable in its scope in increasing
order. Use it for the offsets or for any other operation of package
`CFtime`:

``` r

tm <- gl[["time"]]$time
tm
#> CF calendar:
#>   Origin  : 2024-07-01T00:00:00
#>   Units   : seconds
#>   Type    : standard
#> 
#> Time series:
#>   Elements: [2024-07-01T00:00:00 .. 2024-07-01T05:00:00] (average of 3600.000000 seconds between 6 elements)
#>   Bounds  : not set
tm$offsets
#> [1]     0  3600  7200 10800 14400 18000
```

The `time` field is `NULL` for variables without CF time units.

## Linkage to other `ncdfCF` objects

- **`CFDataset`**:
  [`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md)
  returns a `CFDataset` as for any other netCDF resource. Its
  `file_type` is “discrete sampling geometry”, its `collection` field
  holds a named list of `CFFeatureCollection` instances and the `[[`
  operator finds variables and features of the collections. Global
  attributes remain available from the data set.
- **`CFObject`**: all three DSG classes inherit the name and attribute
  handling of `CFObject`.
- **`CFtime`**: time variables are managed by a `CFTime` instance, as
  with `CFAxisTime`, so all calendars of the CF Metadata Conventions are
  supported.
- **`data.table`**: data is extracted as a `data.table`, in the long
  format that suits observational data. Package `data.table` provides
  efficient grouping, joining and aggregation, for instance to compute
  daily means per station with `by = station_id`.
- **Zarr**: `CFDataset$zarr()` writes each collection to a Zarr store as
  a table with the `table` convention of package `zarr.conventions`, in
  a group named after the collection (e.g. “station”) below the anchor
  group that holds the global attributes: one row per observation, one
  column per variable, with the values of the features and profiles
  repeated for their observations. The attributes of the data set and
  its variables are copied, except those that only describe the netCDF
  storage, such as `sample_dimension` or `_FillValue`.
  `CFFeatureCollection$write_zarr()` does the same for a subset of the
  collection.
- **NC objects**: the netCDF variables underneath the collection,
  including the count and index variables, are available through the
  `[[` operator as `NCVariable` instances.

## Non-conforming resources

Published DSG files do not always follow the CF Metadata Conventions to
the letter. `ncdfCF` reads them as they are written, without trying to
repair them:

- When the structure of the resource does not agree with its
  `featureType`, or the links between the tables cannot be resolved,
  [`open_ncdf()`](https://r-cf.github.io/ncdfCF/reference/open_ncdf.md)
  issues a warning and reads the resource as generic netCDF data, with
  `CFVariable` instances as usual.
- Variables with dimensions that are not part of the tables of the
  collection are ignored, with a warning.
- Files that are produced by flattening the tables into one, such as the
  `tabledap` output of ERDDAP servers, store the instance variables on
  the element dimension, with the same value repeated on every row.
  `ncdfCF` reads such variables as variables of the observations, the
  way the file presents them, and the feature has no properties. Its
  identifier, if it is stored on the element dimension as well, is not
  the identifier of the feature, so the feature is named by its
  position.

## Appendix: the example data

The examples in this article use three small netCDF files that are
created with the code below: a `timeSeries` of three weather stations in
a contiguous ragged array, a single `trajectory` of a glider, and a
`timeSeriesProfile` of two moorings with a mixed indexed and contiguous
ragged layout.

``` r

# Write a small netCDF file with a discrete sampling geometry. `dims` gives
# the dimensions, `vars` the variables, each a list with name, type, dims (in R
# order: fastest varying first), data and attributes.
write_dsg <- function(dims, vars, feature_type) {
  fn <- tempfile(fileext = ".nc")
  nc <- RNetCDF::create.nc(fn, format = "netcdf4")
  on.exit(RNetCDF::close.nc(nc))
  for (d in names(dims)) RNetCDF::dim.def.nc(nc, d, dims[[d]])
  RNetCDF::att.put.nc(nc, "NC_GLOBAL", "Conventions", "NC_CHAR", "CF-1.13")
  RNetCDF::att.put.nc(nc, "NC_GLOBAL", "featureType", "NC_CHAR", feature_type)
  for (v in vars) {
    RNetCDF::var.def.nc(nc, v$name, v$type, if (is.null(v$dims)) NA else v$dims)
    for (a in names(v$atts))
      RNetCDF::att.put.nc(nc, v$name, a, if (is.character(v$atts[[a]])) "NC_CHAR" else v$type, v$atts[[a]])
    RNetCDF::var.put.nc(nc, v$name, v$data)
  }
  fn
}
var <- function(name, dims, data, type = "NC_DOUBLE", ...)
  list(name = name, type = type, dims = dims, data = data, atts = list(...))

# timeSeries: three weather stations with 3, 4 and 2 daily observations,
# stored as a contiguous ragged array
stations <- write_dsg(c(station = 3L, obs = 9L), list(
  var("station_id", "station", c("CAT01", "CAT02", "CAT03"), type = "NC_STRING",
      cf_role = "timeseries_id", long_name = "station identifier"),
  var("lon", "station", c(0.62, 2.82, 1.25), units = "degrees_east", standard_name = "longitude"),
  var("lat", "station", c(41.62, 41.98, 41.12), units = "degrees_north", standard_name = "latitude"),
  var("alt", "station", c(155, 76, 68), units = "m", standard_name = "height_above_mean_sea_level",
      long_name = "station elevation"),
  var("row_size", "station", c(3L, 4L, 2L), type = "NC_INT", sample_dimension = "obs",
      long_name = "number of observations per station"),
  var("time", "obs", c(0, 1, 2, 0, 1, 2, 3, 2, 3), units = "days since 2024-07-01",
      standard_name = "time", calendar = "standard", axis = "T"),
  var("tas", "obs", c(27.1, 28.4, 29.0, 25.3, 26.0, 26.8, 27.5, 26.1, 26.9), units = "degC",
      standard_name = "air_temperature", long_name = "daily mean air temperature",
      coordinates = "time lat lon alt")
), "timeSeries")

# trajectory: one glider track with 6 positions; a single feature, so the
# instance variables are scalars
glider <- write_dsg(c(obs = 6L), list(
  var("trajectory_id", NULL, "glider_01", type = "NC_STRING", cf_role = "trajectory_id"),
  var("time", "obs", c(0, 1, 2, 3, 4, 5) * 3600, units = "seconds since 2024-07-01T00:00:00",
      standard_name = "time", axis = "T"),
  var("lon", "obs", c(2.10, 2.12, 2.15, 2.19, 2.22, 2.26), units = "degrees_east",
      standard_name = "longitude", axis = "X"),
  var("lat", "obs", c(41.30, 41.31, 41.33, 41.34, 41.36, 41.37), units = "degrees_north",
      standard_name = "latitude", axis = "Y"),
  var("psal", "obs", c(37.9, 38.0, 38.0, 38.1, 38.1, 38.2), units = "1e-3",
      standard_name = "sea_water_salinity", coordinates = "time lat lon")
), "trajectory")

# timeSeriesProfile: two moorings with three profiles between them; profiles
# are linked to their mooring by an index variable, observations to their
# profile by a count variable
moorings <- write_dsg(c(station = 2L, profile = 3L, obs = 8L), list(
  var("station_id", "station", c("M1", "M2"), type = "NC_STRING", cf_role = "timeseries_id"),
  var("lon", "station", c(3.20, 3.45), units = "degrees_east", standard_name = "longitude"),
  var("lat", "station", c(41.80, 41.95), units = "degrees_north", standard_name = "latitude"),
  var("profile_id", "profile", c(101L, 102L, 103L), type = "NC_INT", cf_role = "profile_id"),
  var("time", "profile", c(0, 0, 1), units = "days since 2024-07-01", standard_name = "time", axis = "T"),
  var("station_index", "profile", c(0L, 1L, 0L), type = "NC_INT", instance_dimension = "station"),
  var("row_size", "profile", c(3L, 3L, 2L), type = "NC_INT", sample_dimension = "obs"),
  var("depth", "obs", c(0, 10, 20, 0, 10, 20, 0, 10), units = "m", standard_name = "depth",
      positive = "down", axis = "Z"),
  var("temp", "obs", c(24.1, 21.3, 17.8, 24.6, 22.0, 18.4, 24.4, 21.1), units = "degC",
      standard_name = "sea_water_temperature", coordinates = "time lat lon depth")
), "timeSeriesProfile")
```
