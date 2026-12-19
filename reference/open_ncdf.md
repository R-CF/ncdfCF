# Open a netCDF resource

This function will read the metadata of a netCDF resource and interpret
the netCDF dimensions, variables and attributes to generate the
corresponding CF objects. The data for the CF variables is not read,
please see
[CFVariable](https://r-cf.github.io/ncdfCF/reference/CFVariable.md) for
methods to read the variable data.

## Usage

``` r
open_ncdf(resource, write = FALSE)
```

## Arguments

- resource:

  The name of the netCDF resource to open, either a local file name or a
  remote URI.

- write:

  `TRUE` if the file is to be opened for writing, `FALSE` (default) for
  read-only access. Ignored for online resources, which are always
  opened for read-only access.

## Value

An `CFDataset` instance, or an error if the resource was not found or
errored upon reading.

## Details

A netCDF resource with a discrete sampling geometry, identified by a
valid `featureType` attribute, is read as one or more
[CFFeatureCollection](https://r-cf.github.io/ncdfCF/reference/CFFeatureCollection.md)
instances in the `collection` field of the returned
[CFDataset](https://r-cf.github.io/ncdfCF/reference/CFDataset.md). All
data variables in such a resource belong to a collection, so no
[CFVariable](https://r-cf.github.io/ncdfCF/reference/CFVariable.md)
instances are created. If no collection can be built from the resource,
a warning is given and the resource is read as generic netCDF data.

A resource may hold several collections, all of the same feature type
(CF 9.1). Collections are identified by the dimensions that link their
variables: the dimensions of a variable, and the dimensions related by
the count or index variable of a ragged array. Each set of linked
dimensions with its variables is a collection. Variables without
dimensions are part of the collections whose variables refer to them in
their `coordinates` attribute. When a resource has more than one set of
linked dimensions, sets that do not form a collection are ignored with a
warning, as are sets that form a single feature (a collection without an
instance dimension) but have no variables without dimensions: such a
feature has no instance variables to identify it.

## Examples

``` r
fn <- system.file("extdata",
  "pr_day_EC-Earth3-CC_ssp245_r1i1p1f1_gr_20230101-20231231_vncdfCF.nc",
  package = "ncdfCF")
(ds <- open_ncdf(fn))
#> <Dataset> pr_day_EC-Earth3-CC_ssp245_r1i1p1f1_gr_20230101-20231231_vncdfCF 
#> Resource   : /home/runner/work/_temp/Library/ncdfCF/extdata/pr_day_EC-Earth3-CC_ssp245_r1i1p1f1_gr_20230101-20231231_vncdfCF.nc 
#> Format     : netcdf4 
#> Collection : CMIP6 
#> Conventions: CF-1.7 CMIP-6.2 
#> Has groups : FALSE 
#> 
#> Variable:
#>  name long_name     units      data_type axes          
#>  pr   Precipitation kg m-2 s-1 NC_FLOAT  lon, lat, time
#> 
#> External variable: areacella
#> 
#> Attributes:
#>  name               type    length value                          
#>  Conventions        NC_CHAR  15    CF-1.7 CMIP-6.2                
#>  source             NC_CHAR 546    EC-Earth3-CC (2019): \naeros...
#>  experiment         NC_CHAR  30    update of RCP4.5 based on SSP2 
#>  experiment_id      NC_CHAR   6    ssp245                         
#>  external_variables NC_CHAR   9    areacella                      
#>  institution_id     NC_CHAR  19    EC-Earth-Consortium            
#>  mip_era            NC_CHAR   5    CMIP6                          
#>  title              NC_CHAR  38    EC-Earth3-CC output prepare... 
#>  license            NC_CHAR 845    CMIP6 model data produced b... 
#>  comment            NC_CHAR 112    The netCDF file, including ... 
```
