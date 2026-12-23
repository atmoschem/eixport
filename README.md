
<!-- README.md is generated from README.Rmd. Please edit that file -->

# eixport <img src="man/figures/logo.gif" align="right" alt="" width="140" />

[![Build
status](https://ci.appveyor.com/api/projects/status/frk36kmayf8yff70?svg=true)](https://ci.appveyor.com/project/Schuch666/eixport)
[![Coverage
Status](https://img.shields.io/codecov/c/github/atmoschem/eixport/master.svg)](https://codecov.io/github/atmoschem/eixport?branch=master)
[![DOI](https://zenodo.org/badge/106145968.svg)](https://zenodo.org/badge/latestdoi/106145968)
[![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/eixport)](http://cran.r-project.org/web/packages/eixport)
[![CRAN
Downloads](http://cranlogs.r-pkg.org/badges/grand-total/eixport?color=orange)](http://cran.r-project.org/package=eixport)
[![DOI](http://joss.theoj.org/papers/10.21105/joss.00607/status.svg)](https://doi.org/10.21105/joss.00607)
[![cran
checks](https://cranchecks.info/badges/worst/eixport)](https://cran.r-project.org/web/checks/check_results_eixport.html)
[![Github
Stars](https://img.shields.io/github/stars/atmoschem/eixport.svg?style=social&label=Github)](https://github.com/atmoschem/eixport)

## Exporting emissions to atmospheric models, eixport: 1.0.0

Emissions are mass released into the atmosphere that affects air
quality, human health, ecosystems, and climate.

Several atmospheric models require gridded or spatial emissions inputs,
including [WRF-Chem](https://ruc.noaa.gov/wrf/wrf-chem/),
[CMAQ](https://www.epa.gov/cmaq),
[MUNICH](https://github.com/cerea-daml/munich), BRAMS-SPM, and
[R-Line](https://www.cmascenter.org/r-line/). This R package reads
emissions from [VEIN](https://github.com/atmoschem/vein) and other
sources and exports them in the exact formats expected by each model.

## Install

To install the [CRAN](https://CRAN.R-project.org/package=eixport)
version:

``` r
install.packages("eixport")
```

To install the development version:

``` r
devtools::install_github("atmoschem/eixport")
```

## Some functions

### CMAQ (Models-3 I/O API 3.2)

- [cmaq_species](https://atmoschem.github.io/eixport/reference/cmaq_species.html):
  Emitted gas (`moles/s`) and aerosol (`g/s`) variable lists (default
  `cb6r5_ae7` matching CMAQ v5.4 DESID).
- [cmaq_create](https://atmoschem.github.io/eixport/reference/cmaq_create.html):
  Create a NetCDF-3 classic I/O API gridded emission file from an EPA
  `GRIDDESC`.
- [cmaq_speciate](https://atmoschem.github.io/eixport/reference/cmaq_speciate.html):
  Split bulk emissions using a CSV file path, `data.frame`, or named
  numeric vector.
- [cmaq_put](https://atmoschem.github.io/eixport/reference/cmaq_put.html):
  Write 2D, 3D, or 4D arrays with optional temporal profiles and
  accumulation.
- [to_cmaq](https://atmoschem.github.io/eixport/reference/to_cmaq.html):
  Speciate, expand in time, convert units, and write `sf` or gridded
  emissions directly to a CMAQ file.

### WRF-Chem and other models

- [get_edgar](https://atmoschem.github.io/eixport/reference/get_edgar.html):
  Download EDGAR emissions data.
- [to_rline](https://atmoschem.github.io/eixport/reference/to_rline.html):
  Export emissions to R-LINE.
- [to_wrf](https://atmoschem.github.io/eixport/reference/to_wrf.html):
  Combine total/spatial/temporal/split and write emission to WRF-Chem.
- [to_brams_spm](https://atmoschem.github.io/eixport/reference/to_brams_spm.html):
  Inputs for BRAMS-SPM.
- [wrf_profile](https://atmoschem.github.io/eixport/reference/wrf_profile.html):
  Create spatial profile for WRF-Chem.
- [wrf_create](https://atmoschem.github.io/eixport/reference/wrf_create.html):
  Create emission files for WRF-Chem.
- [wrf_plot](https://atmoschem.github.io/eixport/reference/wrf_plot.html):
  Simple plot for WRF-Chem emission files.
- [wrf_get](https://atmoschem.github.io/eixport/reference/wrf_get.html):
  Read variables.
- [wrf_put](https://atmoschem.github.io/eixport/reference/wrf_put.html):
  Write variables.
- [to_as4wrf](https://atmoschem.github.io/eixport/reference/to_as4wrf.html):
  Create WRF-Chem inputs using NCL script `AS4WRF.ncl`.
- [to_munich](https://atmoschem.github.io/eixport/reference/to_munich.html):
  Generate inputs for the MUNICH model.

### CMAQ I/O API export example

``` r
library(eixport)

cmaq_create(
  griddesc = "GRIDDESC",
  file = "cmaq_emis_SE_3km_20250701_cb6r5_ae7.nc",
  grid_name = "SE_3km",
  sdate = "2025-07-01",
  nsteps = 24L,
  variables = "cb6r5_ae7"
)

to_cmaq(
  x = emissions_sf,
  file = "cmaq_emis_SE_3km_20250701_cb6r5_ae7.nc",
  split = "splits_cb6r5_ae7_template.csv",
  source = "VOC",
  profile = profile_24,
  k = 1 / 3600,
  add = TRUE
)
```

<figure>
<img
src="https://raw.githubusercontent.com/atmoschem/eixport/master/paper_cmaq/figure/cmaq-inputs-1.png"
alt="July 2025 vehicular emissions exported by eixport into a CMAQ v5.4 (cb6r5_ae7) I/O API file on the 442 x 298 (3 km) Southeast Brazil Lambert conformal domain." />
<figcaption aria-hidden="true">July 2025 vehicular emissions exported by
eixport into a CMAQ v5.4 (cb6r5_ae7) I/O API file on the 442 x 298 (3
km) Southeast Brazil Lambert conformal domain.</figcaption>
</figure>

*(Single canonical figure shared with `paper_cmaq/paper.Rmd` via GitHub
raw URL so it is not duplicated in `docs/` or `man/figures/`.)*

### Summary

``` r
library(eixport)
file <- paste0(system.file("extdata", package = "eixport"), "/wrfinput_d02")
wrf_summary(file = file)
#>   |                                                                              |                                                                      |   0%  |                                                                              |=======================                                               |  33%  |                                                                              |===============================================                       |  67%  |                                                                              |======================================================================| 100%
#>                Min.       1st Qu.        Median          Mean       3rd Qu.
#> Times  1.312168e+09  1.312168e+09  1.312168e+09  1.312168e+09  1.312168e+09
#> XLAT  -2.438538e+01 -2.405025e+01 -2.370471e+01 -2.370379e+01 -2.335773e+01
#> XLONG -4.742899e+01 -4.696930e+01 -4.650305e+01 -4.650304e+01 -4.603427e+01
#>                Max.        sum
#> Times  1.312168e+09         NA
#> XLAT  -2.301877e+01  -76160.28
#> XLONG -4.558643e+01 -149414.28
```

### Attributes as data.frame

``` r
file <- paste0(system.file("extdata", package = "eixport"), "/wrfinput_d02")
f <- wrf_meta(file)
names(f)
#> [1] "global" "vars"
head(f$global)
#>                          att                                       vars
#> 1                      TITLE  OUTPUT FROM REAL_EM V3.9.1.1 PREPROCESSOR
#> 2                 START_DATE                        2011-08-01_00:00:00
#> 3      SIMULATION_START_DATE                        2011-08-01_00:00:00
#> 4   WEST-EAST_GRID_DIMENSION                                         64
#> 5 SOUTH-NORTH_GRID_DIMENSION                                         52
#> 6  BOTTOM-TOP_GRID_DIMENSION                                         35
head(f$vars)
#>    vars MemoryOrder                 description        units stagger FieldType
#> 1  XLAT          XY LATITUDE, SOUTH IS NEGATIVE degree north               104
#> 2 XLONG          XY LONGITUDE, WEST IS NEGATIVE  degree east               104
```

## Papers on Journal of Open Source Software (JOSS)

- Original package (2018): <https://doi.org/10.21105/joss.00607>
- CMAQ I/O API extension manuscript (2026 draft):
  [`paper_cmaq/paper.pdf`](https://github.com/atmoschem/eixport/blob/master/paper_cmaq/paper.pdf)

<!-- -->

    @article{eixport,
        title = {eixport: An R package to export emissions to atmospheric models},
        journal = {The Journal of Open Source Software},
        author = {Sergio Ibarra-Espinosa and Daniel Schuch and Edmilson {Dias de Freitas}},
        year = {2018},
        doi = {10.21105/joss.00607},
        url = {http://joss.theoj.org/papers/10.21105/joss.00607},
      }

<span class="__dimensions_badge_embed__"
data-doi="10.21105/joss.00607"></span>
<script async src="https://badge.dimensions.ai/badge.js" charset="utf-8"></script>

## Contributing

Please read
[CONTRIBUTING.md](https://github.com/atmoschem/eixport/blob/master/CONTRIBUTING.md).
Contributions of all sorts are welcome via issues and pull requests.
This project is released with a [Contributor Code of
Conduct](https://github.com/atmoschem/eixport/blob/master/CODE_OF_CONDUCT.md).
By participating in this project you agree to abide by its terms.
