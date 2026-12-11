# `WB_NonForestedVegClasses`

## Introduction

`WB_NonForestedVegClasses` is a [SpaDES](https://spades.predictiveecology.org/) module complementing the [`LandR`](https://landr-manual.predictiveecology.org/) ecosystem of modules for forest biomass and succession simulation. It is part of an ensemble of modules that provide to `LandR` the statistical prediction of terrestrial lichen biomass from stand type, time-since fire, and terrestrial ecoprovince.

These modules are an implementatiom of [Greuel and Degré-Timmons et al (2021)](https://esajournals-onlinelibrary-wiley-com.acces.bibl.ulaval.ca/doi/full/10.1002/ecs2.3481), developed to support lichen biomass modelling for woodland caribou conservation in the Northwest Territories. The geographical area wherein the model may reasonably be applied should be assessed from Figure 2 of the cited paper. 

The components of the module ensemble are:

- [`WB_HartJohnstoneForestClasses`](https://github.com/pedrogit/WB_HartJohnstoneForestClasses) - Generates a map classifying `LandR` forested pixels to 6 (or 7) classes.
- [`WB_VegBasedDrainage`](https://github.com/pedrogit/WB_VegBasedDrainage) - Generates a map of two drainage classes.
- [`WB_NonForestedVegClasses`](https://github.com/pedrogit/WB_NonForestedVegClasses) - This module. Generates a map of land cover classes for areas `LandR` considers to be non-forested.
- [`WB_LichenBiomass`](https://github.com/pedrogit/WB_LichenBiomass) - Generates a wall-to-wall map of predicted lichen biomass density for forested and non-forested pixels.

These modules are derived from extensive empirical research in the northwest boreal of North America, as described in [Greuel and Degré-Timmons et al (2021)](https://esajournals-onlinelibrary-wiley-com.acces.bibl.ulaval.ca/doi/full/10.1002/ecs2.3481), Casheiro-Guilhem et. al (in prep.) and foundational papers by [Hart and Johnstone et al. (2018)](https://onlinelibrary.wiley.com/doi/abs/10.1111/gcb.14550).

## WB_NonForestedVegClasses Module Overview

The `WB_LichenBiomass` module compute lichen biomass using two different models: one for forested areas and another one for non-forested areas. The purpose of the `WB_NonForestedVegClasses` module is to provide `WB_LichenBiomass` with classified non-forested areas.

At each map update, `WB_NonForestedVegClasses` masks forested cells (non-`NA` in `pixelGroupMap`) out of the base land-cover raster.

The different classes set in the resulting raster depend on which raster is used as base land cover raster. This base land cover raster is either, in order of preference:

- An explicit `WB_NonForestedVegClassesBaseLCCMap` supplied to `simInit()`.
- `rstLCC`, supplied to `simInit()` or provided by an upstream module such as `Biomass_borealDataPrep`. The module recodes class `240` to shrub (`50`) in its copy, without modifying `rstLCC`.
- SCANFI V3 land cover (2020 by default), if neither input is supplied or advertised by another module. Set `params$WB_NonForestedVegClasses$useNTEMS <- TRUE` before `simInit()` to use [NTEMS](https://opendata.nfis.org/mapserver/nfis-change_eng.html) instead (2010 by default). LandR crosswalks V3 to the land-cover codes used here, including rock (`30`); NTEMS keeps its own legend.

`rstLCC` is optional. Its declaration exposes the producer–consumer link in SpaDES's dependency graph without making standalone runs supply it. A module advertising `rstLCC` must make it available by the nonforest `init` event if no explicit base map is supplied.

By default, the map interval follows the `Biomass_core` succession interval.
At shared times, this map runs at
priority `8.4`, after `Biomass_core` updates the pixel groups and before lichen
mapping (`8.8`).

`WB_NonForestedVegClasses` is dynamic because it depends on forest pixel produced by the biomass_core module which is itself dynamic.

### Authors and Citation

* Pierre Racine <pierre.racine@sbf.ulaval.ca> [aut, cre]
* Andres Caseiro Guilhem <andres.caseiro-guilhem.1@ulaval.ca> [aut]
* Steven G. Cumming <stevec.boreal@gmail.com> [aut]

Racine, P., Caseiro Guilhem, A., Cumming, S.G. (2026) *WB_NonForestedVegClasses: A SpaDES module to determine non-forested areas in western boreal forests of Canada.* SpaDES Module.

### Module Parameters

| Parameter | Class | Default | Description |
| --- | --- | --- | --- |
| `WB_NonForestedVegClassesTimeStep` | `numeric` | `NA` | Years between nonforest vegetation map updates. `NA` follows `Biomass_core`, or uses 10 years when run standalone. |
| `useNTEMS` | `logical` | `FALSE` | Select NTEMS instead of SCANFI V3 for fallback retrieval only. |
| `baseLCCYear` | `numeric` | `NA` | Override the selected fallback year. `NA` selects 2020 for SCANFI or 2010 for NTEMS. |


### Expected Module Inputs

| Input Object | Class | Description |
| --- | --- | --- |
| `pixelGroupMap` | `SpatRast` | Forested area as defined by the `pixelGroupMap` raster produced by the `Biomass_core` module or an equivalent raster. |
| `rasterToMatch` | `SpatRast` | Study area as defined by the `rasterToMatch` raster used by the `Biomass_core` module or an equivalent raster. |
| `WB_NonForestedVegClassesBaseLCCMap` | `SpatRaster` | Optional explicit base land-cover raster; takes precedence over `rstLCC`. |
| `rstLCC` | `SpatRaster` | Optional shared land-cover raster, reused when an explicit base map is not supplied. |

### Module Outputs

| Output Object | Class | Description |
| --- | --- | --- |
| `WB_NonForestedVegClassesMap` | `SpatRast` | Raster map classified into different classes. |

### Code

The code is available here: https://github.com/pedrogit/WB_NonForestedVegClasses

### Dependencies and tests

The module directly uses `SpaDES.core` for simulation and input handling, `reproducible` for caching and raster preparation, `terra` for raster operations, and `LandR` for geometry checks.

From the module directory, run `testthat::test_dir("tests/testthat")`. The offline fixtures use `testthat` and `withr`; neither is needed at runtime.

### Minimal Self Contained Workflow Example

Soon...



