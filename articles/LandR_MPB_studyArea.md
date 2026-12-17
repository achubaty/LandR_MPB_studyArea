---
title: "LandR_MPB_studyArea"
author: "achubaty"
date: "20 April 2021"
output: 
  html_document: 
    keep_md: yes
editor_options:
  chunk_output_type: console
pkgdown:
  as_is: true
---



# Overview

Provide an overview of what the module does / how to use the module.

Module documentation should be written so that others can use your module.
This is a template for module documentation, and should be changed to reflect your module.

## R Markdown

R Markdown syntax allows R code, outputs, and figures to be rendered in the documentation.

For help writing in R Markdown, see https://rmarkdown.rstudio.com/.

# Usage


``` r
library(SpaDES.core)

setPaths(modulePath = file.path("../.."))
getPaths() # shows where the 4 relevant paths are

times <- list(start = 0, end = 1)

parameters <- list(
  LandR_MPB_studyArea = list(
    .plotInitialTime = 1
  )
)
modules <- list("LandR_MPB_studyArea")
objects <- list()
inputs <- list()
outputs <- list()

mySim <- simInit(times = times, params = parameters, modules = modules,
                 objects = objects)

mySimOut <- spades(mySim)
```

# Parameters

Provide a summary of user-visible parameters.


|paramName            |paramClass |default      |min |max |paramDesc                                                                                                                                                |cacheKey |
|:--------------------|:----------|:------------|:---|:---|:--------------------------------------------------------------------------------------------------------------------------------------------------------|:--------|
|bufferDist           |numeric    |20000        |NA  |NA  |Distance (m) to buffer studyArea and rasterToMatch when creating 'Large' versions.                                                                       |TRUE     |
|ecoregions4studyArea |integer    |112, 120.... |NA  |NA  |National ecoregion ids to include in `studyArea`; should align with ecoprovinces used in `studyAreaName`.                                                |TRUE     |
|studyAreaName        |character  |ABSK_9.2     |NA  |NA  |Should include 'ABSK' to identify the provinces in the study area. May also include the ecoprovince ID in which to run the model.                        |TRUE     |
|.plotInitialTime     |numeric    |NA           |NA  |NA  |Describes the simulation time at which the first plot event should occur.                                                                                |TRUE     |
|.plotInterval        |numeric    |NA           |NA  |NA  |Describes the simulation time interval between plot events.                                                                                              |TRUE     |
|.plots               |character  |screen, png  |NA  |NA  |Describes the simulation time interval between plot events.                                                                                              |TRUE     |
|.saveInitialTime     |numeric    |NA           |NA  |NA  |Describes the simulation time at which the first save event should occur.                                                                                |TRUE     |
|.saveInterval        |numeric    |NA           |NA  |NA  |This describes the simulation time interval between save events.                                                                                         |TRUE     |
|.useCache            |logical    |FALSE        |NA  |NA  |Should this entire module be run with caching activated? This is generally intended for data-type modules, where stochasticity and time are not relevant |TRUE     |

# Events

Describe what happens for each event type.

## Plotting

Write what is plotted.

## Saving

Write what is saved.

# Data dependencies

## Input data

How to obtain input data, and a description of the data required by the module.
If `sourceURL` is specified, `downloadData("LandR_MPB_studyArea", "~/GitHub")` may be sufficient.


|objectName    |objectClass |desc                                                                                                                                                      |sourceURL |
|:-------------|:-----------|:---------------------------------------------------------------------------------------------------------------------------------------------------------|:---------|
|rasterToMatch |SpatRaster  |Optional. If supplied, sets the study area (its extent), crs, resolution and alignment. Declared so that a cached init is not reused for a different one. |NA        |
|studyAreaLRG  |SpatVector  |Optional. The study area when useKevan is NULL and no rasterToMatch is supplied.                                                                          |NA        |
|targetCRS     |character   |Geospatial projection to use.                                                                                                                             |NA        |

## Output data

Description of the module outputs.


|objectName             |objectClass              |desc                                                                                                                                                                                                      |
|:----------------------|:------------------------|:---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
|absk                   |sf                       |Alberta and Saskatchewan provincial boundaries                                                                                                                                                            |
|fireSenseForestedLCC   |integer                  |vector of LCC classes considered to be forested by fireSense.                                                                                                                                             |
|flammableRTM           |RasterLayer              |RTM without ice/rocks/urban/water. Flammable map with 0 and 1.                                                                                                                                            |
|LCC                    |RasterLayer              |Land cover classification map, derived from national LCC 2005 product.                                                                                                                                    |
|missingLCCgroup        |character                |the group in `nonForestLCCGroups` that describes forested pixels omitted by LandR                                                                                                                         |
|nonflammableLCC        |integer                  |vector of LCC classes considered to be non-flammable                                                                                                                                                      |
|nonForestLCCGroups     |list                     |named list of non-forested landcover groups for fireSense                                                                                                                                                 |
|nontreeClasses         |integer                  |vector of LCC classes considered to be non-forested/treed.                                                                                                                                                |
|nonTreePixels          |integer                  |pixel indices indicating non-treed pixels                                                                                                                                                                 |
|rasterToMatch          |RasterLayer              |Raster to match, based on study area.                                                                                                                                                                     |
|rasterToMatchLarge     |RasterLayer              |Raster to match (large) based on `studyAreaLarge.`                                                                                                                                                        |
|rasterToMatchReporting |RasterLayer              |Raster to match based on `studyAreaReporting.`                                                                                                                                                            |
|speciesTable           |data.table               |Species parameter table.                                                                                                                                                                                  |
|sppColorVect           |character                |Species colour vector.                                                                                                                                                                                    |
|sppEquiv               |data.table               |Species equivalency table.                                                                                                                                                                                |
|sppEquivCol            |character                |name of column to use in `sppEquiv`.                                                                                                                                                                      |
|standAgeMap            |RasterLayer              |Age (time since disturbance) map, derived from national kNN product.                                                                                                                                      |
|standAgeMap2001        |RasterLayer              |raster of time since disurbance for year 2001.                                                                                                                                                            |
|standAgeMap2011        |RasterLayer              |raster of time since disurbance for year 2011.                                                                                                                                                            |
|studyArea              |SpatialPolygonsDataFrame |study area used for simulation (buffered to mitigate edge effects)                                                                                                                                        |
|studyAreaLarge         |SpatialPolygonsDataFrame |study area used for module parameterization (buffered)                                                                                                                                                    |
|studyAreaPSP           |SpatialPolygonsDataFrame |this area will be used to subset PSP plots before building the statistical model. Currently PSP datasets with repeat measures exist only for Saskatchewan, Alberta, Boreal British Columbia, and Ontario. |
|studyAreaReporting     |SpatialPolygons          |Unbuffered study area used for reporting/post-processing.                                                                                                                                                 |

# Links to other modules

Part of the Mountain Pine Beetle Red Top Growth Model, which evaluates short-run potential for MPB establishment, eruption, and spread.

- `mpbMassAttacksData`
- `mpbClimateData`
- `mpbPine`
- `mpbRedTopSpread`

Future linkages include the `LandR` Biomass suite of modules to simulate/forecast forest vegetation dynamics, and the `fireSense` wildfire simulation model.

