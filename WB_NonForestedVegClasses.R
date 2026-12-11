defineModule(sim, list(
  name = "WB_NonForestedVegClasses",
  description = paste("Create a map of non-forested areas based on forested areas and a land cover product."),
  keywords = c("non-forested area", "western boreal"),
  authors =  c(
    person("Pierre", "Racine", email= "pierre.racine@sbf.ulaval.ca", role = "aut")
  ),
  childModules = character(0),
  version = list(WB_NonForestedVegClasses = "0.0.0.1"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  # citation = list("citation.bib"),
  # documentation = list("NEWS.md", "README.md", "WB_LichenBiomass.Rmd"),
  reqdPkgs = list("SpaDES.core", "reproducible", "terra", "LandR"),
  loadOrder = list(after = c("Biomass_core")),
  parameters = rbind(
    defineParameter("WB_NonForestedVegClassesTimeStep", "numeric", NA_real_, NA, NA,
                    "Years between nonforest map updates. NA follows Biomass_core, or defaults to 10 years without it."),
    defineParameter("baseLCCYear", "numeric", 2010, NA, NA,
                    "Year of the default LCC to load.")
  ),
  inputObjects = rbind(
    expectsInput(objectName = "pixelGroupMap",
                 objectClass = "SpatRast",
                 desc = paste("pixelGroupMap from the ",
                              "biomass_core module used to determine ",
                              "forested areas"),
                 sourceURL = NA),
    expectsInput(objectName = "rasterToMatch", 
                 objectClass = "SpatRaster",
                 desc = "A raster version of the `studyArea`"),
    expectsInput(objectName = "rstLCC",
                 objectClass = "SpatRaster",
                 desc = "Optional land cover from the caller or an upstream module, used only if no explicit base land-cover map is supplied.",
                 sourceURL = NA),
    expectsInput(objectName = "WB_NonForestedVegClassesBaseLCCMap", 
                 objectClass = "SpatRast", 
                 desc = "", 
                 sourceURL = "")
  ),
  outputObjects = rbind(
    createsOutput(objectName = "WB_NonForestedVegClassesMap", 
                  objectClass = "SpatRast", 
                  desc = "Raster of classified non-forested areas.")
  )
))

doEvent.WB_NonForestedVegClasses = function(sim, eventTime, eventType) {
  # Use Biomass_core's updated pixelGroupMap (summary at 8.25), before lichen (8.8).
  mapPriority <- 8.4
  switch(
    eventType,
    
    init = {
      interval <- P(sim)$WB_NonForestedVegClassesTimeStep
      if (identical(interval, NA_real_) || identical(interval, NA)) {
        interval <- params(sim)$Biomass_core$successionTimestep
        if (is.null(interval)) interval <- 10
      }
      if (length(interval) != 1L || !is.numeric(interval) || !is.finite(interval) || interval <= 0)
        stop("WB_NonForestedVegClassesTimeStep must be a single finite positive number or NA.")
      mod$nonforestMapInterval <- interval
      mod$nonforestMapIndex <- 0L
      sim <- Init(sim)
      sim <- scheduleEvent(sim, start(sim), "WB_NonForestedVegClasses", "reComputeNonForestedAreaMap",
                           eventPriority = mapPriority)
    },
    
    reComputeNonForestedAreaMap = {
      sim <- reComputeNonForestedAreaMap(sim)
      # Use the same time origin as the other map updates to avoid drift.
      mod$nonforestMapIndex <- mod$nonforestMapIndex + 1L
      nextTime <- start(sim) + mod$nonforestMapIndex * mod$nonforestMapInterval
      if (nextTime <= end(sim))
        sim <- scheduleEvent(sim, nextTime, "WB_NonForestedVegClasses", "reComputeNonForestedAreaMap",
                             eventPriority = mapPriority)
    },
    warning(noEventWarning(sim))
  )
  return(invisible(sim))
}

Init <- function(sim){
  # If WB_NonForestedVegClassesBaseLCCMap is not provided in the objects, make it a copy of sim$rstLCC
  if (!suppliedElsewhere("WB_NonForestedVegClassesBaseLCCMap", sim) && !is.null(sim$rstLCC)){
    sim$WB_NonForestedVegClassesBaseLCCMap <- sim$rstLCC
    # Reclass any disturbed values assigned by prepInputs_NTEMS_LCC_FAO() (240) to shrub (50)
    sim$WB_NonForestedVegClassesBaseLCCMap[sim$WB_NonForestedVegClassesBaseLCCMap == 240] <- 50
  }
  # Project, crop and mask the base LCC map to rasterToMatch
  # This is done only once wherever the LCC was instanciated from (default, rstLCC or simInit)
  if (!LandR::.compareRas(sim$WB_NonForestedVegClassesBaseLCCMap, sim$rasterToMatch, stopOnError = FALSE)){
    sim$WB_NonForestedVegClassesBaseLCCMap <- reproducible::postProcess(
      sim$WB_NonForestedVegClassesBaseLCCMap,
      projectTo = sim$rasterToMatch,
      method = "mode",
      cropTo = sim$rasterToMatch,
      maskTo = sim$rasterToMatch
    )
  }
  return(invisible(sim))
}

reComputeNonForestedAreaMap <- function(sim) {
  message("Recomputing sim$WB_NonForestedVegClassesMap...")

  # Simply remove forested areas from the base LCC map
  sim$WB_NonForestedVegClassesMap <- computeNonForestedAreaMap(
    sim$WB_NonForestedVegClassesBaseLCCMap,
    sim$pixelGroupMap
  )

  return(invisible(sim))
}

.inputObjects <- function(sim) {
  userTags <- c(currentModule(sim), "function:.inputObjects")
  ##############################################################################
  # Create a dummy pixelGroupMap if none is provided
  ##############################################################################
  if(!suppliedElsewhere("pixelGroupMap", sim)){
    nbGroup <- 200
    pixelGroupRastWidth <- 1000
    message("##############################################################################")
    message("pixelGrouMap not supplied.")
    message("Please provide one. Creating random map ", pixelGroupRastWidth, " pixels by ",
            pixelGroupRastWidth, " pixels with ", nbGroup, " groups...")

    sim$pixelGroupMap <- reproducible::Cache(
      getRandomCategoricalMap,
      origin = c(-667296, 1758502),
      ncol = pixelGroupRastWidth,
      nrow = pixelGroupRastWidth,
      crs = "ESRI:102002",
      nbregion = nbGroup,
      seed = 100,
      userTags = c(userTags, "WB_pixelGroupMap"),
      omitArgs = c("userTags")
    )
  }

  ##############################################################################
  # rasterToMatch must be provided by some module (normally Biomass_core)
  ##############################################################################
  if (!suppliedElsewhere("rasterToMatch", sim)) {
    needRTM <- TRUE
    message("There is no rasterToMatch supplied; will attempt to use rawBiomassMap")
  }

  ##############################################################################
  # Determine the base raster to use for cropping, masking and projecting the LCC 
  # map. This will be either pixelGroupMap or rasterToMatch, depending on which 
  # one is supplied. If both are supplied, pixelGroupMap will be used.
  ##############################################################################
  if (!is.null(sim$pixelGroupMap)){
    baseRast <- sim$pixelGroupMap
  }
  else if (!is.null(sim$rasterToMatch)){
    baseRast <- sim$rasterToMatch
  }
  else {
    stop(paste("At least one of pixelGroupMap or rasterToMatch must be defined ",
               "in sim before WB_NonForestedVegClasses can be initialized..."))
  }
  ##############################################################################
  # Download a LLC raster if necessary
  ##############################################################################
  if(!suppliedElsewhere("rstLCC", sim) && 
     !suppliedElsewhere("WB_NonForestedVegClassesBaseLCCMap", sim)){
    message("##############################################################################")   
    message("Neither sim$rstLCC, nor WB_NonForestedVegClassesBaseLCCMap were supplied.")   
    message("Please provide one or the other. By default we are using NTEMS land cover")   
    message("from https://opendata.nfis.org/mapserver/nfis-change_eng.html...")

    # sim$WB_NonForestedVegClassesBaseLCCMap <- Cache(prepInputs_NTEMS_LCC_FAO,
    #   year = P(sim)$baseLCCYear,
    #   maskTo = baseRast,
    #   cropTo = baseRast,
    #   projectTo = baseRast,
    #   disturbedCode = 50, # set FAO disturbed areas to shrub
    #   destinationPath = asPath(inputPath(sim), 1),
    #   overwrite = TRUE,
    #   # writeTo = .suffix("rstLCC.tif", paste0("_", P(sim)$.studyAreaName, "_", P(sim)$dataYear)),
    #   userTags = c("WB_NonForestedVegClassesBaseLCCMap", currentModule(sim),
    #                "FAO_NTEMS", P(sim)$baseLCCYear))
    sim$WB_NonForestedVegClassesBaseLCCMap <- getWB_NonForestedVegClassesBaseLCCMap(
      P(sim)$baseLCCYear,
      getPaths()$cachePath,
      baseRast
    )
  }

  return(invisible(sim))
}
