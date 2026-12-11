computeNonForestedAreaMap <- function(baseLCCMap, pgm){
  nonForestedVegClassesMap <- baseLCCMap
  # Remove forested areas from the WB_NonForestedVegClasses map
  # For now those area do not change, but eventually we will consider areas where
  # biomass is negligible for a long time as non-forested by keeping a history 
  # of total biomass by pixelGroup.
  nonForestedVegClassesMap <- terra::mask(
    nonForestedVegClassesMap, 
    pgm, 
    inverse = TRUE
  )
  # Reassign it names (for nicer plotting) 
  names(nonForestedVegClassesMap) <- "nonForestedVegClasses"
  terra::varnames(nonForestedVegClassesMap) <- "nonForestedVegClasses"
  return (nonForestedVegClassesMap)
}

#' Prepare SCANFI V3 land cover on the fallback grid using nearest-neighbor resampling.
getWB_NonForestedVegClassesBaseLCCMap_SCANFI <- function(year, inputPath, baseRast) {
  lcc <- LandR::prepInputs_SCANFI_LCC_FAO(
    year = year, dataVersion = "V3", disturbedCode = 240,
    destinationPath = inputPath, cropTo = baseRast, maskTo = baseRast,
    projectTo = baseRast, resampleMethod = "near"
  )
  formatNonforestSCANFI(lcc)
}

#' Recode disturbed cells and attach the SCANFI legend, including rock (30).
formatNonforestSCANFI <- function(lcc) {
  # Drop any upstream labels before comparing and recoding the numeric cell codes.
  levels(lcc) <- NULL
  lcc[lcc == 240] <- 50
  levels(lcc) <- data.frame(
    value = c(0L, 20L, 30L, 40L, 50L, 100L, 210L, 220L, 230L),
    class = c("0-unclassified", "20-water", "30-rock", "40-bryoids",
              "50-shrubs", "100-herbs", "210-coniferous", "220-broadleaf", "230-mixedwood")
  )
  names(lcc) <- "nonForestedVegClasses"
  terra::varnames(lcc) <- "nonForestedVegClasses"
  lcc
}

getWB_NonForestedVegClassesBaseLCCMap <- function(year, cachePath, baseRast){
  lccURL <- paste0("https://opendata.nfis.org/downloads/forest_change/CA_forest_VLCE2_", year, ".zip")
  lccTF <- paste0("CA_forest_VLCE2_", year, ".tif")
  LCCMap <- reproducible::Cache(
    reproducible::prepInputs,
    url = lccURL,
    targetFile = lccTF,
    destinationPath = cachePath,
    fun = terra::rast,
    cropTo = baseRast,
    projectTo = baseRast,
    method = "near",
    overwrite = TRUE,
    writeTo = reproducible::.suffix("rstLCC.tif", paste0("_NTEMS_", year)),
    userTags = c("WB_NonForestedVegClassesBaseLCCMap", "NTEMS", year)
  )
  # Convert to factor and add more descriptive labels
  LCCMap <- terra::as.factor(LCCMap)
  levels(LCCMap) <- data.frame(
    value = c( 20L,        31L,           32L,              33L,         40L,         50L,        80L,          81L,                100L,        210L,             220L,            230L),
    class = c("20-water", "31-snow_ice", "32-rock_rubble", "33-barren", "40-bryoid", "50-shrub", "80-wetland", "81-treed_wetland", "100-herbs", "210-coniferous", "220-broadleaf", "230-mixed_wood")
  )

  # Assign names (for nicer plotting) 
  names(LCCMap) <- "nonForestedVegClasses"
  terra::varnames(LCCMap) <- "nonForestedVegClasses"
  return(LCCMap)
}
