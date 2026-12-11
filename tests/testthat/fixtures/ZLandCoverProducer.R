defineModule(sim, list(
  name = "ZLandCoverProducer", description = "Offline land-cover fixture",
  keywords = NA, authors = person("Test", "Fixture"), childModules = character(0),
  version = list(ZLandCoverProducer = "0.0.1"), timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year", reqdPkgs = list("terra"), parameters = NULL, inputObjects = NULL,
  outputObjects = createsOutput("rstLCC", "SpatRaster", "Fixture land cover")
))

doEvent.ZLandCoverProducer <- function(sim, eventTime, eventType) sim

.inputObjects <- function(sim) {
  sim$rstLCC <- terra::rast(nrows = 1, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 100,
                           crs = "EPSG:3005", vals = c(20, 240, 80, 31))
  sim
}
