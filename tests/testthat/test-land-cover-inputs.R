testthat::test_that("SpaDES initializes nonforest land cover in precedence order", {
  withr::local_options(list(spades.useRequire = FALSE, Require.install = FALSE,
                            Require.offlineMode = TRUE))
  root <- withr::local_tempdir(tmpdir = Sys.getenv("WB_NONFOREST_TEST_SCRATCH", unset = tempdir()))
  name <- "WB_NonForestedVegClasses"
  module_path <- file.path(root, "modules")
  target <- file.path(module_path, name)
  dir.create(target, recursive = TRUE)
  stopifnot(all(file.copy(file.path("..", "..", c(paste0(name, ".R"), "R")),
                          target, recursive = TRUE)))

  # Intercept only NTEMS retrieval; fail on a changed default year.
  cat('\ngetWB_NonForestedVegClassesBaseLCCMap <- function(year, cachePath, baseRast) {\n',
      '  stopifnot(identical(year, 2010))\n',
      '  terra::setValues(baseRast, c(20, 40, 50, 80))\n}\n',
      file = file.path(target, "R", paste0(name, ".R")), append = TRUE, sep = "")

  grid <- terra::rast(nrows = 1, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 100,
                      crs = "EPSG:3005", vals = c(1, NA, NA, NA))
  objects <- list(pixelGroupMap = grid, rasterToMatch = terra::init(grid, 1))
  rst <- c(20, 240, 80, 31)
  base <- c(20, 32, 240, 100)
  values <- function(x) as.numeric(terra::values(x))
  initialize <- function(extra = list(), producer = NULL) {
    SpaDES.core::simInit(
      modules = c(name, producer), objects = c(objects, extra),
      times = list(start = 0, end = 0, timeunit = "year"),
      paths = list(modulePath = module_path, inputPath = file.path(root, "inputs"),
                   outputPath = file.path(root, "outputs"), cachePath = file.path(root, "cache"))
    )
  }

  sim <- initialize(list(rstLCC = terra::setValues(grid, rst)))
  testthat::expect_equal(values(sim$rstLCC), rst)
  testthat::expect_null(sim$WB_NonForestedVegClassesBaseLCCMap)
  sim <- SpaDES.core::spades(sim)
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesMap), c(NA, 50, 80, 31))
  testthat::expect_equal(values(sim$rstLCC), rst)

  sim <- initialize(list(rstLCC = terra::setValues(grid, rst),
                         WB_NonForestedVegClassesBaseLCCMap = terra::setValues(grid, base)))
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesBaseLCCMap), base)
  sim <- SpaDES.core::spades(sim)
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesMap), c(NA, 32, 240, 100))

  sim <- initialize()
  testthat::expect_null(sim$rstLCC)
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesBaseLCCMap), c(20, 40, 50, 80))
  sim <- SpaDES.core::spades(sim)
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesMap), c(NA, 40, 50, 80))

  producer <- "ZLandCoverProducer"
  dir.create(file.path(module_path, producer))
  file.copy(file.path("fixtures", paste0(producer, ".R")), file.path(module_path, producer))
  sim <- initialize(producer = producer)
  testthat::expect_equal(values(sim$rstLCC), rst)
  testthat::expect_null(sim$WB_NonForestedVegClassesBaseLCCMap)
  edges <- as.data.frame(SpaDES.core::depsEdgeList(sim, plot = FALSE))
  testthat::expect_true(any(edges$from == producer & edges$to == name & edges$objName == "rstLCC"))
  sim <- SpaDES.core::spades(sim)
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesMap), c(NA, 50, 80, 31))
})
