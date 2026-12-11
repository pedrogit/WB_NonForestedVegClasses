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

  # Intercept downloads but keep production SCANFI recoding and legend handling.
  cat('\ngetWB_NonForestedVegClassesBaseLCCMap <- function(year, cachePath, baseRast) {\n',
      '  stopifnot(identical(year, 2010))\n',
      '  terra::setValues(baseRast, c(20, 40, 50, 80))\n}\n',
      'getWB_NonForestedVegClassesBaseLCCMap_SCANFI <- function(year, inputPath, baseRast) {\n',
      '  stopifnot(all(terra::values(baseRast) == 1), year %in% c(2020, 2025))\n',
      '  lcc <- terra::setValues(baseRast, c(20, 30, 240, if (year == 2020) 230 else 220))\n',
      '  formatNonforestSCANFI(terra::as.factor(lcc))\n}\n',
      file = file.path(target, "R", paste0(name, ".R")), append = TRUE, sep = "")

  grid <- terra::rast(nrows = 1, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 100,
                      crs = "EPSG:3005", vals = c(1, NA, NA, NA))
  objects <- list(pixelGroupMap = grid, rasterToMatch = terra::init(grid, 1))
  rst <- c(20, 240, 80, 31)
  base <- c(20, 32, 240, 100)
  values <- function(x) as.numeric(terra::values(x))
  initialize <- function(extra = list(), producer = NULL, settings = list()) {
    SpaDES.core::simInit(
      modules = c(name, producer), objects = c(objects, extra),
      params = setNames(list(settings), name),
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
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesBaseLCCMap), c(20, 30, 50, 230))
  legend <- terra::levels(sim$WB_NonForestedVegClassesBaseLCCMap)[[1]]
  testthat::expect_identical(legend$class[legend$value == 30], "30-rock")
  sim <- SpaDES.core::spades(sim)
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesMap), c(NA, 30, 50, 230))

  sim <- initialize(settings = list(baseLCCYear = 2025))
  testthat::expect_equal(values(sim$WB_NonForestedVegClassesBaseLCCMap), c(20, 30, 50, 220))

  sim <- initialize(settings = list(useNTEMS = TRUE))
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

testthat::test_that("fallback requests SCANFI V3 from LandR", {
  e <- new.env()
  sys.source(testthat::test_path("..", "..", "R", "WB_NonForestedVegClasses.R"), e)
  testthat::local_mocked_bindings(
    prepInputs_SCANFI_LCC_FAO = function(year, dataVersion, projectTo, ...) {
      testthat::expect_identical(year, 2020)
      testthat::expect_identical(dataVersion, "V3")
      terra::setValues(projectTo, c(30, 240))
    },
    .package = "LandR"
  )
  grid <- terra::rast(nrows = 1, ncols = 2)
  out <- e$getWB_NonForestedVegClassesBaseLCCMap_SCANFI(2020, ".", grid)
  testthat::expect_equal(as.numeric(terra::values(out)), c(30, 50))
})
