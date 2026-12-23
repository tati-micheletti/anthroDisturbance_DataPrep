
testthat::test_that("createDisturbanceList: basic structure, subsetting, and combining", {
  skip_on_cran()
  
  # --- Fixtures -------------------------------------------------------------
  rtm <- rast(nrows = 10, ncols = 10, xmin = 0, xmax = 100, ymin = 0, ymax = 100, vals = 1)
  crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  
  DT <- data.table(
    dataName       = c("forestry", "forestry", "mining"),
    dataClass      = c("cutblocks", "cutblocks", "potentialMining"),
    classToSearch  = c("HIGH", "LOW", ""),
    fieldToSearch  = c("type", "type", ""),
    URL            = c("vector:forestry:HIGH", "vector:forestry:LOW", "raster:mining"),
    fileName       = c(NA, NA, NA),
    dataType       = c("shapefile", "shapefile", "raster")
  )
  
  dest <- tempfile("dl_"); dir.create(dest, recursive = TRUE)
  saName <- "UT"
  
  # --- Fakes ---------------------------------------------------------------
  mk_poly <- function(xmin, ymin, size, crs, type_val = NA_character_) {
    v <- vect(matrix(c(
      xmin, ymin,
      xmin+size, ymin,
      xmin+size, ymin+size,
      xmin, ymin+size,
      xmin, ymin
    ), byrow = TRUE, ncol = 2), type = "polygons", crs = crs)
    if (!is.na(type_val)) v$type <- type_val
    v
  }
  
  fake_prepInputs <- function(url, targetFile = NULL, alsoExtract = NULL,
                              studyArea, rasterToMatch, destinationPath,
                              fun, overwrite = FALSE, ...) {
    if (url == "vector:forestry:HIGH") return(mk_poly(10, 10, 10, crs(studyArea), "HIGH"))
    if (url == "vector:forestry:LOW")  return(mk_poly(30, 10, 12, crs(studyArea), "LOW"))
    if (url == "raster:mining") {
      rr <- rast(rasterToMatch); rr[] <- 0; rr[23] <- 1; return(rr) # -> polygonized inside function
    }
    stop("Unexpected URL: ", url)
  }
  
  fake_checkPath <- function(path, create = FALSE) {
    if (isTRUE(create) && !dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  
  # --- Subject under test with stubs ---------------------------------------
  f <- createDisturbanceList
  stub(f, "prepInputs", fake_prepInputs)
  stub(f, "checkPath",  fake_checkPath)
  
  out <- f(DT, dest, sa, saName, rtm, FALSE)
  
  # Assertions: top-level keys
  expect_true("forestry" %in% names(out))
  expect_true("mining"   %in% names(out))
  
  # There should be TWO entries named "cutblocks" (HIGH and LOW), not a single merged one
  idx <- which(names(out$forestry) == "cutblocks")
  expect_equal(length(idx), 2L)
  
  cb_high <- out$forestry[[ idx[1] ]]
  cb_low  <- out$forestry[[ idx[2] ]]
  
  expect_s4_class(cb_high, "SpatVector")
  expect_s4_class(cb_low,  "SpatVector")
  expect_equal(geomtype(cb_high), "polygons")
  expect_equal(geomtype(cb_low),  "polygons")
  expect_true(all(cb_high$type == "HIGH"))
  expect_true(all(cb_low$type  == "LOW"))
  
  # Mining raster became polygons
  pm <- out$mining$potentialMining
  expect_s4_class(pm, "SpatVector")
  expect_equal(geomtype(pm), "polygons")
  expect_gte(nrow(pm), 1)
})

testthat::test_that("createDisturbanceList: uses on-disk cached shapefiles on second run", {
  skip_on_cran()
  # saved layers are read back only when reproducible.useCache is TRUE (the default)
  withr::local_options(reproducible.useCache = TRUE)
  
  rtm <- rast(nrows = 5, ncols = 5, xmin = 0, xmax = 50, ymin = 0, ymax = 50, vals = 1)
  crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  
  DT <- data.table(
    dataName       = "forestry",
    dataClass      = "cutblocks",
    classToSearch  = "HIGH",
    fieldToSearch  = "type",
    URL            = "vector:forestry:HIGH",
    fileName       = NA,
    dataType       = "shapefile"
  )
  
  dest <- tempfile("dl2_"); dir.create(dest, recursive = TRUE)
  saName <- "UT"
  
  calls <- new.env(parent = emptyenv()); calls$n <- 0L
  fake_prepInputs <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite = FALSE) {
    calls$n <- calls$n + 1L
    v <- vect(matrix(c(5,5, 15,5, 15,15, 5,15, 5,5), ncol=2, byrow=TRUE), type="polygons", crs=crs(studyArea))
    v$type <- "HIGH"; v
  }
  fake_checkPath <- function(path, create = FALSE) {
    if (isTRUE(create) && !dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  
  f <- createDisturbanceList
  stub(f, "prepInputs", fake_prepInputs)
  stub(f, "checkPath",  fake_checkPath)
  
  # First run: should call prepInputs once
  out1 <- f(DT, dest, sa, saName, rtm, FALSE)
  expect_equal(calls$n, 1L)
  
  # the first call wrote the layer once
  written <- list.files(dest, "[.]shp$", recursive = TRUE)
  expect_length(written, 1L)

  # Second call with identical inputs: it finds the layer the first call wrote, under the same name,
  # so it does not call prepInputs again, nor write the layer under another name
  out2 <- f(DT, dest, sa, saName, rtm, FALSE)
  expect_equal(calls$n, 1L)
  expect_identical(list.files(dest, "[.]shp$", recursive = TRUE), written)
  
  # Sanity: same geometry
  expect_equal(nrow(out1$forestry$cutblocks), nrow(out2$forestry$cutblocks))
})

test_that("createDisturbanceList: rbind failure → falls back to first layer", {
  skip_on_cran()

  rtm <- rast(nrows = 5, ncols = 5, xmin=0, xmax=50, ymin=0, ymax=50, vals=1)
  crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dl3_"); dir.create(dest, recursive = TRUE)
  
  DT <- data.table(
    dataName       = "forestry",
    dataClass      = "cutblocks",
    classToSearch  = c("A", "B"),
    fieldToSearch  = c("keepA", "keepB"),
    URL            = c("vec:A", "vec:B"),
    fileName       = c(NA, NA),
    dataType       = c("shapefile", "shapefile")
  )
  
  polyA <- function(crs) { v <- vect(matrix(c(0,0, 10,0, 10,10, 0,10, 0,0), ncol=2, byrow=TRUE),
                                     type="polygons", crs=crs); v$keepA <- "A"; v }
  lineB <- function(crs) { v <- vect(matrix(c(20,0, 30,10), ncol=2, byrow=TRUE),
                                     type="lines", crs=crs); v$keepB <- "B"; v }
  
  fake_prepInputs <- function(url, targetFile = NULL, alsoExtract = NULL,
                              studyArea, rasterToMatch, destinationPath,
                              fun, overwrite = FALSE, ...) {
    if (url == "vec:A") return(polyA(crs(studyArea)))
    if (url == "vec:B") return(lineB(crs(studyArea)))  # different geometry → rbind error
    stop("Unexpected URL")
  }
  fake_checkPath <- function(path, create = FALSE) {
    if (isTRUE(create) && !dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  
  f <- createDisturbanceList
  stub(f, "prepInputs", fake_prepInputs)
  stub(f, "checkPath",  fake_checkPath)
  
  out <- f(DT, dest, sa, "UT", rtm, FALSE)
  cb  <- out$forestry$cutblocks
  
  # Expect it took the first layer (polygon with keepA), because rbind failed
  expect_s4_class(cb, "SpatVector")
  expect_equal(geomtype(cb), "polygons")
  expect_true("keepA" %in% names(cb))
  expect_false("keepB" %in% names(cb))
})


test_that("createDisturbanceList: checkDisturbanceProportions is called when flag = TRUE", {
  skip_on_cran()

  rtm <- rast(nrows=2, ncols=2, xmin=0, xmax=20, ymin=0, ymax=20, vals=1)
  crs(rtm) <- "EPSG:3857"
  sa <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dl4_"); dir.create(dest, recursive = TRUE)
  
  DT <- data.table(
    dataName       = "forestry",
    dataClass      = "cutblocks",
    classToSearch  = "HIGH",
    fieldToSearch  = "type",
    URL            = "vector:forestry:HIGH",
    fileName       = NA,
    dataType       = "shapefile"
  )
  
  fake_prepInputs <- function(...) {
    v <- vect(matrix(c(0,0, 10,0, 10,10, 0,10, 0,0), ncol=2, byrow=TRUE),
              type="polygons", crs="EPSG:3857")
    v$type <- "HIGH"; v
  }
  fake_checkPath <- function(path, create = FALSE) {
    if (isTRUE(create) && !dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  
  hit <- FALSE
  fake_checkDisturbanceProportions <- function(...) { hit <<- TRUE; invisible(NULL) }
  
  f <- createDisturbanceList
  stub(f, "prepInputs",                  fake_prepInputs)
  stub(f, "checkPath",                   fake_checkPath)
  stub(f, "checkDisturbanceProportions", fake_checkDisturbanceProportions)
  
  f(DT, dest, sa, "UT", rtm, checkDisturbanceProportions = TRUE)
  expect_true(hit)
})

test_that("combine occurs within same CTS (rbind success)", {
  skip_on_cran()
  
  rtm <- rast(nrows=5, ncols=5, xmin=0, xmax=50, ymin=0, ymax=50, vals=1); crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dlC_"); dir.create(dest)
  
  DT <- data.table(
    dataName="forestry", dataClass="cutblocks",
    classToSearch=c("HIGH","HIGH"), fieldToSearch=c("type","type"),
    URL=c("vec:H1","vec:H2"), fileName=NA, dataType="shapefile"
  )
  
  mk <- function(x, y, s, lab) {
    coords <- matrix(
      c(x, y,
        x+s, y,
        x+s, y+s,
        x, y+s,
        x, y),
      ncol = 2, byrow = TRUE
    )
    v <- vect(coords, type = "polygons", crs = crs(sa))
    v$type <- lab
    v
  }
  
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite=FALSE) {
    if (url=="vec:H1") return(mk(0,0,10,"HIGH"))
    if (url=="vec:H2") return(mk(12,0,10,"HIGH"))
    stop("bad url")
  }
  fake_check <- function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) }
  
  f <- createDisturbanceList
  stub(f,"prepInputs", fake_prep); stub(f,"checkPath", fake_check)
  
  out <- f(DT, dest, sa, "UT", rtm, FALSE)
  # Only one cutblocks entry (single CTS), and it contains 2 features
  idx <- which(names(out$forestry)=="cutblocks")
  cb  <- out$forestry[[idx]]
  expect_gte(nrow(cb), 2L)
  expect_true(all(cb$type == "HIGH"))
})

test_that("invalid polygons are fixed via makeValid", {
  skip_on_cran()
  
  rtm <- rast(nrows=2, ncols=2, xmin=0, xmax=20, ymin=0, ymax=20, vals=1); crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dlV_"); dir.create(dest)
  
  DT <- data.table(dataName="forestry", dataClass="cutblocks",
                   classToSearch="", fieldToSearch="",
                   URL="vec:INVALID", fileName=NA, dataType="shapefile")
  
  # Bow-tie (self-intersecting)
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite=FALSE) {
    coords <- matrix(c(0,0, 10,10, 0,10, 10,0, 0,0), ncol=2, byrow=TRUE)
    v <- vect(coords, type="polygons", crs=crs(studyArea)); v
  }
  fake_check <- function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) }
  
  f <- createDisturbanceList
  stub(f,"prepInputs", fake_prep); stub(f,"checkPath", fake_check)
  
  out <- f(DT, dest, sa, "UT", rtm, FALSE)
  cb <- out$forestry$cutblocks
  expect_true(all(terra::is.valid(cb)))
})

test_that("NA URL rows are dropped; dataName may remain empty", {
  skip_on_cran()
  
  rtm <- rast(nrows=2, ncols=2, xmin=0, xmax=20, ymin=0, ymax=20, vals=1); crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dlN_"); dir.create(dest)
  
  DT <- data.table(
    dataName=c("energy"),
    dataClass=c("windTurbines"),
    classToSearch=c(""),
    fieldToSearch=c(""),
    URL=c(NA_character_), fileName=NA, dataType="shapefile"
  )
  
  # We won’t be called, but stub anyway to be safe
  f <- createDisturbanceList
  stub(f,"prepInputs", function(...) stop("should not be called"))
  stub(f,"checkPath",  function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) })
  
  out <- f(DT, dest, sa, "UT", rtm, FALSE)
  expect_true("energy" %in% names(out))
  expect_true(is.null(out$energy) || length(out$energy)==0)
})

test_that("classToSearch with '/' is sanitized in cache path", {
  skip_on_cran()
  
  rtm <- rast(nrows=2, ncols=2, xmin=0, xmax=20, ymin=0, ymax=20, vals=1); crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dlS_"); dir.create(dest)
  saName <- "UT"
  
  DT <- data.table(
    dataName="forestry", dataClass="cutblocks",
    classToSearch="A/B", fieldToSearch="type",
    URL="vec:AB", fileName=NA, dataType="shapefile"
  )
  
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite=FALSE) {
    v <- vect(matrix(c(0,0, 10,0, 10,10, 0,10, 0,0), ncol=2, byrow=TRUE),
              type="polygons", crs=crs(studyArea))
    v$type <- "A_B"  
    v
  }
  fake_check <- function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) }
  
  f <- createDisturbanceList
  stub(f,"prepInputs", fake_prep); stub(f,"checkPath", fake_check)
  
  out <- f(DT, dest, sa, saName, rtm, FALSE)
  # Should run without error; also check output attribute preserved
  idx <- which(names(out$forestry)=="cutblocks")
  expect_true(length(idx)==1L)
  expect_true(all(out$forestry[[idx]]$type == "A_B"))
})

test_that("prepInputs returning 0-feature layer is handled (NA pruned)", {
  skip_on_cran()
  
  rtm <- rast(nrows=2, ncols=2, xmin=0, xmax=20, ymin=0, ymax=20, vals=1); crs(rtm) <- "EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  dest <- tempfile("dlZ_"); dir.create(dest)
  
  DT <- data.table(
    dataName="forestry", dataClass="cutblocks",
    classToSearch="", fieldToSearch="",
    URL="vec:EMPTY", fileName=NA, dataType="shapefile"
  )
  
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite=FALSE) {
    v <- vect(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol=2, byrow=TRUE),
              type="polygons", crs=crs(studyArea))
    v[0, ]  # empty SpatVector with proper schema/CRS
  }
  fake_check <- function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) }
  
  f <- createDisturbanceList
  stub(f,"prepInputs", fake_prep); stub(f,"checkPath", fake_check)
  
  out <- f(DT, dest, sa, "UT", rtm, FALSE)
  expect_true("forestry" %in% names(out))
  # No cutblocks entry produced
  expect_false("cutblocks" %in% names(out$forestry))
})

test_that("cache invalidates when studyArea changes", {
  skip_on_cran()
  
  rtm <- rast(nrows=5,ncols=5,xmin=0,xmax=50,ymin=0,ymax=50,vals=1); crs(rtm)<-"EPSG:3857"
  sa1 <- as.polygons(ext(rtm)); crs(sa1) <- crs(rtm)
  sa2 <- buffer(sa1, 1) # different geometry → different digest
  DT <- data.table(dataName="forestry",dataClass="cutblocks",classToSearch="HIGH",
                   fieldToSearch="type",URL="vec:H",fileName=NA,dataType="shapefile")
  dest <- tempfile("dlCI_"); dir.create(dest)
  calls <- new.env(); calls$n <- 0L
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite=FALSE) {
    calls$n <- calls$n + 1L
    v <- vect(
      matrix(
        c(0,0,
          10,0,
          10,10,
          0,10,
          0,0),
        ncol=2,byrow=TRUE), "polygons", crs=crs(studyArea))
    v$type <- "HIGH"; v
  }
  fake_check <- function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) }
  f <- createDisturbanceList; stub(f,"prepInputs",fake_prep); stub(f,"checkPath",fake_check)
  f(DT, dest, sa1, "UT", rtm, FALSE); expect_equal(calls$n, 1L)
  f(DT, dest, sa2, "UT", rtm, FALSE); expect_equal(calls$n, 2L) # changed SA → new prep
})

test_that("unknown dataType errors clearly", {
  skip_on_cran()
  
  rtm <- rast(nrows=2,ncols=2,xmin=0,xmax=20,ymin=0,ymax=20,vals=1); crs(rtm)<-"EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  DT <- data.table(dataName="x", dataClass="y", classToSearch="", fieldToSearch="",
                   URL="x", fileName=NA, dataType="csv")  # invalid
  dest <- tempfile("dlDT_"); dir.create(dest)
  f <- createDisturbanceList
  stub(f,"checkPath", function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) })
  expect_error(f(DT, dest, sa, "UT", rtm, FALSE),
               "dataType needs to be either 'shapefile', 'raster', 'mif' or 'gdb'")
})

test_that("multiple dataName outputs are isolated", {
  skip_on_cran()
  
  rtm <- rast(nrows=5,ncols=5,xmin=0,xmax=50,ymin=0,ymax=50,vals=1); crs(rtm)<-"EPSG:3857"
  sa  <- as.polygons(ext(rtm)); crs(sa) <- crs(rtm)
  DT <- data.table(
    dataName=c("forestry","mining"),
    dataClass=c("cutblocks","cutblocks"),
    classToSearch=c("F", "M"),
    fieldToSearch=c("type","type"),
    URL=c("vec:F","vec:M"),
    fileName=NA, dataType="shapefile"
  )
  dest <- tempfile("dlMN_"); dir.create(dest)
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite=FALSE) {
    v <- vect(matrix(c(0,0,
                       10,0,
                       10,10,
                       0,10,
                       0,0),
                     ncol = 2, byrow = TRUE), "polygons", crs=crs(studyArea))
    v$type <- if (url=="vec:F") "F" else "M"; v
  }
  fake_check <- function(p, create=FALSE){ if(create && !dir.exists(p)) dir.create(p,TRUE); normalizePath(p, winslash="/", mustWork=FALSE) }
  f <- createDisturbanceList; stub(f,"prepInputs",fake_prep); stub(f,"checkPath",fake_check)
  out <- f(DT, dest, sa, "UT", rtm, FALSE)
  expect_true(all(out$forestry$cutblocks$type=="F"))
  expect_true(all(out$mining$cutblocks$type=="M"))
})

testthat::test_that("createDisturbanceList: .mif tiles are rasterized by their value field and combined", {
  testthat::skip_on_cran()

  rtm <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 100, ymin = 0, ymax = 100, vals = 1)
  terra::crs(rtm) <- "EPSG:3857"
  sa  <- terra::as.polygons(terra::ext(rtm)); terra::crs(sa) <- terra::crs(rtm)

  DT <- data.table::data.table(
    dataName       = "Energy",
    dataClass      = "potentialWindTurbines",
    classToSearch  = "E1",
    fieldToSearch  = "",
    URL            = "https://example.org/windLayers.zip",
    fileName       = "windLayers.zip",
    dataType       = "mif"
  )
  dest <- tempfile("dl_mif_"); dir.create(dest, recursive = TRUE)

  # two tiles, left and right halves of the study area, each with its own value
  tile <- function(x0, x1, value) {
    v <- terra::vect(matrix(c(x0, 0, x1, 0, x1, 100, x0, 100, x0, 0), byrow = TRUE, ncol = 2),
              type = "polygons", crs = terra::crs(rtm))
    v$E1_class <- value
    v
  }
  fake_download <- function(url, destfile, ...) {
    terra::writeVector(tile(0, 50, 10), file.path(dirname(destfile), "tile1.mif"), filetype = "MapInfo File")
    terra::writeVector(tile(50, 100, 20), file.path(dirname(destfile), "tile2.mif"), filetype = "MapInfo File")
    file.create(destfile)
    invisible(0L)
  }
  fake_checkPath <- function(path, create = FALSE) {
    if (isTRUE(create) && !dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }

  f <- createDisturbanceList
  mockery::stub(f, "as_id", function(x) NA)   # not a Google Drive link
  mockery::stub(f, "download.file", fake_download)
  mockery::stub(f, "unzip", function(...) invisible(NULL))
  mockery::stub(f, "checkPath", fake_checkPath)

  out <- suppressMessages(f(DT, dest, sa, "UT", rtm, FALSE))
  lay <- out$Energy$potentialWindTurbines
  testthat::expect_s4_class(lay, "SpatVector")

  # back on the template grid: every cell carries the value of the tile it lies in
  vals <- terra::values(terra::rasterize(lay, rtm, field = names(lay)[1]), mat = FALSE)
  colX <- terra::xFromCell(rtm, seq_len(terra::ncell(rtm)))
  testthat::expect_equal(vals[colX < 50], rep(10, sum(colX < 50)))
  testthat::expect_equal(vals[colX > 50], rep(20, sum(colX > 50)))
})


# The tests below call createDisturbanceList() with square study areas, each made fresh, and a
# stand-in for prepInputs() that returns the study area's extent as the layer, so a saved layer
# shows which study area it was prepared for. A layer set in `src$layer` replaces it, as if the
# source data had changed.
squareSA <- function(size, crs = "EPSG:3857") {
  sa <- terra::as.polygons(terra::ext(0, size, 0, size))
  terra::crs(sa) <- crs
  sa
}
cacheKeyFixture <- function() {
  # the tests that use it expect saved layers to be read back, as with the default
  # reproducible.useCache = TRUE; a test can set the option again after calling it
  withr::local_options(list(reproducible.useCache = TRUE), .local_envir = parent.frame())
  rtm <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 5000, ymin = 0, ymax = 5000, vals = 1)
  terra::crs(rtm) <- "EPSG:3857"
  row <- function(URL = "vec:CB", fileName = NA_character_) {
    data.table::data.table(dataName = "forestry", dataClass = "cutblocks", classToSearch = "",
                           fieldToSearch = "", URL = URL, fileName = fileName, dataType = "shapefile")
  }
  DT <- row()
  dest <- tempfile("dlK_")
  dir.create(dest)
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  src <- new.env(parent = emptyenv())
  fake_prep <- function(url, ..., studyArea, rasterToMatch, destinationPath, fun, overwrite = FALSE) {
    calls$n <- calls$n + 1L
    if (!is.null(src$layer)) {
      src$layer
    } else if (is.null(studyArea)) {
      squareSA(5000)
    } else {
      terra::as.polygons(terra::ext(studyArea), crs = terra::crs(studyArea))
    }
  }
  fake_check <- function(p, create = FALSE) {
    if (create && !dir.exists(p)) dir.create(p, TRUE)
    normalizePath(p, winslash = "/", mustWork = FALSE)
  }
  f <- createDisturbanceList
  mockery::stub(f, "prepInputs", fake_prep)
  mockery::stub(f, "checkPath", fake_check)
  list(f = f, DT = DT, row = row, rtm = rtm, calls = calls, src = src,
       dest = dest, shp = function() list.files(dest, "[.]shp$", recursive = TRUE))
}
layerArea <- function(lay) terra::expanse(lay, transform = FALSE)

test_that("createDisturbanceList() finds its saved layers after terra calls on the study area", {
  skip_on_cran()
  k <- cacheKeyFixture()
  sa <- squareSA(5000)
  k$f(k$DT, k$dest, sa, "UT", k$rtm, FALSE)
  written <- k$shp()
  expect_length(written, 1L)

  # use the study area as other modules and prepInputs() do, then call again
  invisible(terra::crs(sa))
  invisible(terra::expanse(sa))
  invisible(terra::project(sa, "EPSG:4326"))
  invisible(terra::crop(sa, terra::ext(0, 10, 0, 10)))
  k$f(k$DT, k$dest, sa, "UT", k$rtm, FALSE)
  # and with another object of the same geometry and CRS
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 1L)
  expect_identical(k$shp(), written)
})

test_that("createDisturbanceList() prepares the layers again for another geometry or a reprojected study area", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  k$f(k$DT, k$dest, squareSA(50), "UT", k$rtm, FALSE)
  # the same square in another CRS, so with other coordinates
  k$f(k$DT, k$dest, terra::project(squareSA(5000), "EPSG:3005"), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 3L)
  expect_length(k$shp(), 3L)
})

test_that("createDisturbanceList() prepares the layers again for another rasterToMatch", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  # the same extent and CRS, at another resolution
  rtm2 <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 5000, ymin = 0, ymax = 5000, vals = 1)
  terra::crs(rtm2) <- "EPSG:3857"
  k$f(k$DT, k$dest, squareSA(5000), "UT", rtm2, FALSE)
  expect_equal(k$calls$n, 2L)
  expect_length(k$shp(), 2L)
})

test_that("createDisturbanceList() prepares a layer again when the URL or file name of its row changes", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  k$f(k$row(URL = "vec:CB2"), k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  k$f(k$row(fileName = "cutblocks.gpkg"), k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 3L)
  expect_length(k$shp(), 3L)
})

test_that("createDisturbanceList() gives a smaller study area of the same name its own layers", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  small <- k$f(k$DT, k$dest, squareSA(50), "UT", k$rtm, FALSE)
  expect_equal(terra::expanse(small$forestry$cutblocks, transform = FALSE), 50 * 50)
})

test_that("createDisturbanceList() saves and finds its layers without a study area", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, NULL, "UT", k$rtm, FALSE)
  out <- k$f(k$DT, k$dest, NULL, "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 1L)
  expect_length(k$shp(), 1L)
  expect_s4_class(out$forestry$cutblocks, "SpatVector")
})

test_that("createDisturbanceList() reads a saved layer back when reproducible.useCache is TRUE", {
  skip_on_cran()
  withr::local_options(reproducible.useCache = TRUE)
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  # the source changes, the inputs do not: the saved layer is returned
  k$src$layer <- squareSA(50)
  out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 1L)
  expect_equal(layerArea(out$forestry$cutblocks), 5000 * 5000)
})

test_that("createDisturbanceList() neither reads nor writes saved layers when reproducible.useCache is FALSE", {
  skip_on_cran()
  k <- cacheKeyFixture()
  # count the digests: no key is computed when saved layers are not used
  digests <- 0L
  f <- k$f
  mockery::stub(f, "reproducible::.robustDigest", function(...) {
    digests <<- digests + 1L
    reproducible::.robustDigest(...)
  })
  f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  written <- k$shp()
  expect_gt(digests, 0L)
  digests <- 0L
  withr::local_options(reproducible.useCache = FALSE)
  # the source changes, the inputs do not: the layer is prepared again, and the saved one is kept
  k$src$layer <- squareSA(50)
  expect_message(
    out <- f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
    "reproducible.useCache is FALSE, creating without saving", fixed = TRUE
  )
  expect_equal(digests, 0L)
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 50 * 50)
  expect_equal(layerArea(terra::vect(file.path(k$dest, written))), 5000 * 5000)
  # and a layer for another study area is not saved
  f(k$DT, k$dest, squareSA(500), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 3L)
  expect_identical(k$shp(), written)
})

test_that("createDisturbanceList() prepares and replaces a saved layer when reproducible.useCache is \"overwrite\"", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  written <- k$shp()
  withr::local_options(reproducible.useCache = "overwrite")
  # the source changes, the inputs do not: the layer is prepared again and saved in place of the old
  k$src$layer <- squareSA(50)
  expect_message(
    out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
    "reproducible.useCache is \"overwrite\", creating again", fixed = TRUE
  )
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 50 * 50)
  expect_identical(k$shp(), written)
  expect_equal(layerArea(terra::vect(file.path(k$dest, written))), 50 * 50)
  # a layer prepared again with no features is not saved, and the old one is removed
  k$src$layer <- squareSA(50)[0, ]
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 3L)
  expect_length(list.files(k$dest, recursive = TRUE), 0L)
})

test_that("createDisturbanceList() leaves no saved layer when its write fails part way", {
  skip_on_cran()
  k <- cacheKeyFixture()
  # a write that stops part way, as when a write fails: the files are written, the .shx is left
  # empty, and the write stops with an error
  f <- k$f
  mockery::stub(f, "terra::writeVector", function(x, filename, ...) {
    terra::writeVector(x, filename, ...)
    file.create(sub("[.]shp$", ".shx", filename))
    stop("write stopped part way")
  })
  expect_error(f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE), "write stopped part way")
  # no file is left, under the final name or a temporary one
  expect_length(list.files(k$dest, recursive = TRUE), 0L)
  # the next call prepares the layer again, rather than reading a broken one back, and saves it
  out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 5000 * 5000)
  expect_length(k$shp(), 1L)
  expect_equal(layerArea(terra::vect(file.path(k$dest, k$shp()))), 5000 * 5000)
})

test_that("createDisturbanceList() saves a layer under its final name only, and does not read a killed write's files", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  # a whole shapefile, and no temporary files
  expect_true(all(c("shp", "shx", "dbf", "prj") %in% tools::file_ext(saved)))
  expect_false(any(grepl(".part", saved, fixed = TRUE)))
  # a killed write of the layer left temporary files and nothing under the final name: the next
  # call prepares the layer again and saves it, and leaves those files, which may be another
  # call's, as they are
  stem <- sub("[.]shp$", "", k$shp())
  unlink(file.path(k$dest, saved))
  stale <- paste0(stem, ".part-nodeA-1-abc.", c("shp", "shx", "dbf"))
  file.create(file.path(k$dest, stale))
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 2L)
  expect_setequal(list.files(k$dest, recursive = TRUE), c(saved, stale))
  expect_equal(layerArea(terra::vect(file.path(k$dest, paste0(stem, ".shp")))), 5000 * 5000)
  # reproducible.useCache "overwrite" removes the saved layer's files only, and leaves them too
  withr::local_options(reproducible.useCache = "overwrite")
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 3L)
  expect_setequal(list.files(k$dest, recursive = TRUE), c(saved, stale))
})

test_that("createDisturbanceList() removes a killed write's temporary files once they are a day old", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  stem <- sub("[.]shp$", "", k$shp())
  # a write of the layer killed more than a day ago, with all its files older than a day; one of
  # the layer under another key (as before an input changed), killed as long ago; and a write in
  # progress, whose .shp, .shx and .dbf are recent and whose .prj is not
  killed <- paste0(stem, ".part-nodeA-1-abc.", c("shp", "shx", "dbf", "prj"))
  otherKey <- paste0(sub("_[^_]+$", "_0123456789abcdef", stem), ".part-nodeA-2-def.",
                     c("shp", "dbf"))
  live <- paste0(stem, ".part-nodeB-3-ghi.", c("shp", "shx", "dbf", "prj"))
  file.create(file.path(k$dest, c(killed, otherKey, live)))
  Sys.setFileTime(file.path(k$dest, c(killed, otherKey, live[4L])), Sys.time() - 25 * 3600)
  # the next call reads the saved layer back, with no save, and removes the files of the two
  # killed writes only
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 1L)
  expect_setequal(list.files(k$dest, recursive = TRUE), c(saved, live))
})

test_that("createDisturbanceList() leaves a killed write's temporary files when reproducible.useCache is FALSE", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  stem <- sub("[.]shp$", "", k$shp())
  # a write of the layer killed more than a day ago
  killed <- paste0(stem, ".part-nodeA-1-abc.", c("shp", "shx", "dbf", "prj"))
  file.create(file.path(k$dest, killed))
  Sys.setFileTime(file.path(k$dest, killed), Sys.time() - 25 * 3600)
  # with FALSE, the layer is prepared, and no file in its folder is read, written or removed
  withr::local_options(reproducible.useCache = FALSE)
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 2L)
  expect_setequal(list.files(k$dest, recursive = TRUE), c(saved, killed))
})

test_that("createDisturbanceList() writes a saved layer under a temporary name of its own", {
  skip_on_cran()
  k <- cacheKeyFixture()
  f <- k$f
  written <- list()
  mockery::stub(f, "terra::writeVector", function(x, filename, ...) {
    written[[length(written) + 1L]] <<- list(file = basename(filename), layer = list(...)$layer)
    terra::writeVector(x, filename, ...)
  })
  # a node name with characters that are replaced by "-" in the temporary name
  mockery::stub(f, "Sys.info", function() c(sysname = "Linux", nodename = "node7.example_org"))
  # the temporary name does not use R's random number generator
  withr::local_seed(1L)
  seed <- .Random.seed
  f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_identical(.Random.seed, seed)
  withr::local_options(reproducible.useCache = "overwrite")
  f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  stem <- sub("[.]shp$", "", basename(k$shp()))
  # the node name, the process id and a random part
  pattern <- paste0("^", stem, "[.]part-node7-example-org-", Sys.getpid(), "-[A-Za-z0-9]+[.]shp$")
  expect_length(written, 2L)
  for (w in written) {
    expect_match(w$file, pattern)
    # the layer inside the file is named after the final stem, not the temporary one
    expect_identical(w$layer, stem)
  }
  expect_false(identical(written[[1L]]$file, written[[2L]]$file))
})

test_that("createDisturbanceList() removes an earlier layer's other files under the final name", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  stem <- sub("[.]shp$", "", k$shp())
  # an earlier layer under the same name left files that a new write does not make, and no .shp
  unlink(file.path(k$dest, k$shp()))
  file.create(file.path(k$dest, paste0(stem, c(".qix", ".sbn"))))
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 2L)
  expect_setequal(list.files(k$dest, recursive = TRUE), saved)
})

test_that("createDisturbanceList() leaves no saved layer when a rename fails", {
  skip_on_cran()
  k <- cacheKeyFixture()
  f <- k$f
  # the rename of the .shp, the last, fails
  mockery::stub(f, "file.rename", function(from, to) {
    if (any(endsWith(to, ".shp"))) return(rep(FALSE, length(from)))
    base::file.rename(from, to)
  })
  expect_error(f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE), "Could not rename")
  # the temporary files are removed; the files already renamed are left, without a .shp, so no
  # layer counts as saved
  left <- list.files(k$dest, recursive = TRUE)
  expect_gt(length(left), 0L)
  expect_false(any(endsWith(left, ".shp")))
  expect_false(any(grepl(".part", left, fixed = TRUE)))
  # the next call prepares the layer again and saves it whole, in place of those files
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 2L)
  saved <- list.files(k$dest, recursive = TRUE)
  expect_true(all(c("shp", "shx", "dbf", "prj") %in% tools::file_ext(saved)))
  expect_setequal(sub("[.][^.]+$", "", saved), sub("[.]shp$", "", k$shp()))
})

test_that("createDisturbanceList() stops when a write saves nothing", {
  skip_on_cran()
  k <- cacheKeyFixture()
  f <- k$f
  mockery::stub(f, "terra::writeVector", function(x, filename, ...) invisible(x))
  expect_error(f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE), "did not write")
  expect_length(list.files(k$dest, recursive = TRUE), 0L)
})

test_that("createDisturbanceList() renames the .shp of a saved layer last", {
  skip_on_cran()
  k <- cacheKeyFixture()
  f <- k$f
  renamedTo <- character()
  mockery::stub(f, "file.rename", function(from, to) {
    renamedTo <<- c(renamedTo, basename(to))
    base::file.rename(from, to)
  })
  f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_setequal(renamedTo, basename(list.files(k$dest, recursive = TRUE)))
  expect_gt(length(renamedTo), 1L)
  expect_match(renamedTo[length(renamedTo)], "[.]shp$")
  expect_false(any(endsWith(renamedTo[-length(renamedTo)], ".shp")))
})

test_that("createDisturbanceList() leaves no temporary files when a write is interrupted", {
  skip_on_cran()
  k <- cacheKeyFixture()
  f <- k$f
  # the files are written, then the write is interrupted, as by Ctrl-C or a cancelled worker: an
  # interrupt is not an error
  mockery::stub(f, "terra::writeVector", function(x, filename, ...) {
    terra::writeVector(x, filename, ...)
    signalCondition(structure(class = c("interrupt", "condition"),
                              list(message = "interrupted", call = NULL)))
  })
  res <- tryCatch(f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
                  interrupt = function(cnd) "interrupted")
  expect_identical(res, "interrupted")
  expect_length(list.files(k$dest, recursive = TRUE), 0L)
})

test_that("createDisturbanceList() prepares a saved layer again when it cannot be read", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  # the saved layer is broken, as by a disk fault or other damage: its .shx is empty
  file.create(file.path(k$dest, sub("[.]shp$", ".shx", k$shp())))
  expect_warning(
    out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
    paste0("Could not read the saved layer .*", gsub(".", "[.]", basename(k$shp()), fixed = TRUE))
  )
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 5000 * 5000)
  # it is saved again, whole, and read back by the next call
  expect_setequal(list.files(k$dest, recursive = TRUE), saved)
  out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 5000 * 5000)
})

test_that("createDisturbanceList() prepares a saved layer again when it is read with no features", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  # a shapefile with no records is left under the final name: no empty layer is saved, so it is
  # broken
  terra::writeVector(squareSA(5000)[0, ], file.path(k$dest, k$shp()), overwrite = TRUE)
  expect_equal(terra::nrow(terra::vect(file.path(k$dest, k$shp()))), 0L)
  expect_warning(
    out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
    "Could not read the saved layer .*it has no features"
  )
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 5000 * 5000)
  # it is saved again, whole
  expect_setequal(list.files(k$dest, recursive = TRUE), saved)
  expect_equal(layerArea(terra::vect(file.path(k$dest, k$shp()))), 5000 * 5000)
})

test_that("createDisturbanceList() prepares a saved layer again when it lacks its .dbf", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  saved <- list.files(k$dest, recursive = TRUE)
  # terra reads a shapefile without its .dbf, with no attributes; a layer left so, as two saves of
  # it at once can leave it, is removed with a warning that names what is missing
  unlink(file.path(k$dest, sub("[.]shp$", ".dbf", k$shp())))
  expect_warning(
    out <- k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
    "Could not read the saved layer .*missing [.]dbf"
  )
  expect_equal(k$calls$n, 2L)
  expect_equal(layerArea(out$forestry$cutblocks), 5000 * 5000)
  # it is saved again, whole
  expect_setequal(list.files(k$dest, recursive = TRUE), saved)
})

test_that("createDisturbanceList() removes a saved layer it cannot read before it warns", {
  skip_on_cran()
  k <- cacheKeyFixture()
  k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE)
  file.create(file.path(k$dest, sub("[.]shp$", ".shx", k$shp())))
  # with warnings turned into errors, the call stops at the warning and leaves no broken files
  withr::local_options(warn = 2)
  expect_error(k$f(k$DT, k$dest, squareSA(5000), "UT", k$rtm, FALSE),
               "Could not read the saved layer")
  expect_length(list.files(k$dest, recursive = TRUE), 0L)
})
