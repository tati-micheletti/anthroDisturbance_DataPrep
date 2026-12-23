createDisturbanceList <- function(DT, 
                                  destinationPath, 
                                  studyArea,
                                  studyAreaName,
                                  rasterToMatch,
                                  checkDisturbanceProportions){
  # lapply over dataName, then over dataClass, and then over the classToSearch 
  # 1. Download data, place it in module's data folder
  # 2. Make the layer, reproj to RTM, crop to SA
  # 3. Out the classToSearch lapply and merge/union the layers to a common dataClass
  # 4. Return all layers without other union

  # Each layer saved below is named by a key built from the study area, rasterToMatch and the row of
  # DT that makes it, so that a later call with the same inputs finds it, and a call with any of them
  # changed prepares the layer again. digest::digest() of a SpatVector cannot serve: it depends only
  # on which terra functions were called on the object, not on its geometry.
  # keyVersion is part of the key: bump it with any change to how a saved layer is prepared (e.g.,
  # how its features are repaired or selected), so that layers saved by older code are not read back.
  keyVersion <- 1L
  # reproducible.useCache: TRUE (the default) reads a saved layer back when it exists; "overwrite"
  # prepares the layer again and replaces the saved one; FALSE (e.g., when another tool does the
  # caching) prepares the layer and neither reads nor writes a saved one (a prepared layer is
  # returned as it is, not read back from the file written), so no key is computed: digesting a
  # rasterToMatch held in a file can mean reading the whole file. The saved layers follow this
  # global option only: the module's .useCache parameter has no effect on them.
  useCache <- getOption("reproducible.useCache", TRUE)
  useSaved <- !isFALSE(useCache)
  readSaved <- useSaved && !identical(useCache, "overwrite")
  if (useSaved) {
    saKey <- reproducible::.robustDigest(studyArea)
    rtmKey <- reproducible::.robustDigest(rasterToMatch)
  }
  # savedLayerFiles() lists the files of a saved layer: those named "<stem>.<ext>" after fullFlName
  # ("<stem>.shp"), not the temporary files of a write ("<stem>.part-...")
  savedLayerFiles <- function(fullFlName) {
    stem <- tools::file_path_sans_ext(basename(fullFlName))
    fls <- list.files(dirname(fullFlName), full.names = TRUE)
    fls[startsWith(basename(fls), paste0(stem, ".")) &
          !startsWith(basename(fls), paste0(stem, ".part"))]
  }
  # removeKilledWrites() removes, from a layer's folder, the temporary files of writes that were
  # killed (see writeSavedLayer()). A write's files are named
  # "<flName>_<key>.part-<node>-<process id>-<random>.<ext>", and those of one write are removed
  # together once none of them has changed for 24 hours, as a write in progress keeps changing its
  # files. Those of every key are removed, so that those of a key that has since changed are too
  removeKilledWrites <- function(intDir, flName) {
    fls <- list.files(intDir, full.names = TRUE)
    rest <- substring(basename(fls), nchar(flName) + 2L)
    isPart <- startsWith(basename(fls), paste0(flName, "_")) &
      grepl("^[^.]+[.]part-[A-Za-z0-9-]+[.]", rest)
    if (any(isPart)) {
      writeId <- sub("^([^.]+[.]part-[A-Za-z0-9-]+)[.].*$", "\\1", rest[isPart])
      age <- difftime(Sys.time(), file.mtime(fls[isPart]), units = "hours")
      recent <- unique(writeId[is.na(age) | age <= 24])
      unlink(fls[isPart][!writeId %in% recent])
    }
  }
  # writeSavedLayer() writes a layer to be saved under a temporary name of its own,
  # "<stem>.part-<node>-<process id>-<random>.<ext>" (the node name with characters other than
  # letters, digits and "-" replaced by "-": runs on two machines can share the folder and a
  # process id), then removes the other files under the final name (e.g., an earlier layer's
  # sidecars or journal, which could be read with the new files) and renames each file written to
  # "<stem>.<ext>", fullFlName last: a layer counts as saved once fullFlName exists, so a write
  # that fails, is interrupted or is killed before it is complete never leaves that file. Only the
  # temporary files are a call's own: one that fails or is interrupted removes them (on.exit()),
  # and leaves any files it had already renamed, without fullFlName, for the next save of the
  # layer to remove. A killed write's temporary files are never read, and removeKilledWrites()
  # removes them. Two overlapping saves of the same layer are not coordinated: each can remove
  # files under the final name that the other has renamed, so the layer can be left with files
  # from both writes or, if one of them then stops, incomplete. A layer they leave without its
  # .shx, .dbf or .prj is prepared again on the next read; one missing only its .cpg is read back.
  # A call can also stop at the check that fullFlName exists after its renames while the other
  # call's save completes. A read during a save of the same layer is not coordinated either: a
  # read that finds a sidecar missing can remove the files the save has just renamed, so that the
  # save can stop at that check too, and the layer is then prepared again on a later read. Another
  # format needs another extension in fullFlName and another filetype; `...` passes its options to
  # terra::writeVector(), and the layer inside the file is named after the final stem.
  writeSavedLayer <- function(lay, fullFlName, filetype, ...) {
    stem <- tools::file_path_sans_ext(basename(fullFlName))
    node <- gsub("[^A-Za-z0-9-]", "-", Sys.info()[["nodename"]])
    tmpPrefix <- paste0(stem, ".part-", node, "-", Sys.getpid(), "-", basename(tempfile("")), ".")
    tmpFiles <- function() {
      fls <- list.files(dirname(fullFlName), full.names = TRUE)
      fls[startsWith(basename(fls), tmpPrefix)]
    }
    done <- FALSE
    on.exit(if (!done) unlink(tmpFiles()), add = TRUE)
    terra::writeVector(lay,
                       filename = file.path(dirname(fullFlName),
                                            paste0(tmpPrefix, tools::file_ext(fullFlName))),
                       filetype = filetype, layer = stem, ...)
    tmp <- tmpFiles()
    finals <- file.path(dirname(tmp),
                        paste0(stem, ".", substring(basename(tmp), nchar(tmpPrefix) + 1L)))
    isMain <- basename(finals) == basename(fullFlName)
    if (!any(isMain)) {
      stop("terra::writeVector() did not write ", tmpPrefix, tools::file_ext(fullFlName),
           call. = FALSE)
    }
    # fullFlName first, so that no layer counts as saved while the others are removed
    old <- savedLayerFiles(fullFlName)
    unlink(old[basename(old) == basename(fullFlName)])
    unlink(old)
    for (i in c(which(!isMain), which(isMain))) {
      if (!file.rename(tmp[i], finals[i])) {
        stop("Could not rename ", tmp[i], " to ", basename(finals[i]), call. = FALSE)
      }
    }
    if (!file.exists(fullFlName)) {
      stop(fullFlName, " is missing after its files were renamed", call. = FALSE)
    }
    done <- TRUE
    invisible(fullFlName)
  }

  disturbanceList <- lapply(unique(DT[["dataName"]]), function(DN){
    dataClassDT <- lapply(unique(DT[["dataClass"]]), function(DC){
      classSearchDT <- lapply(unique(DT[["classToSearch"]]), function(CTS){
        subDT1 <- DT[dataName == DN & 
                       dataClass == DC &
                       classToSearch == CTS]
        if (NROW(subDT1) == 0) return(NA)
        message(crayon::yellow(paste0("Preparing ", DN, 
                                      ": ", DC)))
        
        oneLay <- lapply(1:NROW(subDT1), function(index){

          subDT <- subDT1[index,]
          if (any(is.na(subDT[["URL"]]), 
                  is.null(subDT[["URL"]]), 
                  subDT[["URL"]] == "")){
            message(crayon::red(paste0(DN, ": ", DC, " doesn't have a URL. This should be fine for ",
                                       "potential layers of types 'Enlarging' and 'Connecting'. For ",
                                       "type 'Generating' or other layers, please make sure this is also valid.",
                                       "Returning NA")))
            return(NA)
          }
          # 1. create a separate folder for intermediate files
          CTS <- if (grepl(pattern = "/", CTS)) gsub(pattern = "/", replacement = "_", x = CTS) else 
            CTS
            
            flName <- paste(studyAreaName, 
                          DN,
                          DC,
                          CTS,
                          index,
                          sep = "_")
          intDir <- checkPath(file.path(destinationPath, flName),
                              create = TRUE)

          if (useSaved) {
            # .robustDigest() of a list gives one digest per element: these are combined into one
            layerKey <- reproducible::.robustDigest(
              c(keyVersion, saKey, rtmKey, unlist(reproducible::.robustDigest(as.list(subDT))))
            )
            fullFlName <- file.path(intDir, paste0(flName, "_", layerKey, ".shp"))
            # before the layer is read or written
            removeKilledWrites(intDir, flName)
            if (identical(useCache, "overwrite")) {
              # Remove the saved layer (all its files) before preparing it again: a layer prepared
              # with no features is not saved, and the old one must not be left to be read back.
              # The temporary files of a write in progress (<flName>_<layerKey>.part-*) are left:
              # they can be those of another call saving the layer
              unlink(savedLayerFiles(fullFlName))
            }
          }

          # fullFlName is set only if useSaved; otherwise readSaved is FALSE, so it is not used
          lay <- NULL
          unreadable <- FALSE
          if (readSaved && file.exists(fullFlName)) {
            # Load the layer if exists. One that cannot be read, that lacks its .shx, .dbf or .prj
            # (terra reads a shapefile without its .dbf or .prj, with no attributes or no CRS), or
            # that is read with no features (no empty layer is saved) is broken, e.g., by a disk
            # fault or other damage, by two saves of it at once, or by a read during a save: it is
            # removed and prepared again, rather than failing every later run. A layer with no CRS
            # is saved with no .prj, so it would be prepared again on every read. The module always
            # gives rasterToMatch as a SpatRaster, to which the layers are projected; only a direct
            # call with no rasterToMatch and a source with no CRS would prepare a layer again on
            # every read. A broken layer's files are removed before the warning, which
            # options(warn = 2) turns into an error
            lay <- tryCatch({
              if (endsWith(fullFlName, ".shp")) {
                lacking <- setdiff(c("shx", "dbf", "prj"),
                                   tools::file_ext(savedLayerFiles(fullFlName)))
                if (length(lacking)) {
                  stop("missing ", paste0(".", lacking, collapse = ", "), call. = FALSE)
                }
              }
              savedLay <- terra::vect(fullFlName)
              if (terra::nrow(savedLay) == 0L) stop("it has no features", call. = FALSE)
              savedLay
            }, error = function(e) {
              unlink(savedLayerFiles(fullFlName))
              warning("Could not read the saved layer ", fullFlName, " (", conditionMessage(e),
                      "): removing it and preparing the layer again", call. = FALSE)
              NULL
            })
            unreadable <- is.null(lay)
            if (!unreadable) message(paste0(flName, " exists, returning..."))
          }
          if (is.null(lay)){
            message(paste0(flName, if (!useSaved) {
              ": reproducible.useCache is FALSE, creating without saving..."
            } else if (!readSaved) {
              ": reproducible.useCache is \"overwrite\", creating again..."
            } else if (unreadable) {
              " could not be read, creating again..."
            } else {
              " doesn't exist, creating..."
            }))
            
            if (subDT[["dataType"]] == "mif"){ # FOR mif files
              ID <- as_id(subDT[["URL"]])
              isGDrive <- if (is.na(ID)) FALSE else TRUE
              if (isGDrive){
                drive_download(file = as_id(ID), path = file.path(intDir, subDT[["fileName"]]),
                               overwrite = TRUE)
                unzip(zipfile = list.files(intDir, full.names = TRUE, pattern = ".zip"), exdir = intDir)
              } else {
                download.file(url = subDT[["URL"]], destfile = file.path(intDir, subDT[["fileName"]]))
                unzip(zipfile = list.files(intDir, full.names = TRUE, pattern = ".zip"), exdir = intDir)
              }

              allTiles <- list.files(path = intDir, pattern = ".mif", full.names = TRUE)
              allLays <- lapply(allTiles, function(Lay){
                lay <- terra::vect(Lay)
                layR <- terra::project(x = lay, studyArea)
                croppedLay <- terra::crop(layR, studyArea)
                maskedLay <- terra::mask(croppedLay, studyArea)

                # We need to convert to raster because there are tiles in the shapefiles
                # and union takes too long
                if (NROW(maskedLay) == 0) return(NULL) # For small study areas, one of the tiles might
                # not intersect
                # terra::rast() gives the template's geometry (and converts a RasterLayer)
                rasLay <- terra::rasterize(maskedLay, terra::rast(rasterToMatch),
                                           field = names(layR)[grepl(names(layR),
                                                                     pattern = CTS)])
                return(rasLay)
              })
              allLays <- allLays[!sapply(allLays, is.null)]
              layRas <- do.call(what = terra::mosaic, args = allLays)
              lay <- terra::as.polygons(layRas)
            } else {
              FUN <- if (subDT[["dataType"]] %in% c("gdb", "shapefile", "mif")) "terra::vect" else
                if (subDT[["dataType"]] == "raster") "terra::rast" else
                  stop("dataType needs to be either 'shapefile', 'raster', 'mif' or 'gdb'")
              
              TF <- if (!is.na(subDT[["fileName"]])) subDT[["fileName"]] else NULL
              AE <- if (subDT[["dataType"]] == "shapefile") "similar" else NULL
          intDir <- checkPath(file.path(destinationPath, paste(DN, 
                                                                  DC, 
                                                                  CTS,
                                                                  sep = "_")), 
                                 create = TRUE)
              lay <- prepInputs(url = subDT[["URL"]], 
                                targetFile = TF, 
                                alsoExtract = AE,
                                studyArea = studyArea,
                                rasterToMatch = rasterToMatch,
                                destinationPath = intDir, 
                                fun = FUN, 
                                overwrite = getOption("reproducible.overwrite", FALSE))
              # On some SpaDES runs prepInputs can incorrectly drop all features even when
              # the source file overlaps the studyArea (e.g., forestry cutblocks). If that
              # happens, try a lightweight manual crop/mask from the raw file before giving up.
              if (inherits(lay, "SpatVector") && terra::nrow(lay) == 0) {
                src_raw <- sub("^file://", "", utils::URLdecode(subDT[["URL"]]))
                if (nzchar(src_raw) && file.exists(src_raw)) {
                  recovered <- tryCatch({
                    raw <- terra::vect(src_raw)
                    tgt <- if (inherits(rasterToMatch, "SpatRaster")) rasterToMatch else NULL
                    if (!is.null(tgt)) raw <- terra::project(raw, tgt)
                    if (!is.null(studyArea)) {
                      raw <- terra::crop(raw, studyArea)
                      raw <- terra::mask(raw, studyArea)
                    }
                    raw
                  }, error = function(...) NULL)
                  if (inherits(recovered, "SpatVector") && terra::nrow(recovered) > 0) {
                    lay <- recovered
                    message(crayon::yellow(paste0(
                      "Recovered ", terra::nrow(lay),
                      " features after prepInputs returned empty for ",
                      paste(DN, DC, CTS, sep = "/"), "."
                    )))
                  }
                }
              }
              # Ensure shapefile sidecars exist when reproducible hardlinks only .shp
              if (!is.null(TF) && endsWith(tolower(TF), ".shp")) {
                shp_out <- list.files(intDir, pattern = paste0("^", gsub("([\\^\\$\\.\\|\\(\\)\\[\\]\\+\\?\\{\\}\\\\])", "\\\\\\1", basename(TF)), "$"),
                                      full.names = TRUE)
                sidecars <- c(".dbf", ".shx", ".prj", ".cpg")
                if (!length(shp_out)) shp_out <- file.path(intDir, basename(TF))
                stem_out <- tools::file_path_sans_ext(shp_out[1])
                src_stem <- sub("^file://", "", utils::URLdecode(subDT[["URL"]]))
                src_stem <- tools::file_path_sans_ext(src_stem)
                for (ext in sidecars) {
                  dst <- paste0(stem_out, ext)
                  if (!file.exists(dst)) {
                    src <- paste0(src_stem, ext)
                    if (file.exists(src)) {
                      file.copy(src, dst, overwrite = FALSE)
                    }
                  }
                }
              }
              
              if (length(lay) == 0){
                  message(crayon::red(paste0("There are no ", DC, 
                                             ifelse(CTS == "", 
                                                    "", 
                                                    paste0(" (", CTS, ")")),
                                             " in the studyArea")))
                  return(NA)
              }
              if (is(lay, "SpatVector")){
                isValidLay <- all(terra::is.valid(lay))
                if (!isValidLay)
                  lay <- terra::makeValid(lay) # Some polygons may have errors, so we have to fix them
              }
              if (class(lay) %in% c("RasterLayer", "SpatRaster")){
                # If raster, make into a shapefile!
                lay <- as.polygons(lay)
              }
              if (subDT[["fieldToSearch"]] != ""){
                # If the layer is not empty and fieldToSearch exists, we need to make sure 
                # to get the correct features
                lay <- subset(lay, lay[[subDT[["fieldToSearch"]]]] == CTS) 
              }
            }
            # Save the layer if doesn't exist
            if (inherits(lay, "SpatVector") && terra::nrow(lay) == 0L) {
              message("Skipping write: empty SpatVector (", paste(DN, DC, CTS, sep = "/"), ")")
            } else if (useSaved) {
              writeSavedLayer(lay, fullFlName, filetype = "ESRI Shapefile")
            }
          }
          return(lay)
})

        combining <- tryCatch({
          do.call(rbind, oneLay)
          message(crayon::green("All ", length(oneLay), " layers for ",
                                DC, " can be successfully combined!"))
          TRUE
        }, error = function(e) {
          return(FALSE)
        })
        if (combining) {
          lay <- do.call(rbind, oneLay)
        } else {
          lay <- oneLay[[1]]
        }
        
        return(lay)
      })
      # Remove all NA layers
      laysToRemove <- unlist(lapply(1:length(classSearchDT), 
                                    function(LAY) all(is.na(classSearchDT[[LAY]]))))
      lay <- classSearchDT[!laysToRemove]
      if (length(lay) > 0){
        # We might have more than 1 list here, if we have different datasets 
        # for potential, for example
        names(lay) <- rep(DC, length(lay))
      } else {
        lay <- NA
      }
      return(lay)
    })
    message(crayon::green(paste0("All classes for ", DN," were processed!")))
    # Remove all NA layers
    lay <- dataClassDT[!is.na(dataClassDT)]
    lay <- unlist(lay)
    return(lay)
  })
  message(crayon::green("All datasets were processed!"))
  names(disturbanceList) <- unique(DT[["dataName"]])
  if (checkDisturbanceProportions){
    checkDisturbanceProportions(DT = DT, 
                                destinationPath = checkPath(file.path(destinationPath,
                                                                      paste0("proportions_",
                                                                             studyAreaName)),
                                                            create = TRUE),
                                studyArea = studyArea,
                                rasterToMatch = rasterToMatch)
  }
  return(disturbanceList)
}
