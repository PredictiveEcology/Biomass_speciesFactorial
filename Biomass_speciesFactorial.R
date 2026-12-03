defineModule(sim, list(
  name = "Biomass_speciesFactorial",
  description = paste(
    "Build and simulate a fully factorial combination of selected",
    "species traits to be used in LANDIS-II type models."
  ),
  keywords = "",
  authors = c(
    person("Eliot", "McIntire", email = "eliot.mcintire@nrcan-rncan.gc.ca", role = "aut"),
    person(c("Alex", "M."), "Chubaty", email = "achubaty@for-cast.ca", role = "ctb")
  ),
  childModules = character(0),
  loadOrder = list(after = "Biomass_borealDataPrep"), # it needs the `species` it creates
  version = list(Biomass_speciesFactorial = "1.1.0.9000"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = deparse(list("README.md", "Biomass_speciesFactorial.Rmd")),
  reqdPkgs = list("arrow", "cli", "data.table", "fs", "ggplot2", "qs2", "terra", "viridis",
                  "PredictiveEcology/LandR@development (>= 1.0.7.9025)",
                  "PredictiveEcology/Require@development (>= 1.0.1.9020)",
                  "PredictiveEcology/reproducible@development (>= 3.0.0)",
                  "PredictiveEcology/SpaDES.core@development (>= 3.0.3.9000)",
                  "PredictiveEcology/SpaDES.project@development (>= 0.0.7.9013)"),
  parameters = rbind(
    #defineParameter("paramName", "paramClass", value, min, max, "parameter description"),
    defineParameter(".plots", "character", "screen", NA, NA,
                    "Used by `Plots()` to output plots to 'screen', 'png', etc."),
    defineParameter(".plotInitialTime", "numeric", start(sim), NA, NA,
                    "Describes the simulation time at which the first plot event should occur."),
    defineParameter(".plotInterval", "numeric", NA, NA, NA,
                    "Describes the simulation time interval between plot events."),
    defineParameter(".saveInitialTime", "numeric", NA, NA, NA,
                    "Describes the simulation time at which the first save event should occur."),
    defineParameter(".saveInterval", "numeric", NA, NA, NA,
                    "This describes the simulation time interval between save events."),
    ## .seed is optional: `list('init' = 123)` will `set.seed(123)` for the `init` event only.
    defineParameter(".seed", "list", list(), NA, NA,
                    "Named list of seeds to use for each event (names)."),
    defineParameter(".useCache", "character", NA_character_, NA, NA,
                    "Should caching of events or module be used?"),
    defineParameter("factorialSize", "character", "medium", "small", "large",
                    paste("If user does not supply an explicit `argsForFactorial`, then they can",
                          "specify either 'small', 'medium' or 'large' to take default ones that",
                          "have different numbers of factorial combinations.",
                          "Smaller is faster and uses less RAM; larger is slower and uses more RAM.")),
    defineParameter("longevityFromSpecies", "logical", TRUE, NA, NA,
                    paste("If `TRUE` and the `species` input is available, the `longevity` values of",
                          "`argsForFactorial` are replaced by the (unique) longevities of `species`, so that every",
                          "species is simulated with exactly its own `longevity`, instead of with the nearest values",
                          "of a fixed grid. If `FALSE` or `species` is absent, `argsForFactorial$longevity` is used.")),
    defineParameter("initialB", "numeric", 10, 1, NA,
                    paste("initial cohort biomass at `age = 1`.",
                          "If `NA`, each cohort starts at its species' `maxANPP`, as a new cohort on",
                          "bare ground does in LANDIS-II Biomass Succession and in `Biomass_core`.",
                          "Must be greater than `P(sim)$minCohortBiomass`")),
    defineParameter("maxBInFactorial", "integer", NA_integer_, NA, NA,
                    paste("The maximum biomass for the factorial simulations.",
                          "A single value, used as `maxB` for every species (the cap on one species' biomass in a pixel).",
                          "If `NA`, the mean `maxB` of the `speciesEcoregion` input is used (rounded), which",
                          "reduces bias relative to an arbitrary value; if that input is unavailable,",
                          "the fallback is 5000.")),
    defineParameter("minCohortBiomass", "numeric", 9, NA, NA,
                    paste("The smallest amount of biomass before a cohort is removed from a simulation.",
                    "Barring removal via this parameter, cohorts can persist with B = 1 until age = longevity.")),
    defineParameter("readExperimentFiles", "logical", TRUE, NA, NA,
                    paste("Reads all the `cohortData` files that were saved to disk during the experiment.",
                          "Note that this can be run even if `runExperiment = FALSE`.")),
    defineParameter("runExperiment", "logical", TRUE, NA, NA,
                    paste("A logical indicating whether to run the experiment (may take time).",
                          "See `readExperimentFiles`, which may be useful if the `cohortData` files",
                          "have already been saved and all that is needed is reading them in."))
  ),
  inputObjects = bindrows(
    expectsInput("argsForFactorial", "list",
                 desc = paste(
                   "A named list of parameters in the species table, with the range of values",
                   "they each should take. Internally, this module will run `expand.grid` on these,",
                   "then will take the 'upper triangle' of the array, including the diagonal."
                 ),
                 sourceURL = NA),
    expectsInput("speciesEcoregion", "data.table",
                 desc = paste("Optional. `speciesEcoregion` table from `Biomass_borealDataPrep`, with a `maxB` column.",
                              "Used to set `maxBInFactorial` to the mean `maxB` when that parameter is `NA`."),
                 sourceURL = NA),
    expectsInput("species", "data.table",
                 desc = paste("Optional. Invariant species traits table from `Biomass_borealDataPrep`, with a `longevity`",
                              "column. If supplied (and `P(sim)$longevityFromSpecies` is `TRUE`), the factorial uses",
                              "the longevities of these species."),
                 sourceURL = NA)
  ),
  outputObjects = bindrows(
    createsOutput("cohortDataFactorial_path", "fs_path",
                  desc = paste(
                    "Path where the `cohortDataFactorial` object is written as an `arrow` dataset.",
                    "This dataset is a large `cohortData` table (*sensu* `Biomass_core`) columns",
                    "necessary for running `Biomass_core`",
                    "(e.g., `longevity`, `growthcurve`, `mortalityshape`, etc.).",
                    "It will have unique species for unique combination of the `argsForFactorial`,",
                    "and a fixed  value for all other species traits.",
                    "Currently, these are set to defaults internally."
                  )
    ),
    createsOutput("meanEcoMaxB", "integer",
                  desc = paste("Mean `maxB` of `speciesEcoregion` (5000 if unavailable). Used as `maxBInFactorial`",
                               "when that parameter is `NA`; `Biomass_speciesParameters` uses it in the same way.")),
    createsOutput("factorialOutputs", "data.table",
                  desc = paste(
                    "A data.table of the `outputs(sim)` that is used during the factorial.",
                    "This will give the file names of all the `cohortData` files that were produced."
                  )
    ),
    createsOutput("speciesTableFactorial_path", "fs_path",
                  desc = paste(
                    "Path where the `speciesTableFactorial` object is written as an `arrow` dataset.",
                    "A large species table (*sensu* `Biomass_core`) with all columns necessary for",
                    "running `Biomass_core`, e.g., `longevity`, `growthcurve`, `mortalityshape`, etc..",
                    "It will  have unique species for unique combination of the `argsForFactorial`,",
                    "and a fixed value for all other species traits.",
                    "Currently, these are set to defaults internally."
                  )
    )
  )
))

## event types
#   - type `init` is required for initialization

doEvent.Biomass_speciesFactorial <- function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      sim <- Init(sim)

      if (isTRUE(P(sim)$runExperiment)) {
        RunExperiment(
          speciesTableFactorial = mod$speciesTableFactorial,
          paths = mod$paths,
          pathsOrig = mod$pathsOrig,
          times = mod$times,
          modules = modules(sim),
          minCohortB = P(sim)$minCohortBiomass,
          initialB = P(sim)$initialB,
          maxBInFactorial = mod$maxBInFactorial,
          factorialOutputs = sim$factorialOutputs,
          knownDigest = mod$dig
        ) |>
          Cache(omitArgs = c("speciesTableFactorial", "factorialOutputs", "maxBInFactorial"))
      }

      if (isTRUE(P(sim)$readExperimentFiles)) {
        mod$cohortDataFactorial <- ReadExperimentFiles(sim$factorialOutputs) |>
          Cache(.cacheExtra = mod$dig, omitArgs = c("factorialOutputs"))
      }

      ## run these next events right away (use negative 'priority' value)
      sim <- scheduleEvent(sim, P(sim)$.plotInitialTime, "Biomass_speciesFactorial", "plot", eventPriority = -1)
      ## `save` must not depend on a plot parameter (`.plotInitialTime = NA` would never schedule it), and
      ## runs before the other modules' `init` (priority `.first()` = 1), so Biomass_speciesParameters sees the paths
      sim <- scheduleEvent(sim, start(sim), "Biomass_speciesFactorial", "save", eventPriority = -1)
    },
    plot = {
      plotFactorial(sim)
    },
    save = {
      ## One copy in reproducible.destinationPathShared (if set); this run's outputPath gets hard links.
      ## With readExperimentFiles = FALSE there is no cohortData table, so it is not saved and has no path.
      files <- saveFactorialFiles(
        mod$cohortDataFactorial, mod$speciesTableFactorial, dig = mod$dig, destinationPath = outputPath(sim),
        maxB = mod$maxBInFactorial
      )
      if ("cohortData" %in% names(files)) {
        sim$cohortDataFactorial_path <- fs::as_fs_path(files[["cohortData"]])
      }
      sim$speciesTableFactorial_path <- fs::as_fs_path(files[["speciesTable"]])

      ## NOTE: needs to be character (registerOutputs chokes on fs_path class)
      for (f in files) sim <- registerOutputs(f, sim)

      ## cleanup + get rid of the arrow dataset pointers so Cache() can be used on the simList
      mod$cohortDataFactorial <- NULL
      mod$speciesTableFactorial <- NULL

      gc(reset = TRUE)
    },
    warning(paste("Undefined event type: \'", current(sim)[1, "eventType", with = FALSE],
                  "\' in module \'", current(sim)[1, "moduleName", with = FALSE], "\'", sep = ""))
  )
  return(invisible(sim))
}

## event functions
#   - keep event functions short and clean, modularize by calling subroutines from section below.

Init <- function(sim) {
  if (!is.na(P(sim)$initialB)) {
    if (P(sim)$initialB <= P(sim)$minCohortBiomass) {
      stop("P(sim)$initialB must be greater than P(sim)$minCohortBiomass ",
           "or all cohorts will be removed during factorial simulation.")
    }
  }

  if (isTRUE(P(sim)$longevityFromSpecies) && suppliedElsewhere("species", sim)) {
    sim$argsForFactorial$longevity <- speciesLongevities(sim$species)
    message("Biomass_speciesFactorial: factorial `longevity` set to those of `species`: ",
            paste(sim$argsForFactorial$longevity, collapse = ", "))
  }

  sim$meanEcoMaxB <- meanEcoMaxB(sim$speciesEcoregion)
  mod$maxBInFactorial <- if (is.na(P(sim)$maxBInFactorial)) sim$meanEcoMaxB else as.integer(P(sim)$maxBInFactorial)
  message("Biomass_speciesFactorial: using maxBInFactorial = ", mod$maxBInFactorial)

  ## The goal of this Init is to get the list of files so that we can "skip" the main runExperiment event
  ##   if desired. We will still have the list of files that would be created.
  endTime <- max(sim$argsForFactorial$longevity)
  mod$times <- list(start = 0, end = endTime)

  message("Setting up factorial combinations of species traits, and associated initial cohortData table")
  mod$dig <- factorialDigest(sim$argsForFactorial, P(sim)$initialB,
                             P(sim)$minCohortBiomass, mod$maxBInFactorial)
  mod$pathsOrig <- paths(sim) ## TODO: confirm this
  on.exit({
    suppressMessages(do.call(setPaths, mod$pathsOrig))
  })
  mod$paths <- mod$pathsOrig
  mod$paths$outputPath <- file.path(inputPath(sim), paste0("factorial_", mod$dig))
  mod$paths$modulePath <- file.path(modulePath(sim), currentModule(sim), "submodules")

  sim$factorialOutputs <- factorialOutputs(times = mod$times, paths = mod$paths) |>
    Cache(.cacheExtra = mod$dig)

  ## Next sequence is all dependent on argsForFactorial, so do digest once
  species1And2 <- do.call(factorialSpeciesTable, sim$argsForFactorial) |>
    Cache(.cacheExtra = mod$dig, omitArgs = c("args"))
  speciesTable <- factorialSpeciesTableFillOut(species1And2) |>
    Cache(.cacheExtra = mod$dig, omitArgs = "speciesTable")
  mod$speciesTableFactorial <- speciesTable

  return(invisible(sim))
}

## Mean `maxB` of `speciesEcoregion`, or 5000 if it is unavailable
meanEcoMaxB <- function(speciesEcoregion = NULL, fallback = 5000L) {
  if (!is.null(speciesEcoregion) && NROW(speciesEcoregion) > 0 && "maxB" %in% names(speciesEcoregion)) {
    m <- mean(speciesEcoregion$maxB, na.rm = TRUE)
    if (is.finite(m) && m > 0) return(as.integer(round(m)))
  }
  as.integer(fallback)
}

factorialOutputs <- function(times, paths) {
  outputs <- expand.grid(
    objectName = "cohortData",
    saveTime = unique(seq(times$start, times$end, by = 10)),
    eventPriority = 1,
    fun = "qs2::qs_save",
    stringsAsFactors = FALSE
  ) |>
    data.frame()

  suppressMessages({
    ss <- simInit(paths = paths, outputs = outputs, times = mod$times)
  })
  outputs(ss)
}

## Everything that defines the content of the factorial; names its files and keys its caches
factorialDigest <- function(argsForFactorial, initialB, minCohortBiomass, maxBInFactorial) {
  ## `NA` is keyed by its rule, so a factorial built under the old `NA` rule (`maxBInFactorial / 30`)
  ## is not reused; a numeric `initialB` keeps its digest
  if (is.null(initialB) || isTRUE(is.na(initialB))) initialB <- "maxANPP"
  CacheDigest(list(argsForFactorial, initialB, minCohortBiomass, maxBInFactorial))$outputHash
}

#' Save the factorial tables once and hard link them into `destinationPath`
#'
#' The tables are large (about 1.5 GB), so each run folder must not hold its own copy.
#' `prepInputs()` runs `writeFactorialFile()` only if the file is missing. If
#' `reproducible.destinationPathShared` is set, it writes there once and hard links the file
#' into `destinationPath`; otherwise it writes into `destinationPath`.
#' Each table is one feather file, which `arrow::open_dataset(path, format = "feather")` reads.
#' The `maxB` used in the factorial is saved beside them in a small `.rds` file, so a project that reuses
#' the tables (e.g., `Biomass_speciesParameters`) can find it without running this module.
#' A `NULL` table is not written: an empty file under the digest would be reused, and the real
#' table never written.
#'
#' @param cohortData,speciesTable data.frames to save, or `NULL` to skip one.
#' @param maxB the `maxB` value used in the factorial, or `NULL` to skip it.
#' @param dig The module's digest of everything that defines the factorial; part of the file names.
#' @param destinationPath Directory that receives the (linked) files.
#'
#' @return Named character vector (`cohortData`, `speciesTable`, `maxB`) of the file paths in
#'   `destinationPath`, for the objects that are not `NULL`.
#' @export
saveFactorialFiles <- function(cohortData, speciesTable, dig, destinationPath, maxB = NULL) {
  files <- c(cohortData = paste0("cohortDataFactorial_", dig, ".df"),
             speciesTable = paste0("speciesTableFactorial_", dig, ".df"),
             maxB = paste0("maxBFactorial_", dig, ".rds"))
  tbls <- list(cohortData = cohortData, speciesTable = speciesTable, maxB = maxB)
  files <- files[!vapply(tbls, is.null, logical(1))]
  vapply(names(files), function(nm) {
    ## dlFun is a quoted call: prepInputs fills targetFile and destinationPath (the shared store
    ## when that option is set) and passes `tbl` on through `...`. writeFactorialFile goes through
    ## `...` too: inside a module it is not visible from the frames where prepInputs evaluates the call.
    prepInputs(targetFile = files[[nm]], destinationPath = destinationPath, fun = NA, useCache = FALSE,
               dlFun = quote(writeFactorialFile(tbl, targetFile, destinationPath)), tbl = tbls[[nm]],
               writeFactorialFile = writeFactorialFile) |>
      as.character()
  }, character(1))
}

## NOTE: arrow wants data.frame, not data.table (b/c of attributes etc.)
## prepInputs retries a quoted dlFun in other frames until `targetFile` and `destinationPath` resolve,
## so the arguments are forced before anything is written.
writeFactorialFile <- function(tbl, targetFile, destinationPath) {
  force(tbl); force(targetFile); force(destinationPath)
  if (tools::file_ext(targetFile) == "rds") {
    saveRDS(tbl, file.path(destinationPath, targetFile))
  } else {
    arrow::write_feather(as.data.frame(tbl), file.path(destinationPath, targetFile))
  }
  NULL ## tells prepInputs the function wrote the file itself
}

#' Run the factorial simulation experiment
#'
#' NOTE: this function is invoked for its side effects of writing output files to disk
#'
#' @export
RunExperiment <- function(speciesTableFactorial, maxBInFactorial,
                          knownDigest, factorialOutputs, minCohortB,
                          initialB, paths, pathsOrig, times, modules) {
  speciesEcoregion <- factorialSpeciesEcoregion(
    speciesTableFactorial,
    maxBInFactorial = maxBInFactorial
  ) |>
    Cache(.cacheExtra = knownDigest, omitArgs = c("speciesTable"))

  ## `initialB = NA`: each cohort starts at its species' maxANPP (see factorialCohortData())
  if ((is.null(initialB) || isTRUE(is.na(initialB))) && any(speciesEcoregion$maxANPP <= minCohortB)) {
    stop("With `initialB = NA` cohorts start at `maxANPP`, which must be greater than ",
         "`minCohortBiomass`: raise `maxBInFactorial` or the smallest `mANPPproportion`.")
  }

  cohortData <- factorialCohortData(speciesTableFactorial, speciesEcoregion, initialB = initialB) |>
    Cache(.cacheExtra = knownDigest, omitArgs = c("speciesTable", "speciesEcoregion"))

  ## Maps
  pixelGroupMap <- factorialPixelGroupMap(cohortData)
  studyArea <- as.polygons(terra::ext(pixelGroupMap), crs = "")
  crs(studyArea) <- crs(pixelGroupMap)
  rasterToMatch <- pixelGroupMap
  ecoregionMap <- pixelGroupMap
  levels(ecoregionMap) <- data.frame(
    ID = 1:max(cohortData$pixelGroup, na.rm = TRUE),
    ecoregion = 1,
    ecoregionGroup = 1,
    stringsAsFactors = TRUE
  )

  ## Simple Tables
  minRelativeB <- data.table("ecoregionGroup" = factor(1), minRelativeBDefaults())
  ecoregion <- data.table("ecoregionGroup" = as.factor(1), "active" = "yes")

  ## Make sppColors
  sppColors <- viridis::viridis(n = NROW(speciesTableFactorial))
  names(sppColors) <- speciesTableFactorial$species

  modulesInProject <- list.dirs(pathsOrig$modulePath, full.names = TRUE, recursive = FALSE) |>
    as.list()
  names(modulesInProject) <- modulesInProject
  modulesInProject <- lapply(modulesInProject, basename)
  modules <- modifyList(modules, modulesInProject)

  if (!any("Biomass_core" %in% modules)) {
    moduleNameAndBranch <- c("PredictiveEcology/Biomass_core@development (>= 1.3.9)")
    modules <- Require::extractPkgName(moduleNameAndBranch)
    getModule(moduleNameAndBranch, modulePath = paths$modulePath, overwrite = TRUE) # will only overwrite if wrong version
  } else {
    paths$modulePath <- pathsOrig$modulePath
    modules <- "Biomass_core"
  }

  parameters <- list(
    Biomass_core = list(
      .maxMemory = 1e9,
      .plots = NULL,
      .saveInitialTime = NA,
      .saveInterval = NA,
      .useParallel = 1,
      .useCache = NULL,
      calcSummaryBGM = NULL,
      initialBiomassSource = "cohortData",
      seedingAlgorithm = "noSeeding",
      sppEquivCol = "B_factorial",
      successionTimestep = 10,
      vegLeadingProportion = 0,
      minCohortBiomass = minCohortB,
      initialB = initialB
    )
  )

  speciesLayers <- "species"

  ## 2022-06-30 AMC: cannot pass an empty data.table or Biomass_core tries to guess with
  ## actual species names, and will fail when calling sppHarmonize().
  sppEquivFactorial <- data.table(B_factorial = speciesTableFactorial$species)

  ## speciesLayers needed or module stops, but object unused
  objects <- list(
    cohortData = cohortData,
    ecoregion = ecoregion,
    ecoregionMap = ecoregionMap,
    minRelativeB = minRelativeB,
    pixelGroupMap = pixelGroupMap,
    species = speciesTableFactorial,
    speciesEcoregion = speciesEcoregion,
    speciesLayers = speciesLayers,
    sppColorVect = sppColors,
    sppEquiv = sppEquivFactorial,
    sppNameVector = speciesTableFactorial$species,
    studyArea = studyArea,
    rasterToMatch = rasterToMatch
  )

  opts <- options(
    LandR.assertions = FALSE,
    LandR.verbose = 0,
    spades.moduleCodeChecks = FALSE,
    spades.recoveryMode = FALSE
  )

  message("Running simulation with all combinations; cohortData objects are saved in ", paths$outputPath)
  on.exit({
    suppressMessages(do.call(setPaths, mod$pathsOrig))
    options(opts)
  }, add = TRUE)

  mySimOut <- simInitAndSpades(
    times = times,
    params = parameters,
    modules = modules,
    paths = paths,
    objects = objects,
    outputs = factorialOutputs,
    debug = 1,
    outputObjects = "pixelGroupMap"
  ) |>
    Cache(
      .cacheExtra = list(knownDigest, paths$outputPath),
      omitArgs = c("objects", "params", "debug", "paths")
    )

  ## NOTE: the outputs of this function we care about are the output files written to disk
  return(invisible(NULL))
}

ReadExperimentFiles <- function(factorialOutputs) {
  factorialOutputs <- as.data.table(factorialOutputs)[objectName == "cohortData"]
  fEs <- .fileExtensions()
  cdsList <- by(factorialOutputs, factorialOutputs[, "saveTime"], function(x) {
    fE <- reproducible:::fileExt(x$file)
    wh <- fEs[fEs$exts %in% fE, ]
    message(cli::col_green("reading: "))
    cat(cli::col_green(x$file, "..."))
    cd <- getFromNamespace(wh$fun, ns = asNamespace(wh$package))(x$file)[, .(speciesCode, age, B, pixelGroup)]
    cat(cli::col_green(" Done!\n"))
    return(cd)
  })
  message("rbindlisting the cohortData objects")
  cds <- rbindlist(cdsList, use.names = TRUE, fill = TRUE)

  return(invisible(cds))
}

plotFactorial <- function(sim) {
  cohortDataForPlot <- subsampleForPlot(mod$cohortDataFactorial, mod$speciesTableFactorial) |>
    Cache(.cacheExtra = mod$dig, omitArgs = c("cds", "speciesTableFactorial"))

  ## Filename on Windows can't have colon ":"
  Plots(
    cohortDataForPlot,
    usePlot = FALSE,
    fn = ggplotFactorial,
    filename = paste0("cohortFactorial_", gsub(":", "_", Sys.time())),
    ggsaveArgs = list(width = 12, height = 7)
  ) ## TODO: saving ggplot object using qs is SLOW -- massive file

  return(invisible(sim))
}

subsampleForPlot <- function(cds, speciesTableFactorial) {
  uniq <- unique(cds$pixelGroup)
  sam <- Cache(sample, uniq, 64)
  ff <- cds[pixelGroup %in% sam]
  ff[, Sp := gsub(".+_", "", speciesCode)]
  ff[grep("^Sp", Sp, invert = TRUE), Sp := "Single"]
  ff[, maxB := max(B), by = "pixelGroup"]
  setkeyv(ff, c("pixelGroup", "Sp", "age"))
  ff[, diffB := B[2] - B[1], by = c("age", "pixelGroup")]
  ff[is.na(diffB), diffB := 0]
  ff[, maxDiffB := max(diffB, na.rm = TRUE), by = c("pixelGroup")]
  setorderv(ff, "maxDiffB")

  ff <- speciesTableFactorial[ff, on = c("species" = "speciesCode")]

  ff[, Title := paste0(maxDiffB, "_", pixelGroup)]
  ff[,
     params := paste0(unique(Sp), "(l=", unique(longevity), ";g=", unique(growthcurve),
                      ";m=", unique(mortalityshape), ";p=", unique(mANPPproportion ), ")"),
     by = c("Sp", "pixelGroup")]
  ff[, Title := paste0(unique(params), collapse = "\n"), by = "pixelGroup"]
  ff
}

ggplotFactorial <- function(ff) {
  sam <- unique(ff$pixelGroup)
  title <- paste0("Factorial Experiment: ", length(sam), " random plot")
  gg1 <- ggplot(ff, aes(x = age, y = B, colour = Sp)) +
    geom_line() +
    facet_wrap(~Title, nrow = ceiling(sqrt(length(sam))), scales = "fixed") +
    ggtitle(title) +
    theme(strip.text.x = element_text(size = 5))

  gg1
}

.inputObjects <- function(sim) {
  dPath <- asPath(inputPath(sim), 1)
  message(currentModule(sim), ": using dataPath '", dPath, "'.")

  if (!suppliedElsewhere("argsForFactorial")) {
    sim$argsForFactorial <- switch(
      P(sim)$factorialSize,
      large = list(
        cohortsPerPixel = 1:2,
        growthcurve = seq(0.65, 0.85, 0.02),
        mortalityshape = seq(20, 25, 2),
        longevity = seq(125, 600, 25), # not 600 -- too big
        mANPPproportion = seq(3.5, 6, 0.25)
      ),
      medium = list(
        cohortsPerPixel = 1:2,
        growthcurve = seq(0.65, 0.85, 0.02),
        mortalityshape = seq(20, 25, 2),
        longevity = seq(125, 600, 50),
        mANPPproportion = seq(3.5, 6, 0.3)
      ),
      small = list(
        cohortsPerPixel = 1:2,
        growthcurve = seq(0.65, 0.85, 0.2),
        mortalityshape = seq(20, 25, 5),
        longevity = seq(125, 600, 100),
        mANPPproportion = seq(3.5, 6, 1)
      )
    )
  }
  return(invisible(sim))
}
