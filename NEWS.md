Known issues: <https://github.com/PredictiveEcology/Biomass_speciesFactorial/issues>

# Biomass_speciesFactorial (development version)

* The inputs, parameters and outputs tables of `Biomass_speciesFactorial.Rmd` are drawn with `SpaDES.docs::moduleTable()` (SpaDES.docs 0.6.5.9000 or later). In a PDF they continue across pages with their header repeated, in place of a single float that was cut off at the bottom of the page or, when long enough, stopped LaTeX.
* The factorial now uses each species' own longevity. New parameter `longevityFromSpecies` (default `TRUE`) and optional input `species` (from `Biomass_borealDataPrep`): the `longevity` values of `argsForFactorial` are replaced by the unique longevities in `species`. Before, longevity came from a fixed grid (125, 175, ..., 575) that rarely contained a species' longevity, so `Biomass_speciesParameters` averaged the two nearest grid values and returned a slightly different longevity than the species table (e.g. 240 became 253). Now the values match exactly. This changes the factorial's digest, so it is rerun once. Set `longevityFromSpecies = FALSE` for the old behaviour. The module loads after `Biomass_borealDataPrep`.
* `maxBInFactorial` now defaults to `NA`: the factorial uses the mean `maxB` of the optional input `speciesEcoregion` (from `Biomass_borealDataPrep`), instead of a fixed 5000, to reduce bias. Without that input it falls back to 5000. The value is exported as the new object `meanEcoMaxB`, which `Biomass_speciesParameters` uses when its own `maxBInFactorial` is `NA`. Set an integer to override. This changes the factorial's digest, so it is rerun once.
* The `maxB` used in the factorial is saved beside the factorial tables (`maxBFactorial_<digest>.rds`), so `Biomass_speciesParameters` can use the same value when it reuses the saved tables without running this module.
* The README shows the module's events, the objects each reads and writes, and a figure per event, generated from the code (needs SpaDES.core 3.2.1.9068 or later; older versions leave them out).
* `initialB = NA` now starts each cohort at its species' `maxANPP`, as LANDIS-II Biomass Succession and `Biomass_core` (with `initialB = NA`) start a new cohort on bare ground. Before, every cohort started at `maxBInFactorial / 30` (167 with the default 5000), which the documentation called the LANDIS-II default; `maxB / 30` is LandR's default for `maxANPP`, not a rule for initial biomass. `NA` runs get a new digest, so they rerun once; a numeric `initialB` (the default, 10) keeps its digest and results.

# Biomass_speciesFactorial 1.1.0

This release changes how the module stores its large table of simulated growth curves. The results are saved once as files on disk instead of being held in memory, and projects that share a data folder reuse one copy instead of writing a new 1.5 GB copy for every run. The module now uses the current file format for saved objects, and the times at which results are recorded follow the simulation's start and end instead of a fixed range.

Several fixes make saved results more reliable. The files were sometimes not saved at all when plotting was turned off, and two settings were left out of the label that identifies a set of results, so a changed setting could reuse old results. The experiment reruns once after updating, because file names change.

* Save `cohortDataFactorial` and `speciesTableFactorial` as one feather file each, named by the module digest, via `prepInputs()` with a `dlFun` that runs only if the file is missing. With `reproducible.destinationPathShared` set, one shared copy is written and each run's `outputPath(sim)` gets a hard link, instead of a 1.5 GB `arrow::write_dataset()` copy per run. With `readExperimentFiles = FALSE` there is no cohortData table, so only the species table is saved and `cohortDataFactorial_path` is not set. Add `arrow` to `reqdPkgs`.
* Schedule the `save` event at `start(sim)` instead of `.plotInitialTime`: with `.plotInitialTime = NA` it never ran and `cohortDataFactorial_path`/`speciesTableFactorial_path` stayed `NULL` (found by Alex Chubaty).
* Fix the digest of the factorial (`mod$dig`): `minCohortBiomass` and `maxBInFactorial` were not in it (misplaced bracket, found by Alex Chubaty), and `P(sim)$minCohortB` partial-matched `minCohortBiomass`. File and cache names change, so the experiment reruns once.

# Biomass_speciesFactorial 1.0.1

* Wire the factorial outputs through `registerOutputs()`: register the `cohortDataFactorial` and `speciesTableFactorial` dataset paths as module outputs, coercing the paths to character because `registerOutputs()` chokes on the `fs_path` class.
* Migrate persisted-object storage from `qs` to `qs2` (drop `qs` from `reqdPkgs`; update the Rmd/md accordingly).
* Pass `initialB` through to `Biomass_core` alongside `minCohortBiomass`, and derive factorial save times from `times$start`/`times$end` instead of a hardcoded `seq(0, 100, by = 10)`.
* Fix Cache digest handling.

# Biomass_speciesFactorial 1.0.0

* Store the factorial results as on-disk `arrow` datasets: write `cohortDataFactorial` and `speciesTableFactorial` via `arrow::write_dataset()` (feather format, faster than parquet at this scale), add module parameters pointing to the dataset paths, and drop the in-memory arrow pointers before `Cache()`-ing the `simList` (PR #11).
* Rebuild the module manual/vignette from the current template: LaTeX/formatting fixes, add `citations/` (bibliography plus Ecology Letters CSL), and fix the GitHub Actions Rmd-render workflow.
* Merge contributed fixes (PR #8): update the SpaDES.project pointer.

# Biomass_speciesFactorial 0.0.13

* Add cohort-biomass parameters `initialB` and `minCohortBiomass`: default `initialB` to `round(maxBInFactorial / 30)` (LANDIS-II BSM default) when `NA`, guard against `NA` values, and validate that `initialB > minCohortBiomass`.
* Make `Biomass_core` execution optional and decoupled: move `runExperiment`/`readExperimentFiles` into the `init` event as `Cache()`d calls, reuse an existing `Biomass_core` in the project when present (otherwise fetch it via `getModule()`), and stop forcing all modules to be run together.
* Modernize the toolchain: switch from `SpaDES.install` to `SpaDES.project`, require `SpaDES.core (>= 2.0.2.9010)`, replace `raster` with `terra`, add `data.table` to `reqdPkgs`, qualify `getModule()` calls with the `PredictiveEcology/` prefix, and use `inputPath()` instead of `dataPath()`.
* Metadata and housekeeping: use the `person` class for authors, pass `sppEquiv`/`sppNameVector`/`sppEquivCol` to `Biomass_core`, keep nested module code under a `submodules/` subdirectory, and update the GitHub Actions Rmd workflow.
