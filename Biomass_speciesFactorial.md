---
title: "Biomass_speciesFactorial Manual"
subtitle: "v.1.1.0.9000"
date: "Last updated: 2026-12-02"
output:
  bookdown::html_document2:
    toc: true
    toc_float: true
    theme: sandstone
    number_sections: false
    df_print: paged
    keep_md: yes
editor_options:
  chunk_output_type: console
bibliography: citations/references_Biomass_speciesFactorial.bib
link-citations: true
always_allow_html: true
---

<!-- the following are text references used in captions for LaTeX compatibility -->
(ref:Biomass-speciesFactorial) *Biomass_speciesFactorial*




[![made-with-Markdown](figures/markdownBadge.png)](https://commonmark.org)

<!-- if knitting to pdf remember to add the pandoc_args: ["--extract-media", "."] option to yml in order to get the badge images -->

#### Authors:

Eliot McIntire <eliot.mcintire@nrcan-rncan.gc.ca> [aut], Alex M. Chubaty <achubaty@for-cast.ca> [ctb]
<!-- ideally separate authors with new lines, '\n' not working -->

## Module Overview

### Module summary {#bsppfact-summary}

Create and run a factorial simulation experiment for LANDIS-II-like species traits.

Each combination of the traits in `argsForFactorial` (by default `growthcurve`, `mortalityshape`, `longevity` and `mANPPproportion`) is a "species".
These species are simulated with *Biomass_core*, growing alone or in pairs in a pixel, without seed dispersal, and the resulting cohort biomasses are saved.
*Biomass_speciesParameters* compares these theoretical growth curves to growth curves from permanent sample plot data, to calibrate the species traits used by *Biomass_core*.

### Module inputs and parameters {#bsppfact-inputs-params}

Table \@ref(tab:moduleInputs-Biomass-speciesFactorial) shows the full list of module inputs.

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleInputs-Biomass-speciesFactorial)(\#tab:moduleInputs-Biomass-speciesFactorial)List of (ref:Biomass-speciesFactorial) input objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> objectName </th>
   <th style="text-align:left;"> objectClass </th>
   <th style="text-align:left;"> desc </th>
   <th style="text-align:left;"> sourceURL </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> argsForFactorial </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> A named list of parameters in the species table, with the range of values they each should take. Internally, this module will run `expand.grid` on these, then will take the 'upper triangle' of the array, including the diagonal. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> speciesEcoregion </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Optional. `speciesEcoregion` table from `Biomass_borealDataPrep`, with a `maxB` column. Used to set `maxBInFactorial` to the mean `maxB` when that parameter is `NA`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> species </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Optional. Invariant species traits table from `Biomass_borealDataPrep`, with a `longevity` column. If supplied (and `P(sim)$longevityFromSpecies` is `TRUE`), the factorial uses the longevities of these species. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
</tbody>
</table>

Summary of user-visible parameters (Table \@ref(tab:moduleParams-Biomass-speciesFactorial))


<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleParams-Biomass-speciesFactorial)(\#tab:moduleParams-Biomass-speciesFactorial)List of (ref:Biomass-speciesFactorial) parameters and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> paramName </th>
   <th style="text-align:left;"> paramClass </th>
   <th style="text-align:left;"> default </th>
   <th style="text-align:left;"> min </th>
   <th style="text-align:left;"> max </th>
   <th style="text-align:left;"> paramDesc </th>
   <th style="text-align:left;"> cacheKey </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> .plots </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> screen </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Used by `Plots()` to output plots to 'screen', 'png', etc. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .plotInitialTime </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Describes the simulation time at which the first plot event should occur. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .plotInterval </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Describes the simulation time interval between plot events. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .saveInitialTime </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Describes the simulation time at which the first save event should occur. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .saveInterval </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> This describes the simulation time interval between save events. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .seed </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Named list of seeds to use for each event (names). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .useCache </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Should caching of events or module be used? </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> factorialSize </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> medium </td>
   <td style="text-align:left;"> small </td>
   <td style="text-align:left;"> large </td>
   <td style="text-align:left;"> If user does not supply an explicit `argsForFactorial`, then they can specify either 'small', 'medium' or 'large' to take default ones that have different numbers of factorial combinations. Smaller is faster and uses less RAM; larger is slower and uses more RAM. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> longevityFromSpecies </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> If `TRUE` and the `species` input is available, the `longevity` values of `argsForFactorial` are replaced by the (unique) longevities of `species`, so that every species is simulated with exactly its own `longevity`, instead of with the nearest values of a fixed grid. If `FALSE` or `species` is absent, `argsForFactorial$longevity` is used. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> initialB </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 10 </td>
   <td style="text-align:left;"> 1 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> initial cohort biomass at `age = 1`. If `NA`, each cohort starts at its species' `maxANPP`, as a new cohort on bare ground does in LANDIS-II Biomass Succession and in `Biomass_core`. Must be greater than `P(sim)$minCohortBiomass` </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> maxBInFactorial </td>
   <td style="text-align:left;"> integer </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> The maximum biomass for the factorial simulations. A single value, used as `maxB` for every species (the cap on one species' biomass in a pixel). If `NA`, the mean `maxB` of the `speciesEcoregion` input is used (rounded), which reduces bias relative to an arbitrary value; if that input is unavailable, the fallback is 5000. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> minCohortBiomass </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 9 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> The smallest amount of biomass before a cohort is removed from a simulation. Barring removal via this parameter, cohorts can persist with B = 1 until age = longevity. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> readExperimentFiles </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Reads all the `cohortData` files that were saved to disk during the experiment. Note that this can be run even if `runExperiment = FALSE`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> runExperiment </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> A logical indicating whether to run the experiment (may take time). See `readExperimentFiles`, which may be useful if the `cohortData` files have already been saved and all that is needed is reading them in. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
</tbody>
</table>

### Events {#bsppfact-events}

The module has three events, which all happen at the start of the simulation:

1.  `init` -- builds the factorial table of species traits from `argsForFactorial`.
    If `argsForFactorial` is not supplied, it uses one of three default designs, chosen with `factorialSize` (`"small"`, `"medium"` or `"large"`).
    Species are combined so that each pixel group has one species (`cohortsPerPixel = 1`) or a pair of species (`cohortsPerPixel = 2`).
    Then:
    -   if `runExperiment = TRUE`, it runs *Biomass_core* for as many years as the largest `longevity`, with no seeding and with `maxBInFactorial` as the maximum biomass of every species.
        *Biomass_core* is downloaded from its `development` branch, unless it is already in the project's module folder.
        `cohortData` is saved every 10 years, in a folder named `factorial_<digest>` in the `inputPath`, where `<digest>` identifies the factorial design.
    -   if `readExperimentFiles = TRUE`, it reads all the saved `cohortData` files into one table.
        This can be done without re-running the experiment (`runExperiment = FALSE`) if the files already exist.

    Both steps are cached, so re-running the module with the same design does not repeat them.
    `init` also stops if `initialB` is not greater than `minCohortBiomass`, as all cohorts would be removed.

2.  `plot` -- see [Plotting](#bsppfact-plotting).

3.  `save` -- see [Saving](#bsppfact-saving).


<div class="figure">
<img src="figures/Biomass_speciesFactorial_eventFlow.png" alt="(ref:Biomass-speciesFactorial) events, as read from the module code with its default parameters." width="100%" />
<p class="caption">(\#fig:eventFlow-Biomass-speciesFactorial)(ref:Biomass-speciesFactorial) events, as read from the module code with its default parameters.</p>
</div>

Table \@ref(tab:eventObjects-Biomass-speciesFactorial) lists, for each object, the code that writes it and the code that only reads it.

<table class="table" style="width: auto !important; border-bottom: 0;">
<caption>(\#tab:eventObjects-Biomass-speciesFactorial)Where each object of (ref:Biomass-speciesFactorial) is written and read, in run order.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> Object </th>
   <th style="text-align:left;"> Written by </th>
   <th style="text-align:left;"> Read by </th>
  </tr>
 </thead>
<tbody>
  <tr grouplength="3"><td colspan="3" style="border-bottom: 1px solid;"><strong>Inputs</strong></td></tr>
<tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> argsForFactorial </td>
   <td style="text-align:left;"> .inputObjects (default), init: Init() </td>
   <td style="text-align:left;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> species </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> init: Init() </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> speciesEcoregion </td>
   <td style="text-align:left;">  </td>
   <td style="text-align:left;"> init: Init() </td>
  </tr>
  <tr grouplength="4"><td colspan="3" style="border-bottom: 1px solid;"><strong>Outputs</strong></td></tr>
<tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> factorialOutputs </td>
   <td style="text-align:left;"> init: Init() </td>
   <td style="text-align:left;"> init (own code) </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> meanEcoMaxB </td>
   <td style="text-align:left;"> init: Init() </td>
   <td style="text-align:left;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> cohortDataFactorial_path </td>
   <td style="text-align:left;"> save </td>
   <td style="text-align:left;">  </td>
  </tr>
  <tr>
   <td style="text-align:left;padding-left: 2em;" indentlevel="1"> speciesTableFactorial_path </td>
   <td style="text-align:left;"> save </td>
   <td style="text-align:left;">  </td>
  </tr>
</tbody>
<tfoot><tr><td style="padding: 0; " colspan="100%">
<sup></sup> Not shown, touching no object in the metadata: init: RunExperiment(), init: ReadExperimentFiles(), plot.</td></tr></tfoot>
</table>


#### .inputObjects {-}

during simInit: defaults for inputs not supplied

![](figures/Biomass_speciesFactorial_io_.inputObjects.png){width=100%}



#### Init() {-}

init event, step 1 of 3

![](figures/Biomass_speciesFactorial_io_init_Init.png){width=100%}



#### init (own code) {-}

the init event's own code, outside the functions it calls

![](figures/Biomass_speciesFactorial_io_init_own.png){width=100%}



#### save {-}

once, at start

![](figures/Biomass_speciesFactorial_io_save.png){width=100%}

`plot` and `save` are scheduled with a negative priority, so they run right after `init` and before the `init` events of other modules, such as *Biomass_speciesParameters*.

### Plotting {#bsppfact-plotting}

At `.plotInitialTime`, the module plots the biomass of each species against age, for 64 randomly chosen pixel groups (one panel per pixel group).
The panel titles give the traits of each species: longevity (`l`), `growthcurve` (`g`), `mortalityshape` (`m`) and `mANPPproportion` (`p`).
The figure is shown on screen or saved as a file named `cohortFactorial_<date and time>`, depending on `.plots`.

### Saving {#bsppfact-saving}

The `save` event writes two tables as feather files, which can be read with `arrow::open_dataset(path, format = "feather")`:

-   `speciesTableFactorial_<digest>.df` -- the species traits table of all the factorial species;
-   `cohortDataFactorial_<digest>.df` -- the `cohortData` of all simulated years (only if `readExperimentFiles = TRUE`).

These tables are large (around 1.5 GB), so they are written once.
If the option `reproducible.destinationPathShared` is set, they are written there and hard linked into the `outputPath`; otherwise they are written to the `outputPath`.
Their paths are the module outputs `speciesTableFactorial_path` and `cohortDataFactorial_path`, which are used by *Biomass_speciesParameters*.

### Module outputs {#bsppfact-outputs}

Description of the module outputs (Table \@ref(tab:moduleOutputs-Biomass-speciesFactorial)).

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleOutputs-Biomass-speciesFactorial)(\#tab:moduleOutputs-Biomass-speciesFactorial)List of (ref:Biomass-speciesFactorial) outputs and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> objectName </th>
   <th style="text-align:left;"> objectClass </th>
   <th style="text-align:left;"> desc </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> cohortDataFactorial_path </td>
   <td style="text-align:left;"> fs_path </td>
   <td style="text-align:left;"> Path where the `cohortDataFactorial` object is written as an `arrow` dataset. This dataset is a large `cohortData` table ( sensu `Biomass_core`) columns necessary for running `Biomass_core` (e.g., `longevity`, `growthcurve`, `mortalityshape`, etc.). It will have unique species for unique combination of the `argsForFactorial`, and a fixed value for all other species traits. Currently, these are set to defaults internally. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> meanEcoMaxB </td>
   <td style="text-align:left;"> integer </td>
   <td style="text-align:left;"> Mean `maxB` of `speciesEcoregion` (5000 if unavailable). Used as `maxBInFactorial` when that parameter is `NA`; `Biomass_speciesParameters` uses it in the same way. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> factorialOutputs </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> A data.table of the `outputs(sim)` that is used during the factorial. This will give the file names of all the `cohortData` files that were produced. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> speciesTableFactorial_path </td>
   <td style="text-align:left;"> fs_path </td>
   <td style="text-align:left;"> Path where the `speciesTableFactorial` object is written as an `arrow` dataset. A large species table ( sensu `Biomass_core`) with all columns necessary for running `Biomass_core`, e.g., `longevity`, `growthcurve`, `mortalityshape`, etc.. It will have unique species for unique combination of the `argsForFactorial`, and a fixed value for all other species traits. Currently, these are set to defaults internally. </td>
  </tr>
</tbody>
</table>

## Usage {#bsppfact-example}

A small factorial design, run on its own:


``` r
out <- SpaDES.project::setupProject(
  modules = "PredictiveEcology/Biomass_speciesFactorial@development",
  times = list(start = 0, end = 0),
  params = list(
    Biomass_speciesFactorial = list(factorialSize = "small", .plots = "png")
  )
)
sim <- SpaDES.core::simInitAndSpades2(out)

## the factorial species traits table
speciesTableFactorial <- arrow::open_dataset(sim$speciesTableFactorial_path, format = "feather")
```

In a project that also uses *Biomass_speciesParameters* (e.g. with the other LandR Biomass modules), *Biomass_speciesFactorial* runs before it and passes it the paths of the two tables, so only `"PredictiveEcology/Biomass_speciesFactorial@development"` needs to be added to `modules`.

### Links to other modules {#bsppfact-links-modules}

- <https://github.com/PredictiveEcology/Biomass_speciesData>;
- <https://github.com/PredictiveEcology/Biomass_speciesParameters>;
- <https://github.com/PredictiveEcology/Biomass_borealDataPrep>;
- <https://github.com/PredictiveEcology/Biomass_core>;

### Getting help {#bsppfact-help}

- <https://github.com/PredictiveEcology/Biomass_speciesFactorial/issues>

## References {#bsppfact-refs}

<!-- autogenerated from bibligraphy -->
