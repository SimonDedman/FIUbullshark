# FIUbullshark

<!-- badges: start -->
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24731742.svg)](https://doi.org/10.5281/zenodo.24731742)
<!-- badges: end -->

Analysis code for Florida International University (FIU) bull shark (*Carcharhinus leucas*) acoustic telemetry in Florida, from sharks tagged by Yannis Papastamatiou and the FIU lab team from 2023. It is laid out as an R package, but it is a set of analysis scripts rather than a general-purpose tool: the scripts read the project's own data from local paths (`loadloc`), so set those first.

## Scripts

Run in this order:

1. `R/telemetry_refactored.R`: builds the inputs for the [actel](https://cran.r-project.org/package=actel) package. It compiles the biometrics file; converts and compiles receiver VRL files and adds detections shared through the FACT network and partner arrays; builds the spatial, distances (via a transition layer on a gbm.auto basemap), and deployments files; logs the data fixes made; then runs summary, migration, and residency analyses.
2. `R/analysis_basic.R`: joins the cleaned detections to tag and receiver metadata, writes a CSV of all receivers, and draws abacus plots and detection maps.
3. `R/Em_abacus_bubbleplot.R`: abacus and bubble plot functions (Emily Spurgeon).
4. `R/Em_FWC_summaryplots_detectiondata_SD.R`: regional summary, abacus, and bubble plots of FWC receiver data; `R/Em_FWC_summaryplots_detectiondata.R` is Emily Spurgeon's original version.

`R/package-setup.R` records how the package skeleton was made.

## Installation

```r
remotes::install_github("SimonDedman/FIUbullshark")
```

The scripts also use tidyverse, tidylog, data.table, lubridate, ggrepel, gridExtra, actel, glatos, and gbm.auto.

## Citation

Please cite via [CITATION.cff](CITATION.cff) (GitHub's "Cite this repository" button).

## Licence

[MIT](LICENSE.md).

## Code of Conduct

Please note that this project is released with a [Contributor Code of Conduct](CODE_OF_CONDUCT.md). By contributing to this project, you agree to abide by its terms.
