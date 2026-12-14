# Spatial Discrete Event Simulation (SpaDES)

<!-- badges: start -->
[![R build status](https://github.com/PredictiveEcology/SpaDES/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/PredictiveEcology/SpaDES/actions)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/SpaDES)](https://cran.r-project.org/package=SpaDES)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.594049.svg)](https://doi.org/10.5281/zenodo.594049)
[![Codecov test coverage](https://codecov.io/gh/PredictiveEcology/SpaDES/branch/main/graph/badge.svg)](https://app.codecov.io/gh/PredictiveEcology/SpaDES?branch=main)
<!-- badges: end -->

<img align="right" width="80" pad="20" src="https://github.com/PredictiveEcology/SpaDES/raw/main/man/figures/SpaDES.png">

## Develop and run spatially explicit discrete event simulation models

**New to SpaDES? Start with the training manual:
[Robust and nimble scientific workflows, using SpaDES](https://predictiveecology.org/training/_book/).**
It covers installation, writing modules, running projects, caching, and worked examples.

`SpaDES` is a metapackage for event-based models, with a focus on spatially explicit models:
raster-based, event-based, and agent-based.
The simulation engine is in [`SpaDES.core`](https://spades-core.predictiveecology.org/), built on a discrete event simulation (DES) framework that makes models modular: you add functionality by adding modules.
[`SpaDES.tools`](https://spades-tools.predictiveecology.org/) adds modelling tools, [`reproducible`](https://reproducible.predictiveecology.org/) adds caching and data preparation, and [`SpaDES.project`](https://spades-project.predictiveecology.org/) sets up whole projects.

## Learn and explore

- [Training manual](https://predictiveecology.org/training/_book/): the main guide to using SpaDES.
- [Workshops](https://predictiveecology.org/Workshops.html): past and upcoming SpaDES workshops.
- [SpaDES modules](https://github.com/PredictiveEcology/SpaDES-modules/wiki/Modules-list): modules available to use or build on.
- [PredictiveEcology apps](https://apps.predictiveecology.org/): interactive results from SpaDES projects.
- [SpaDES 4 Dummies](https://ceresbarros.github.io/SpaDES4Dummies/): a short, gentle introduction.

## Installation

Packages are published on the PredictiveEcology r-universe, which has the latest versions for Windows, macOS and Linux.
The usual way to start is with `SpaDES.project`, which installs everything a project needs:

```r
repos <- c("https://predictiveecology.r-universe.dev", getOption("repos"))
options(repos = repos)
if (!require("pak")) install.packages("pak")
pak::pak(c("Require", "SpaDES.project"), ask = FALSE)
```

then follow [Setting up a project](https://predictiveecology.org/training/_book/setupProject.html) in the training manual.
To install only the metapackage, use `install.packages("SpaDES")` with the same `repos`.

Some spatial packages need system libraries (GDAL, GEOS, PROJ) or build tools.
See [Installing R and spatial packages](https://predictiveecology.org/training/_book/installRandSpatialPkgs.html) and [Troubleshooting package installation](https://predictiveecology.org/training/_book/TroubleshootingPackageInstallation.html).

## The SpaDES family of packages

**Core packages**

- [`SpaDES.core`](https://spades-core.predictiveecology.org/): the simulation engine.
- [`SpaDES.tools`](https://spades-tools.predictiveecology.org/): tools for building modules.
- [`SpaDES.project`](https://spades-project.predictiveecology.org/): project setup and workflows.
- [`reproducible`](https://reproducible.predictiveecology.org/): caching and data preparation.
- [`Require`](https://require.predictiveecology.org/): package installation for reproducible workflows.
- [`SpaDES.shiny`](https://spades-shiny.predictiveecology.org/): building `shiny` apps for SpaDES simulations.

**Domain-specific packages**

- [`LandR`](https://LandR.predictiveecology.org/): forest landscape vegetation dynamics ([LandR manual](https://landr-manual.predictiveecology.org/)).
- [`LandWebUtils`](https://predictiveecology.github.io/LandWebUtils/): utilities for LandWeb analyses.
- [`fireSenseUtils`](https://github.com/PredictiveEcology/fireSenseUtils): climate-sensitive wildfire modelling with the fireSense modules ([fireSense manual](https://predictiveecology.github.io/fireSenseManual/)).
- [`scfmutils`](https://predictiveecology.github.io/scfmutils/): the scfm wildfire model.
- [`CBMutils`](https://github.com/PredictiveEcology/CBMutils): forest carbon modelling based on CBM-CFS3 ([spadesCBM manual](https://predictiveecology.github.io/spadesCBM/)).
- [`libcbmr`](https://github.com/PredictiveEcology/libcbmr): R interface to the CBM-CFS3 carbon budget model library.
- [`mpbutils`](https://github.com/PredictiveEcology/mpbutils): mountain pine beetle modelling.
- [`NetLogoR`](https://NetLogoR.predictiveecology.org/): the NetLogo dictionary in pure R, for agent-based models.

## Getting help

Start with the [training manual](https://predictiveecology.org/training/_book/), including its [troubleshooting chapter](https://predictiveecology.org/training/_book/TroubleshootingPackageInstallation.html).
For bugs and questions, open an issue on the package concerned (links above), with a short [reproducible example](https://stackoverflow.com/q/5963269/1380598).
The `SpaDES` metapackage only loads the other packages, so issues rarely belong here.

-----

Copyright (C) 2026 His Majesty the King in Right of Canada, as represented by the Minister of Natural Resources Canada.
