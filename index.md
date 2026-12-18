# transittraj

An R package for reconstructing and visualizing transit vehicle
trajectories.

## Introduction

Today’s transit vehicles generate a large amount of automatic vehicle
location (AVL) data. This data is vital in planning and performance
studies, but turning sparse and noisy GPS pings into meaningful
performance metrics is difficult. `transittraj` fills this gap,
integrating with existing open data standards, including GTFS and TIDES,
to provide tools for cleaning AVL data and fitting continuous,
monotonic, invertible, and differentiable trajectory curves. By doing
so, `transittraj` provides versatile and powerful tools to analyze
transit system performance and support decision-making.

![\`transittraj\` turns noisy GPS data (left) into a trajectory (right)
meeting the four requirements discussed
below](reference/figures/README-example2.png)

`transittraj` turns noisy GPS data (left) into a trajectory (right)
meeting the four requirements discussed below

## Package Overview

`transittraj` begins with two sources of input data following open
standards: AVL, following [TIDES](https://tides-transit.org/main/); and
the route alignment, following [GTFS](https://gtfs.org/) shapes. The
package then cleans the AVL and fits a continuous, monotonic,
invertible, and differentiable spline representing each vehicle’s
trajectory. Once fit, the trajectories can be used for interpolation
(finding new points along the vehicle’s path, via
[`predict()`](https://rdrr.io/r/stats/predict.html)) or visualization
(via [`plot()`](https://rdrr.io/r/graphics/plot.default.html)).

![Overview of \`transittraj\`
workflow](reference/figures/README-arch.png)

Overview of `transittraj` workflow

## Getting Started

You can install `transittraj` from CRAN with:

``` r

install.packages("transittraj")
```

Check out the following vignettes to learn more about how to use
`transittraj`:

- [Understanding Data
  Inputs](https://utel-uiuc.github.io/transittraj/articles/input-data-la.html)

- [The AVL Cleaning
  Workflow](https://utel-uiuc.github.io/transittraj/articles/avl-data-workflow-la.html)
  (available offline at
  [`vignette("avl-data-workflow")`](https://obrien-ben.github.io/transittraj/articles/avl-data-workflow.md))

- [Using
  Trajectories](https://utel-uiuc.github.io/transittraj/articles/intro-trajectories-la.html)
  (available offline at
  [`vignette("intro-trajectories")`](https://obrien-ben.github.io/transittraj/articles/intro-trajectories.md))

- [Application: Signal Delays in
  Indianapolis](https://utel-uiuc.github.io/transittraj/articles/indygo-signals.html)

For resources related to our academic paper and conference
presentations, check out our [paper-related
vignettes](https://utel-uiuc.github.io/transittraj/articles/paper_intro.html).
Check out the latest updates at our
[changelog](https://utel-uiuc.github.io/transittraj/news/index.html).

## Citation

`transittraj` is free and open source, but if you find the package
helpful, we’d appreciate a citation:

``` r

citation("transittraj")
#> To cite package 'transittraj' in publications use:
#> 
#>   O'Brien B, Lehe L (2026). "A Tool for Reconstructing Transit Vehicle
#>   Trajectories: A Case Study at IndyGo." _arXiv preprint_.
#>   doi:10.48550/arXiv.2608.31078
#>   <https://doi.org/10.48550/arXiv.2608.31078>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Article{,
#>     title = {A Tool for Reconstructing Transit Vehicle Trajectories: A Case Study at IndyGo},
#>     author = {Benjamin O'Brien and Lewis Lehe},
#>     year = {2026},
#>     doi = {10.48550/arXiv.2608.31078},
#>     journal = {arXiv preprint},
#>   }
```
