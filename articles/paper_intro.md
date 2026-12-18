# Academic Resources

## Introduction

The primary goal of `transittraj` is to reconstruct transit vehicle
*trajectories* from AVL data. A trajectory is a function which describes
the one-dimensional position (i.e., the distance from a trip’s
beginning) of a transit vehicle over time. Vehicle trajectories are
incredibly powerful and versatile tools, and are widely used by traffic
engineers and operations researchers in planning and system performance
studies.

Transit professionals, however, rarely have the opportunity to see
detailed trajectories of their vehicles, and instead typically only
receive finalized metrics – such as dwell times and segment-level travel
times – from analytics platforms. If a practitioner wanted to apply
trajectory fitting tools from parallel fields, they would likely
encounter challenges: transit data adheres to unique formatting
standards; very few open-source tools exist for handling transit vehicle
location data; and, most importantly, common GPS processing techniques
can oversmooth transit trajectories because AVL pings occur with the
same frequency (15-30 seconds) as stop dwells, signal delays, and other
stop-and-go cycles.

`transittraj` fills this gap by proposing a workflow with two main
steps. The first is data cleaning, where we focus on correcting noise
and errors in point observations. Second, we use cleaned position and
speed measurements to fit an interpolating curve representing the
vehicle’s trajectory. This curve has four important attributes:

- *Continuous*: There should be no gaps in the trajectory for each trip.

- *Monotonic*: The vehicle’s position should strictly increase.

- *Invertible*: The trajectory should provide position as a function of
  time, or time as a function of position.

- *Differentiable*: At any point on the curve, we should be able to
  interpolate for the speed of the vehicle.

`transittraj` aims to make these workflows as smooth and accessible as
possible. We begin with data that adheres to industry standard data
formats, including [GTFS](https://gtfs.org/) and
[TIDES](https://tides-transit.org/main/), and functions are flexible but
avoid techniques which require complex tuning. Finally, we provide tools
to visualize and apply fit trajectory curves.

## Navigating these Vignettes

These vignettes provide code to support the `transittraj` paper
([O’Brien and Lehe, 2026](https://arxiv.org/abs/2608.31078)), including
all data cleaning, analysis, and visualization code. Unfortunately, we
do not have permission to share the underlying data, though we encourage
the reader to replicate our analyses with their own data. The vignettes
presented here are not intended as stand-alone articles; for a
beginner-friendly introduction to `transittraj` with open sample data,
check out our tutorial vignettes
([`vignette("transittraj-crash-course")`](https://obrien-ben.github.io/transittraj/articles/transittraj-crash-course.md)).

We’ve split the code used in the paper into three vignettes:

1.  [The AVL Cleaning
    Workflow](https://utel-uiuc.github.io/transittraj/articles/paper_cleaning.html).
    This vignette includes the code for the visualizations presented in
    Section 3 (Package Architecture and Workflow), the cleaning results
    presented in Section 4 (Case Study), and the detailed benchmarking
    results presented in Appendix B.

2.  [Estimating Signal Performance Measures Using Reconstructed
    Trajectories](https://utel-uiuc.github.io/transittraj/articles/paper_tspms.html).
    This vignette includes all code used to estimate and visualize the
    traffic signal performance measures presented in Section 4 (Case
    Study), as well as conduct the sensitivity analyses for our tuning
    parameters in Appendix C.

3.  [Evaluating Data
    Quality](https://utel-uiuc.github.io/transittraj/articles/paper_evaluation.html).
    This vignette includes all code used to the quality of AVL data and
    trajectories before and after the cleaning workflow, as discussed in
    Section 5 (Data Quality Evaluation).

4.  [Comparison of Monotonic Enforcement
    Methods](https://utel-uiuc.github.io/transittraj/articles/paper_data_quality.html)
    This vignette includes all code used to compare the data quality of
    forward-stepping and bidirectional monotonic enforcement algorithms,
    presented in Appendix A.

Thorough discussions of the results are presented in our paper. In
addition to the knit vignettes, the raw `Rmarkdown` files are available
at our [supplementary GitHub
repository](https://github.com/UTEL-UIUC/transittraj_paper-supp). These
include all raw code chunks, including those hidden in the knit
vignettes.
