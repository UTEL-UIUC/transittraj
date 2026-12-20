# Crash Course on Transit Trajectories

## Introduction

This vignette provides a brief introduction to `transittraj`’s workflow.
We’ll use a dataset from the LA Metro which ships with the package when
installed from CRAN.

If you haven’t already, you can install `transittraj` by running the
following line in your console:

``` r

install.packages("transittraj")
```

Now we’ll load some of the packages we’ll be using:

``` r

library(transittraj)
library(tidytransit)
library(dplyr)
library(tidyr)
library(ggplot2)
```

## Input Data

*Main article*:
[`vignette("articles/input-data-la")`](https://obrien-ben.github.io/transittraj/articles/input-data-la.md)

`transittraj` requires two sources of input data: 1) AVL, and 2) route
alignment.

### AVL Data

Beginning with AVL, the data should take the form of a TIDES
`vehicle_locations.csv` table. Our table is stored as `lacmta_avl`,
which includes a handful of trips on the E and A light rail lines.
`transittraj` is designed to work with an arbitrary number of trips
following one route and one direction; for this example, we’ll filter
the dataset to just the westbound Line E:

``` r

lineE_avl <- lacmta_avl %>%
  filter(route_id == "804" &
           direction_id == 0)
```

### Route Alignment

Second, we’ll need the route alignment, representing the path the
vehicle is supposed to take. This should come in the form of a GTFS
shape. We’ve included LA Metro’s rail GTFS as `lacmta_gtfs`. Below we
pull the shape we need for the westbound Line E:

``` r

lineE_shape <- get_shape_geometry(gtfs = lacmta_gtfs,
                                  shape = "804EB_RC_221121",
                                  project_crs = 32611)
```

## Data Cleaning

*Main article*:
[`vignette("articles/avl-data-workflow-la")`](https://obrien-ben.github.io/transittraj/articles/avl-data-workflow-la.md)

Now that we have our input data, we’ll move onto `transittraj`’s
functionality. The package has seven total cleaning steps, each designed
to handle a different type of blunder or noise commonly found in bus and
rail AVL datasets:

``` r

# -- Steps 1 & 2: Buffer and Project --
lineE_distances <- get_linear_distances(
  avl_df = lineE_avl,
  shape_geometry = lineE_shape,
  project_crs = 32611,
  clip_buffer = 50 # meters
)

# -- Step 3: Cleaning Overlapping Subtrips --
lineE_cleaned_subtrips <- clean_overlapping_subtrips(
  distance_df = lineE_distances,
  check_operator = FALSE,
  remove_single_observations = TRUE,
  remove_non_overlapping = TRUE
)

# -- Step 4: Cleaning Outlying Jumps --
lineE_no_jumps <- clean_jumps(
  distance_df = lineE_cleaned_subtrips,
  max_median_deviation = 80, # meters
  min_median_deviation = -80, # meters
  t_cutoff = Inf
)

# -- Step 5: Trim Deadheading Tails --
lineE_trimmed <- trim_trips(
  distance_df = lineE_no_jumps,
  trim_type = "both"
)

# -- Step 6: Clean Insufficient Trips --
lineE_cleaned_imcompletes <- clean_incomplete_trips(
  distance_df = lineE_trimmed,
  min_trip_distance = 1000, # meters
  min_trip_duration = 120, # seconds
  max_distance_gap = 1000 # meters
)

# -- Step 7: Monotonic Enforcement --
lineE_mono <- make_monotonic(
  distance_df = lineE_cleaned_imcompletes,
  correct_speed = TRUE,
  add_distance_error = 0.001,
  direction = "bidirectional"
)
```

We now have a cleaned AVL dataset. This process only resolved blunders
and noise, however; we still don’t have a complete trajectory. We can
fit our final trajectory as follows:

``` r

lineE_traj <- get_trajectory_fun(
  distance_df = lineE_mono
)
```

## Using Trajectories

*Main article*:
[`vignette("articles/intro-trajectories-la")`](https://obrien-ben.github.io/transittraj/articles/intro-trajectories-la.md)

We can look inside our trajectory object using `R`’s standard
[`summary()`](https://rdrr.io/r/base/summary.html) function:

``` r

summary(lineE_traj)
#> ------
#> AVL Group Trajectory Object
#> ------
#> Number of trips: 10
#> Total distance range: 0.6261599 to 35292.87
#> Total time range: 1779886240 to 1779898116
#> ------
#> Trajectory function present: TRUE
#>    --> Trajectory interpolation method: monoH.FC
#>    --> Maximum derivative: 3
#>    --> Fit with speeds: TRUE
#> Inverse function present: TRUE
#>    --> Inverse function tolerance: 0.01
#> ------
```

There are two main things we can do with this: 1) visualization, via
[`plot()`](https://rdrr.io/r/graphics/plot.default.html), and 2)
interpolation, via [`predict()`](https://rdrr.io/r/stats/predict.html).

### Visualization

There are a few different ways we can visualize our trajectories. The
quickest and easiest is using `R`’s generic
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) function:

``` r

plot(lineE_traj)
```

![](transittraj-crash-course_files/figure-html/unnamed-chunk-8-1.png)

This doesn’t allow us much customization, however. For more detailed
trajectory plots, we can use
[`plot_trajectory()`](https://obrien-ben.github.io/transittraj/reference/plot_trajectory.md).
Below we plot the trajectories through the Expo/USC stop south of
downtown. We “center” the trajectories so they all enter the screen at
the same time, allowing us to compare travel times through the stop.
Finally, by adding the name of a color palette to `traj_color`, we can
color the trajectories according to their speed:

``` r

expo_dist <- 20156.7
plot_trajectory(
  # Data setup
  trajectory = lineE_traj,
  distance_lims = c(expo_dist - 300,
                    expo_dist + 300),
  timestep = 1,
  # Format trajectory
  traj_color = "viridis",
  traj_alpha = 0.7,
  traj_width = 1,
  center_trajectories = TRUE,
  # Add features
  feature_distances = data.frame(name = "Expo / USC",
                                 distance = expo_dist),
  feature_type = "longdash",
  feature_color = "grey45",
  feature_width = 0.8,
  feature_alpha = 0.8,
  # Label features
  label_field = "name",
  label_pos = "right",
  label_alpha = 0.9
)
```

![](transittraj-crash-course_files/figure-html/unnamed-chunk-9-1.png)

To compare these reconstructed trajectories to our original AVL data,
below we focus one just one of these trips and add the (uncleaned) AVL
pings on top.
[`plot_trajectory()`](https://obrien-ben.github.io/transittraj/reference/plot_trajectory.md)
returns a normal `ggplot` object, so you can add additional layers as
desired:

``` r

# Choose example trip
plot_trip <- "63383991"
trip_df <- lineE_distances %>%
  filter(trip_id_performed %in% plot_trip & 
          distance >= expo_dist - 300 &
          distance <= expo_dist + 300)

# Plot
plot_trajectory(
  # Data setup
  trajectory = lineE_traj,
  distance_lims = c(expo_dist - 300,
                    expo_dist + 300),
  timestep = 1,
  plot_trips = plot_trip,
  # Format trajectory
  traj_color = "#2f6ff8",
  traj_alpha = 0.8,
  traj_width = 1.2,
  # Add features
  feature_distances = data.frame(name = "Expo / USC",
                                 distance = expo_dist),
  feature_type = "longdash",
  feature_color = "grey45",
  feature_width = 0.8,
  feature_alpha = 0.8,
  # Label features
  label_field = "name",
  label_pos = "right",
  label_alpha = 0.9
) +
  # Add AVL points
  geom_point(data = trip_df,
             aes(x = event_timestamp, y = distance),
             color = "navy", size = 3) +
  # Add labels for speed measurements
  geom_label(data = trip_df,
             aes(x = event_timestamp, y = distance - 30,
                 label = paste(sprintf(speed, fmt = "%.1f"), " m/s", sep = "")),
             color = "navy", size = 3.3, fill = "white", alpha = 0.8)
```

![](transittraj-crash-course_files/figure-html/unnamed-chunk-10-1.png)

We can see here how `transittraj` used both distance and speed
observations to draw a spline which captures entire stop-and-go cycles
from relatively sparse AVL data.

### Interpolation

Interpolation finds new points along each trajectory, starting from
either: 1) a distance (position along the route) of interest; 2) a
timepoint of interest; or 3) distance bounds with a timestep. All
implemented via [`predict()`](https://rdrr.io/r/stats/predict.html),
these interpolation methods are the primary mechanisms through which you
can formulate custom microscopic performance metrics.

To show one example, below we find new points along each trip’s
trajectory through Expo/USC Station (via `distance_lims`) in half-second
timesteps (via `timestep`). Using `deriv = c(0, 1)`, we estimate both
position and speed at each new timepoint:

``` r

# Set analysis timestep
expo_tstep <- 0.5

# Interpoalte along all trips' trajectories
lineE_expo <- predict(
  object = lineE_traj,
  distance_lims = c(expo_dist - 150,
                    expo_dist + 150),
  timestep = expo_tstep,
  deriv = c(0, 1)
)

head(lineE_expo)
#> # A tibble: 6 × 4
#>   trip_id_performed event_timestamp deriv  interp
#>   <chr>                       <dbl> <dbl>   <dbl>
#> 1 63383915              1779889265.     0 20007. 
#> 2 63383915              1779889265.     1    15.6
#> 3 63383915              1779889266.     0 20014. 
#> 4 63383915              1779889266.     1    15.5
#> 5 63383915              1779889266.     0 20022. 
#> 6 63383915              1779889266.     1    15.3
```

Here, each timepoint of each trip has two rows: one for distance
(`deriv = 0`), and one for speed (`deriv = 1`). This can be easier to
work with if we pivot the dataframe to one row/two columns for each
timepoint:

``` r

lineE_expo_piv <- lineE_expo %>%
  pivot_wider(id_cols = c("trip_id_performed", "event_timestamp"),
              names_from = "deriv", names_glue = "interp_{.name}",
              values_from = "interp") %>%
  rename(distance = interp_0,
         speed = interp_1)

head(lineE_expo_piv)
#> # A tibble: 6 × 4
#>   trip_id_performed event_timestamp distance speed
#>   <chr>                       <dbl>    <dbl> <dbl>
#> 1 63383915              1779889265.   20007.  15.6
#> 2 63383915              1779889266.   20014.  15.5
#> 3 63383915              1779889266.   20022.  15.3
#> 4 63383915              1779889267.   20030.  15.1
#> 5 63383915              1779889267.   20037.  14.9
#> 6 63383915              1779889268.   20045.  14.7
```

With our data in this format, there’s a lot we can do. To show one
example, below we estimate the time each trip is stationary at the
station. We define a stopping threshold (3 mph), then count the number
of points along the trajectory below this:

``` r

stop_cutoff <- 1.34 # m/s ~ 3 mph
expo_stops <- lineE_expo_piv %>%
  # Find points stopped
  mutate(is_stopped = speed < stop_cutoff,
         is_stopped = as.numeric(is_stopped)) %>%
  # Find total number of points each trip is stopped
  group_by(trip_id_performed) %>%
  summarize(n_stopped = sum(is_stopped)) %>%
  ungroup() %>%
  # Find time equivalent of number stopped
  mutate(t_stopped = n_stopped * expo_tstep) %>%
  select(trip_id_performed, t_stopped)

print(expo_stops)
#> # A tibble: 9 × 2
#>   trip_id_performed t_stopped
#>   <chr>                 <dbl>
#> 1 63383915               15  
#> 2 63383917               10.5
#> 3 63383991               14.5
#> 4 63384002                5.5
#> 5 63384022               17  
#> 6 63384063               32.5
#> 7 63384094               18.5
#> 8 63384135               27  
#> 9 63384143               16.5
```

It’s worth noting that the polling interval on the original AVL data is
only 20 seconds; these dwells would be difficult to estimate with this
precision without the cleaning and interpolation we performed.
