
<!-- README.md is generated from README.Rmd. Please edit that file -->

# catchment <img src='man/figures/logo.png' align="right" height="139" />

<!-- badges: start -->

<!-- badges: end -->

The goal of catchment is to estimate health facility catchment
populations using Bayesian gravity models. The primary purpose of these
population estimates is to calculate catchment-level incidence rates
using routine reporting data from health information systems.

The model is fit with [TMB](https://github.com/kaskr/adcomp) and
provides:

- a **learned distance-decay** parameter (exponential or power family),
  estimated from the data rather than fixed a priori;
- **uncertainty** on catchment populations, propagated through the
  random effects via `TMB::sdreport()`;
- optional **negative-binomial** likelihood for overdispersed counts;
- **validation tooling** — posterior-predictive checks (`pp_check()`)
  and leave-one-facility-out cross-validation (`loo_facility_cv()`);
- **plot methods** for dominant catchments and per-facility
  access-probability surfaces.

See the *getting-started* and *prior-predictive* vignettes for full
walkthroughs.

## Installation

The model describes spatial variation in demand with a Matérn field on a
triangulated mesh, using the SPDE approach developed by the
[R-INLA](https://www.r-inla.org/home) group ([Lindgren et al.
2011](https://doi.org/10.1111/j.1467-9868.2011.00777.x)). The mesh and
its matrices come from
[fmesher](https://inlabru-org.github.io/fmesher/), and the model is
fitted with [Template Model Builder
(TMB)](https://github.com/kaskr/adcomp). Both are on CRAN and are
installed automatically, so INLA itself is not needed. The package
contains C++ code, so you will need a compiler
([Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows,
Xcode Command Line Tools on macOS).

The catchment package is not on CRAN (yet!). You can install the
development version of catchment from [GitHub](https://github.com/)
with:

``` r
# install.packages("devtools")
devtools::install_github("PATH-Global-Health/catchment")
```

## Example

``` r
# Load libraries
library(terra)
library(sf)
library(catchment)

# 1. Pre-processing --------------------------------------
## Load example data
data("example_shp")   # an sf polygon
data("example_locs")  # a data frame of facility locations
pop <- example_pop()  # a terra SpatRaster

## Get friction surface with the traveltime package
## (https://github.com/idem-lab/traveltime)
fric <- traveltime::get_friction_surface(surface = "walk2020", extent = pop) |>
  terra::mask(terra::vect(example_shp))
fric <- terra::resample(fric, pop, method = "average")

## Create output folder
f <- tempfile()
fs::dir_create(fs::path(f, "tt"))

# 2. Travel time surfaces --------------------------------
## Create individual travel time rasters
create_travel_surface(friction_surface = fric, extent_file = pop,
  points = example_locs, id_col = "label", x_col = "x", y_col = "y",
  output_dir = fs::path(f, "tt"), individual_surfaces = TRUE)

## Organize travel time matrix
tmat <- travel_mat_from_folder(dir = fs::path(f, "tt"), reference = pop)

# 3. Fit catchment model ---------------------------------
## Organize input data. Passing the raw travel-time matrix lets the model
## learn the distance-decay parameter (sparsity controls live here).
catch_dat <- prepare_data(prob_mat_init = tmat, pop_raster = pop,
  location_data = example_locs, minimum_time = 10, force_threshold = 300,
  n_fac_limit = 10, mesh.args = list(cutoff = 0.1, max.edge = c(0.1, 4)))

## Fit catchment model (Poisson + learned exponential decay by default)
mod <- catchment_model(catch_dat)
mod                          # family, decay, convergence, pdHess
mod$decay_param              # estimated decay (tau in minutes)

# 4. Post-processing -------------------------------------
## Estimated catchment populations, with uncertainty
catchment_populations(mod)
catchment_populations(mod, uncertainty = TRUE)   # SEs + 95% CIs

# 5. Validation & visualization --------------------------
pp_check(mod)                # posterior-predictive coverage + dispersion
loo_facility_cv(mod)         # leave-one-facility-out CV
plot(mod)                    # dominant-catchment map
plot_prob_surface(mod, id_label = example_locs$label[1])
```
