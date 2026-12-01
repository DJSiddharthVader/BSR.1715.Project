# where data and stuff is
source(here('scripts', 'paths.R'))
# usefull constants for formatting/options
source(here('scripts', 'constants.R'))
# load raw data + clean up patient outcomes + featurize medical histories across patients
source(here('scripts', 'utils.R'))
# for building models
source(here('scripts', 'utils.modelling.R'))
# for making figures
source(here('scripts', 'utils.plotting.R'))
# for parallelizing stuff in notebooks
library(furrr)
plan(multisession, workers=availableCores())
