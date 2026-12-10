# Packages and helper functions, sourced by Steps 1 to 3 (lines 1-28 of the
# 2021 script af_descriptive.R): naconvert(), natozero() and the weighted ECDF stat.
# Reads: Code/helper_stat_ecdf_weighted.R. Writes nothing.

# Load Necessary Packages ------------------------------------------------------

#install.packages("pacman")
library(pacman)

# tidyverse
p_load(dplyr, tidyr, purrr, ggplot2, ggrepel, patchwork, stringr, readr, forcats,
       ggalluvial, ggridges)

# misc
p_load(here, foreign, readstata13, srvyr, WDI, jrvFinance, modelsummary, gt,
       fixest, margins, sandwich, estimatr, magick, sjPlot)

# custom function, used to create "NA" data entries using the ESMAP 888 code or -ve values
naconvert <- function(x) {
  return(ifelse(x < 0 | x == 888 | x == "888", NA, x))
}

# custom function, used to convert "NA" data entries to zero, for conditional questions
natozero <- function(x) {
  return(ifelse(is.na(x), 0, x))
}

# custom function for weighted ecdf plots
source(here("Code", "helper_stat_ecdf_weighted.R"))

options(scipen = 999)

