# Step 3: Tables 5 and 6 in two versions, each run in its own R process by run_all.R.
#
#   Rscript Code/03_make_tables_5_6.R as_published   fixest 0.8.4, one multi-outcome feols() per
#       table, as in the 2021 script. fixest < 0.10.2 mis-estimates multiple outcomes with weights
#       and outcome-specific NAs (fixest #263); this reproduces the published tables.
#   Rscript Code/03_make_tables_5_6.R updated        current fixest (renv.lock), one feols() per outcome.
#
# Reads: Data/processed/allcountries_cleaned.csv. The sample definitions are Step 2's own lines
# (read data, recode dimensions, build lpm_df_elec / lpm_df_cook), evaluated unchanged.
# Writes: Manuscript/Tables/table5_lpm_electricity_<version>.tex, table6_lpm_cooking_<version>.tex.
# Paper: Tables 5 and 6.
args <- commandArgs(trailingOnly = TRUE)
version <- match.arg(args[1], c("as_published", "updated"))
if (version == "as_published") {
  # fixest 0.8.4 lives in a side library outside renv.lock (it would replace the current
  # fixest used everywhere else). Built once from the CRAN source archive.
  xlib <- here::here("renv", "extra", "fixest-0.8.4")
  if (!file.exists(file.path(xlib, "fixest", "DESCRIPTION"))) {
    # fixest 0.8.4 uses R's removed DOUBLE_EPS macro: build with -DDOUBLE_EPS=DBL_EPSILON
    # (renv/build/Makevars.fixest084). R CMD INSTALL -l keeps it out of the renv library.
    dir.create(xlib, recursive = TRUE, showWarnings = FALSE)
    tgz <- tempfile(fileext = ".tar.gz")
    utils::download.file(
      "https://cran.r-project.org/src/contrib/Archive/fixest/fixest_0.8.4.tar.gz", tgz, mode = "wb")
    Sys.setenv(R_MAKEVARS_USER = here::here("renv", "build", "Makevars.fixest084"))
    st <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l", shQuote(xlib), shQuote(tgz)))
    if (st != 0) stop("building fixest 0.8.4 failed")
  }
  .libPaths(c(xlib, .libPaths()))
}
suppressMessages(library(fixest))
cat("fixest", as.character(packageVersion("fixest")), "\n")
if (version == "as_published") stopifnot(packageVersion("fixest") == "0.8.4")

src <- readLines(here::here("Code", "02_make_figures_tables.R"), warn = FALSE)
stopifnot(length(src) == 897, startsWith(src[13], "# DESCRIPTIVE ANALYSIS"))
run <- function(a, b) eval(parse(text = src[a:b]), envir = globalenv())
source(here::here("Code", "setup_packages_and_helpers.R"))
run(15, 20)  # read the cleaned data
run(68, 104)  # electricity dimension recodes (allcountry_elec_nataf)
run(178, 214)  # cooking dimension recodes (allcountry_cook_nataf)
run(577, 587)  # regression samples (lpm_df_elec, lpm_df_cook)

rhs <- "expgrp_quint | Country^rural^admin2"
fit <- function(ys, d) {
  if (version == "as_published") {
    feols(as.formula(paste0("c(", paste(ys, collapse = ", "), ") ~ ", rhs)),
          data = d, weights = ~weight, cluster = ~PSU)
  } else {
    lapply(ys, function(y) feols(as.formula(paste(y, "~", rhs)), data = d, weights = ~weight, cluster = ~PSU))
  }
}
a <- fit(c("srv_af", "availability_af", "elec_affordability_af"), lpm_df_elec)
b <- fit(c("primarystoveclean_af", "cleanfuelmths_af", "cook_affordability_af"), lpm_df_cook)

dict <- c(rural = "Rural", admin2 = "AdminLevel2",
          expgrp_quint2 = "ExpenditureQuintile2", expgrp_quint3 = "ExpenditureQuintile3",
          expgrp_quint4 = "ExpenditureQuintile4", expgrp_quint5 = "ExpenditureQuintile5",
          srv_af = "Decent Services", availability_af = "Decent Availability",
          elec_affordability_af = "Decent Affordability", primarystoveclean_af = "Decent Time-use",
          cleanfuelmths_af = "Decent Availability", cook_affordability_af = "Decent Affordability")
out <- function(m, name) {
  f <- here::here("Manuscript", "Tables", sprintf("%s_%s.tex", name, version))
  unlink(f)  # newer etable() appends to an existing file
  etable(m, digits = 3, tex = TRUE, dict = dict, file = f)
  print(etable(m, digits = 3, dict = dict))
}
out(a, "table5_lpm_electricity"); out(b, "table6_lpm_cooking")
