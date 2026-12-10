# Regenerate every code-based table and figure of Pelz, Pachauri & Rao (2021),
# Environmental Research Letters 16, 084048.
# Usage, from the repository root:  Rscript run_all.R
# Reads: Data/raw/ (Step 0 downloads 56 files, about 410 MB, on the first run).
# Writes: Data/processed/*.csv, Manuscript/Figures/*.png, Manuscript/Tables/*.tex (see README.md).
# Runtime about 1 minute after the download and, once, a source build of fixest
# 0.8.4 for the as-published Tables 5 and 6.

if (!nzchar(Sys.getenv("RENV_PROJECT"))) {
  stop("renv is not active: run from the repository root so .Rprofile loads renv, ",
       "after renv::restore() (see README.md).")
}
cat("R:", R.version.string, "\n")

steps <- c(
  "Code/00_download_inputs.R",      # Data/raw/<country>/ from Dataverse
  "Code/01_build_household_data.R", # Data/processed/allcountries*.csv
  "Code/02_make_figures_tables.R"   # Figs. 1, 2, A1 to A6; Tables 2 to 4
)
for (s in steps) {
  t0 <- Sys.time()
  cat("\n== ", s, "\n", sep = "")
  source(here::here(s), echo = FALSE)
  cat("elapsed:", format(Sys.time() - t0), "\n")
}

# Step 3: Tables 5 and 6 in both versions, each in its own R process, because
# the as-published version loads fixest 0.8.4.
rscript <- file.path(R.home("bin"), "Rscript")
for (v in c("updated", "as_published")) {
  cat("\n== Code/03_make_tables_5_6.R", v, "\n")
  status <- system2(rscript, c(shQuote(here::here("Code", "03_make_tables_5_6.R")), v))
  if (status != 0) stop("Code/03_make_tables_5_6.R ", v, " failed (exit ", status, ")")
}
