# Step 0: download the raw World Bank MTF survey files that the analysis reads from the
# Harvard Dataverse deposit doi:10.7910/DVN/DP2V5I (CC0 1.0 deposit of World Bank data
# published under CC BY 4.0) and check their md5 sums; files already present with the
# right md5 are skipped.
# Reads: Data/raw/download_manifest.csv (path, Dataverse file id, md5).
# Writes: Data/raw/<country>/*.dta (56 files, about 410 MB, not in git).
# Raw files with identifiers are not downloaded: the analysis reads their de-identified
# copies, which are shipped in Data/raw/<country>/.

files <- utils::read.csv(here::here("Data", "raw", "download_manifest.csv"),
                         stringsAsFactors = FALSE, colClasses = "character")
options(timeout = max(900, getOption("timeout")))

for (i in seq_len(nrow(files))) {
  dest <- here::here(files$path[i])
  if (file.exists(dest) && unname(tools::md5sum(dest)) == files$md5[i]) next
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  # Dataverse ingests .dta as .tab; format=original returns the deposited .dta
  url <- sprintf("https://dataverse.harvard.edu/api/access/datafile/%s%s", files$dataverse_id[i],
                 if (files$original_format[i] == "TRUE") "?format=original" else "")
  message("downloading: ", files$path[i])
  utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  got <- unname(tools::md5sum(dest))
  if (got != files$md5[i]) {
    stop(sprintf("md5 mismatch for %s: got %s, expected %s", files$path[i], got, files$md5[i]))
  }
}
message("data: ", nrow(files), " raw files present with the deposited md5")
