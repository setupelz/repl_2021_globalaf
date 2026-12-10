# Check: rebuild the shipped de-identified survey files from the deposited originals.
# Not run by run_all.R; the originals hold identifiers and are not in this repository.
# Usage, from the repository root:
#   Rscript Code/checks/rebuild_deidentified_files.R <folder>
# Reads: <folder>/<country>/<file>, the deposited originals from doi:10.7910/DVN/DP2V5I, and
#        <folder>/kenya/raw-data_new.zip (World Bank January 2021 release).
# Writes: Data/raw/<country>/<file> for the ten files below; prints, per file, the removed
#         fields and any kept column whose values change, and the md5 sums.
#   Niger (6 files): household-head name (Q9), household-member names (A2, roster), phone-number field
#                    (phonenumber), GPS position (latitude, longitude, altitude), and the coded survey-team
#                    head and agent fields (chefeq, Agentenq), whose value labels may hold interviewer names.
#   Kenya: core survey file replaced by the World Bank's January 2021 release of the same file, already in
#          the deposit inside kenya/raw-data_new.zip; it has no gps_* fields.
#   Myanmar: supervisor and enumerator ID/name strings (ID3_01, ID3_02) in the main file.
#   Cambodia: interviewer comment fields (INTCOMMENTS, INTCOMMENTS_ENG) in the main file.
#   STP: interviewer comment field (observations) in the main file.
suppressMessages(library(readstata13))
orig <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(orig), dir.exists(orig))
out_dir <- here::here("Data", "raw")
plan <- list(
  list(dir = "niger", vars = c("Q9", "A2", "phonenumber", "latitude", "longitude", "altitude", "chefeq", "Agentenq"),
       files = c("MTF_HH_main.dta", "MTF_Lighting.dta", "MTF_HH_Roaster.dta", "MTF_Solar_products.dta",
                 "MTF_Fuels.dta", "MTF_Cooking_Solution.dta")),
  list(dir = "myanmar", vars = c("ID3_01", "ID3_02"), files = "Myanmar_01_main.dta"),
  list(dir = "cambodia", vars = c("INTCOMMENTS", "INTCOMMENTS_ENG"), files = "Main Dataset.dta"),
  list(dir = "saotomeandprincipe", vars = "observations", files = "stp_main.dta"))
log <- character()
for (p in plan) {
  dir.create(file.path(out_dir, p$dir), recursive = TRUE, showWarnings = FALSE)
  for (f in p$files) {
    d <- read.dta13(file.path(orig, p$dir, f), convert.factors = FALSE)
    gone <- intersect(p$vars, names(d)); keep <- setdiff(names(d), gone)
    d2 <- d[, keep]
    for (a in c("var.labels", "val.labels")) {
      v <- attr(d, a); if (!is.null(v) && length(v) == ncol(d)) attr(d2, a) <- v[match(keep, names(d))]
    }
    lt <- attr(d, "label.table"); used <- unique(attr(d2, "val.labels")); used <- used[nzchar(used)]
    attr(d2, "label.table") <- lt[names(lt) %in% used]
    for (a in c("datalabel", "time.stamp", "expansion.fields", "byteorder", "orig.dim", "data.label"))
      if (!is.null(attr(d, a))) attr(d2, a) <- attr(d, a)
    out <- file.path(out_dir, p$dir, f)
    save.dta13(d2, out, version = 118, compress = TRUE)
    back <- read.dta13(out, convert.factors = FALSE)
    diffcols <- keep[!vapply(keep, function(v) isTRUE(all.equal(d[[v]], back[[v]], check.attributes = FALSE)), logical(1))]
    line <- sprintf("%s/%s: removed %s; kept %d of %d columns; kept columns with any value change after write: %s",
                    p$dir, f, paste(gone, collapse = ", "), length(keep), ncol(d),
                    if (length(diffcols)) paste(diffcols, collapse = ", ") else "none")
    cat(line, "\n"); log <- c(log, line)
  }
}
dir.create(file.path(out_dir, "kenya"), recursive = TRUE, showWarnings = FALSE)
unzip(file.path(orig, "kenya", "raw-data_new.zip"), files = "RAW DATA/MTF_HH_Core_Survey_Final_Data_trimmed-2.dta",
      exdir = file.path(out_dir, "kenya"), junkpaths = TRUE, overwrite = TRUE)
k <- names(read.dta13(file.path(out_dir, "kenya", "MTF_HH_Core_Survey_Final_Data_trimmed-2.dta"), select.rows = 1))
stopifnot(!any(grepl("gps", k, ignore.case = TRUE)))
line <- sprintf("kenya/MTF_HH_Core_Survey_Final_Data_trimmed-2.dta: World Bank January 2021 release, %d columns, no gps_* fields", length(k))
cat(line, "\n")
shipped <- c(file.path(out_dir, rep(sapply(plan, `[[`, "dir"), sapply(plan, function(p) length(p$files))),
                       unlist(lapply(plan, `[[`, "files"))),
             file.path(out_dir, "kenya", "MTF_HH_Core_Survey_Final_Data_trimmed-2.dta"))
m <- tools::md5sum(shipped)
print(m)
