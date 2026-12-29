# Run with working directory set to academic_baseline/.
# Downloads only absent census inputs; refuses to overwrite extracted files.
specs <- list(
  list(url = "https://www150.statcan.gc.ca/n1/en/tbl/csv/98100232-eng.zip",
       md5 = "cdfe5078f1184f18272bc06453c319b1",
       files = c("98100232.csv", "98100232_MetaData.csv"),
       dir = file.path("raw_data", "age_of_primary_household_maint_by_tenure_98-10-0232-01_extract")),
  list(url = "https://www12.statcan.gc.ca/census-recensement/2021/geo/aip-pia/attribute-attribs/files-fichiers/2021_92-151_X.zip",
       md5 = "9bc5579a575cb5205e842ba9b156e24f",
       files = "2021_92-151_X.csv", dir = "raw_data")
)
if (!file.exists(file.path("src", "run_all.Rmd"))) stop("Set working directory to academic_baseline/")
for (s in specs) {
  paths <- file.path(s$dir, s$files)
  missing <- s$files[!file.exists(paths)]
  if (!length(missing)) { message("Inputs already present: ", s$dir); next }
  dir.create(s$dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(fileext = ".zip")
  tryCatch({
    download.file(s$url, tmp, mode = "wb", quiet = FALSE)
    actual <- unname(tools::md5sum(tmp))
    if (is.na(actual) || actual != s$md5) stop("Archive checksum differs for ", s$url, "; expected ", s$md5, ", got ", actual)
    available <- unzip(tmp, list = TRUE)$Name
    if (!all(missing %in% available)) stop("Archive does not contain all expected files")
    unzip(tmp, files = missing, exdir = s$dir, overwrite = FALSE)
    if (!all(file.exists(file.path(s$dir, missing)))) stop("Extraction failed")
    message("Extracted: ", paste(missing, collapse = ", "))
  }, finally = unlink(tmp))
}
