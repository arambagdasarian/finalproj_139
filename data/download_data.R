# Not needed to reproduce our results: every dataset is already in data/.
# This records how the World Bank, UCDP/PRIO, and V-Dem files were obtained.
# Run from the project folder with source("data/download_data.R").
# Existing files are reused. To refresh, remove the relevant downloaded file first.
dir.create("data", showWarnings = FALSE)
options(timeout = 600)
sources <- if (file.exists("data/sources.csv")) {
  read.csv("data/sources.csv", stringsAsFactors = FALSE)
} else data.frame()
failures <- character()

record_source <- function(path, url) {
  entry <- data.frame(file = path, url = url,
                      retrieved_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
                      md5 = unname(tools::md5sum(path)))
  if (nrow(sources)) sources <<- sources[sources$file != path, , drop = FALSE]
  sources <<- rbind(sources, entry)
  write.csv(sources, "data/sources.csv", row.names = FALSE)
}

download_one <- function(url, destination, archive_pattern = NULL) {
  if (file.exists(destination)) {
    message("Already present: ", destination)
    return(invisible(destination))
  }
  temporary <- tempfile(fileext = if (is.null(archive_pattern)) ".part" else ".zip")
  on.exit(unlink(temporary), add = TRUE)
  code <- download.file(url, temporary, mode = "wb", method = "libcurl", quiet = TRUE)
  if (code != 0L || file.info(temporary)$size == 0) stop("Download failed")
  if (!is.null(archive_pattern)) {
    members <- unzip(temporary, list = TRUE)$Name
    if (any(grepl("(^/|^[A-Za-z]:|(^|[/\\\\])\\.\\.([/\\\\]|$))", members))) stop("Invalid archive paths")
    selected <- grep(archive_pattern, members, value = TRUE, ignore.case = TRUE)
    if (length(selected) != 1L) stop("Expected one matching CSV in archive")
    unpacked <- tempfile()
    dir.create(unpacked)
    on.exit(unlink(unpacked, recursive = TRUE), add = TRUE)
    unzip(temporary, files = selected, exdir = unpacked)
    if (!file.copy(file.path(unpacked, selected), destination)) stop("Could not save file")
  } else {
    # The only non-ZIP source is the official V-Dem R dataset.
    check <- new.env()
    load(temporary, envir = check)
    if (!exists("vdem", check, inherits = FALSE)) stop("V-Dem object missing")
    if (!file.copy(temporary, destination)) stop("Could not save file")
  }
  record_source(destination, url)
  message("Saved: ", destination)
}

try_download <- function(label, expression) {
  tryCatch(force(expression), error = function(e) {
    failures <<- c(failures, paste(label, conditionMessage(e), sep = ": "))
    message("Could not download ", label, ": ", conditionMessage(e))
  })
}

wdi <- c(gdp_per_capita = "NY.GDP.PCAP.KD", population = "SP.POP.TOTL",
         inflation = "FP.CPI.TOTL.ZG")
for (name in names(wdi)) {
  try_download(name, download_one(
    paste0("https://api.worldbank.org/v2/en/indicator/", wdi[[name]], "?downloadformat=csv"),
    paste0("data/", name, ".csv"), "(^|/)API_.*\\.csv$"))
}

try_download("UCDP", download_one(
  "https://ucdp.uu.se/downloads/ucdpprio/ucdp-prio-acd-261-csv.zip",
  "data/ucdp.csv", "\\.csv$"))

try_download("V-Dem", download_one(
  "https://raw.githubusercontent.com/vdeminstitute/vdemdata/V16/data/vdem.RData",
  "data/vdem.RData"))

if (length(failures)) {
  stop(paste(c("Downloads still pending:", failures), collapse = "\n"), call. = FALSE)
}
message("Data are ready. See README.md for how to run the analysis.")
