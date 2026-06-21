# Obtain public NHANES August 2021-August 2023 component files.

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
options(timeout = 300)

base_url <- "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2021/DataFiles"
components <- c(
  DEMO_L = "Demographics and survey design",
  GHB_L = "Glycohemoglobin",
  GLU_L = "Fasting glucose and fasting-subsample weight",
  DIQ_L = "Diabetes questionnaire",
  BMX_L = "Body measures",
  BPXO_L = "Oscillometric blood pressure",
  SMQ_L = "Smoking",
  PAQ_L = "Physical activity",
  HIQ_L = "Health insurance",
  HUQ_L = "Healthcare access"
)

manifest <- data.frame(
  component = names(components),
  description = unname(components),
  url = paste0(base_url, "/", names(components), ".XPT"),
  destination = file.path("data/raw", paste0(names(components), ".xpt")),
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(manifest))) {
  destination <- manifest$destination[i]
  if (file.exists(destination) && file.info(destination)$size > 0) {
    message("Already present: ", destination)
    next
  }
  temporary <- paste0(destination, ".download")
  message("Downloading ", manifest$component[i], "...")
  tryCatch({
    download.file(manifest$url[i], temporary, mode = "wb", method = "libcurl")
    if (!file.exists(temporary) || file.info(temporary)$size == 0) {
      stop("downloaded file is empty")
    }
    file.rename(temporary, destination)
  }, error = function(e) {
    if (file.exists(temporary)) unlink(temporary)
    stop(
      "Could not download ", manifest$component[i], ". ",
      conditionMessage(e), call. = FALSE
    )
  })
}

manifest$bytes <- file.info(manifest$destination)$size
manifest$downloaded <- file.exists(manifest$destination) & manifest$bytes > 0
write.csv(manifest, "data/raw/download_manifest.csv", row.names = FALSE)
if (!all(manifest$downloaded)) stop("One or more NHANES files are missing.")
message("Data acquisition complete.")
