
# Packages ----------------------------------------------------------------

library(tidyverse)
library(here)

# Registry ----------------------------------------------------------------
# Public CBP files. Each is downloaded once into Data/raw/cbp/ and never
# overwritten, so a rerun is a no-op. To add a new vintage, add a row.

cbp_base <- "https://www.cbp.gov/sites/default/files/"

sources <- tibble(
  url = paste0(cbp_base, c(
    "assets/documents/2023-Nov/nationwide-encounters-fy20-fy23-aor.csv",
    "2024-10/nationwide-encounters-fy21-fy24-aor.csv",
    "2025-11/nationwide-encounters-fy22-fy25-aor.csv",
    "2026-10/nationwide-encounters-fy23-fy26-sep-aor.csv",
    "2026-11/nationwide-encounters-fy24-fy27-oct-aor.csv",
    "assets/documents/2023-Sep/nationwide-encounters-data-dictionary.pdf",
    "2025-01/usbp_apps_by_citizenship_and_sector_only_fy19-fy24td_to_aug_13.xlsx"
  )),
  dest = here("Data", "raw", "cbp", basename(url))
)

# Download ----------------------------------------------------------------
# cbp.gov rejects requests without a browser User-Agent. Each file goes to a
# temporary path first and is renamed into place, so an interrupted run never
# leaves a partial file behind.

user_agent <- paste(
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 14_0) AppleWebKit/537.36",
  "(KHTML, like Gecko) Chrome/130 Safari/537.36"
)

dir.create(here("Data", "raw", "cbp"), recursive = TRUE, showWarnings = FALSE)

for (i in seq_len(nrow(sources))) {
  dest <- sources$dest[i]
  if (file.exists(dest)) next
  tmp <- paste0(dest, ".part")
  download.file(
    sources$url[i], tmp,
    mode = "wb", method = "libcurl", quiet = TRUE,
    headers = c("User-Agent" = user_agent)
  )
  file.rename(tmp, dest)
  message("Downloaded ", basename(dest))
}

stopifnot(all(file.exists(sources$dest)))
