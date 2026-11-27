
# Packages ----------------------------------------------------------------

library(tidyverse)
library(here)

# cbp.gov rejects requests without a browser User-Agent.
user_agent <- paste(
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 14_0) AppleWebKit/537.36",
  "(KHTML, like Gecko) Chrome/130 Safari/537.36"
)

# Registry ----------------------------------------------------------------
# Public CBP files. Each is downloaded once into Data/raw/cbp/ and never
# overwritten, so a rerun only fetches files not yet on disk.

cbp_site <- "https://www.cbp.gov"
cbp_base <- paste0(cbp_site, "/sites/default/files/")

static_urls <- paste0(cbp_base, c(
  "assets/documents/2023-Nov/nationwide-encounters-fy20-fy23-aor.csv",
  "2024-10/nationwide-encounters-fy21-fy24-aor.csv",
  "2025-11/nationwide-encounters-fy22-fy25-aor.csv",
  "2026-10/nationwide-encounters-fy23-fy26-sep-aor.csv",
  "2026-11/nationwide-encounters-fy24-fy27-oct-aor.csv",
  "assets/documents/2023-Sep/nationwide-encounters-data-dictionary.pdf",
  "2025-01/usbp_apps_by_citizenship_and_sector_only_fy19-fy24td_to_aug_13.xlsx",
  "2026-05/usbp_gotaways_and_turnbacks_fy19_through_05.20.2026.xlsx",
  "2024-10/usbp_gotaway_and_turnbacks_fy19-fy24.xlsx"
))

# New encounters releases are found on CBP's landing page, so a rerun picks
# them up without editing the registry. If the page cannot be read, the
# static registry still covers every file the extract script needs.
encounters_page <- paste0(cbp_site, "/document/stats/nationwide-encounters")

scrape_encounters_urls <- function(page) {
  tmp <- tempfile(fileext = ".html")
  on.exit(unlink(tmp))
  html <- tryCatch(
    {
      download.file(
        page, tmp,
        method = "libcurl", quiet = TRUE,
        headers = c("User-Agent" = user_agent)
      )
      paste(readLines(tmp, warn = FALSE), collapse = "\n")
    },
    error = function(e) {
      warning("Could not read ", page, " (", conditionMessage(e), "); ",
              "using the static registry only.", call. = FALSE)
      ""
    }
  )
  hrefs <- str_match_all(html, "href=\"([^\"]*-aor\\.csv)\"")[[1]][, 2]
  unique(if_else(str_starts(hrefs, "/"), paste0(cbp_site, hrefs), hrefs))
}

scraped_urls <- scrape_encounters_urls(encounters_page)
message("Encounters page lists ", length(scraped_urls), " CSV files, ",
        length(setdiff(scraped_urls, static_urls)), " not in the static registry")

sources <- tibble(url = union(static_urls, scraped_urls)) %>%
  mutate(dest = here("Data", "raw", "cbp", basename(url))) %>%
  distinct(dest, .keep_all = TRUE)

# Download ----------------------------------------------------------------
# Each file goes to a temporary path first and is renamed into place, so an
# interrupted run never leaves a partial file behind.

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
