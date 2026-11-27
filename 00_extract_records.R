
# Monthly USBP Title 8 apprehensions by citizenship and sector, FY2008 to
# August 2026, built from CBP's person-level FOIA files. Each file is
# collapsed to counts right after it is read; no record-level data is kept,
# printed, or written outside Data/raw/foia/ (which git ignores).

# Packages ----------------------------------------------------------------

library(tidyverse)
library(readxl)
library(here)

start_time <- Sys.time()

# Registry ----------------------------------------------------------------
# One source file per month, Oct 2007 through Aug 2026, with no gaps or
# overlaps (checked below). `from` and `to` are the first and last months a
# file contributes; records outside that window are dropped and logged.
#
# Families:
# - forrelease: "USBP Apprehensions FYxxxx_FORRELEASE" and the later
#   "usbp_nationwide_apprehensions" quarterly files in the same layout.
#   Labeled "Deportable Migrants Only". No previous-apprehensions column.
# - subject_details: "usbp_encounter_subject_details". Has the number of
#   previous apprehensions. The FY2020-FY2023 Q2 files add Title 42
#   encounters (labeled "T8 Deportable Migrants and T42 Encounters", or
#   unlabeled in FY2021-FY2022). The Q3 FY2023 file is labeled "Deportable
#   Migrants Only" but its April and May 2023 counts equal Title 8 plus
#   Title 42 in the CBP encounters CSV. So Mar 2020 to May 2023 comes from
#   the forrelease family, whose monthly counts equal the CSV's Title 8.
# - monthly: the FY2026 monthly releases. Has previous apprehensions.

foia_base <- "https://www.cbp.gov/sites/default/files/"
fr <- "assets/documents/2022-Aug/USBP%20Apprehensions%20"

registry <- tribble(
  ~path, ~family, ~from, ~to,
  paste0(fr, "FY2008_FORRELEASE.xlsx"), "forrelease", "2007-10", "2008-09",
  paste0(fr, "FY2009_FORRELEASE%20%281%29.xlsx"), "forrelease", "2008-10", "2009-09",
  "2025-12/usbp_encounter_subject_details_fy2010_redacted.xlsx", "subject_details", "2009-10", "2010-09",
  "2025-12/usbp_encounter_subject_details_fy2011_redacted.xlsx", "subject_details", "2010-10", "2011-09",
  "2025-12/usbp_encounter_subject_details_fy2012_redacted.xlsx", "subject_details", "2011-10", "2012-09",
  "2025-08/usbp_encounter_subject_details_fy2013.xlsx", "subject_details", "2012-10", "2013-09",
  "2025-11/usbp_encounter_subject_details_fy2014.xlsx", "subject_details", "2013-10", "2014-09",
  "2025-12/usbp_encounter_subject_details_fy2015_redacted.xlsx", "subject_details", "2014-10", "2015-09",
  "2025-11/usbp_encounter_subject_details_fy2016.xlsx", "subject_details", "2015-10", "2016-09",
  "2025-11/usbp_encounter_subjectt_details_fy2017.xlsx", "subject_details", "2016-10", "2017-09",
  "2025-08/usbp_encounter_subject_details_fy2018.xlsx", "subject_details", "2017-10", "2018-09",
  "2025-06/usbp_encounter_subject_details_q1_and_q_2_fy2019.xlsx", "subject_details", "2018-10", "2019-03",
  "2025-06/usbp_encounter_subject_details_q3_and_q4_fy2019.xlsx", "subject_details", "2019-04", "2019-09",
  "2025-06/usbp_encounter_subject_details_fy2020.xlsx", "subject_details", "2019-10", "2020-02",
  paste0(fr, "FY2020_FORRELEASE.xlsx"), "forrelease", "2020-03", "2020-09",
  paste0(fr, "FY2021_Q1Q2_FORRELEASE.xlsx"), "forrelease", "2020-10", "2021-03",
  paste0(fr, "FY2021_Q3_FORRELEASE.xlsx"), "forrelease", "2021-04", "2021-06",
  paste0(fr, "FY2021_Q4_FORRELEASE.xlsx"), "forrelease", "2021-07", "2021-09",
  "2024-11/usbp_nationwide_apprehensions_fy_2022.xlsx", "forrelease", "2021-10", "2022-09",
  "2024-11/usbp_nationwide_apprehenions_fy_2023_q1.xlsx", "forrelease", "2022-10", "2022-12",
  "2024-11/usbp_nationwide_apprehenions_fy_2023_q2.xlsx", "forrelease", "2023-01", "2023-03",
  "2024-11/usbp_nationwide_apprehenions_fy_2023_q3_0.xlsx", "forrelease", "2023-04", "2023-05",
  "2024-12/usbp_encounter_subject_details_q3_fy2023.xlsx", "subject_details", "2023-06", "2023-06",
  "2024-12/usbp_encounter_subject_details_q4_fy2023_0.xlsx", "subject_details", "2023-07", "2023-09",
  "2025-01/usbp_encounter_subject_details_q1_fy2024.xlsx", "subject_details", "2023-10", "2023-12",
  "2025-01/usbp_encounter_subject_details_q2_fy2024.xlsx", "subject_details", "2024-01", "2024-03",
  "2025-01/usbp_encounter_subject_details_q3_fy2024.xlsx", "subject_details", "2024-04", "2024-06",
  "2025-01/usbp_encounter_subject_details_q4_fy2024.xlsx", "subject_details", "2024-07", "2024-09",
  "2026-05/usbp_encounter_subject_details_fy2025.xlsx", "subject_details", "2024-10", "2025-09",
  "2026-01/usbp_nationwide_apprehensions_october_2025.xlsx", "monthly", "2025-10", "2025-10",
  "2026-01/usbp_nationwide_apprehension_november_2025.xlsx", "monthly", "2025-11", "2025-11",
  "2026-01/usbp_nationwide_apprehensions_december_2025.xlsx", "monthly", "2025-12", "2025-12",
  "2026-06/usbp_nationwide_apprehensions_january_1_2026_through_march_31_2026_redacted.xlsx", "monthly", "2026-01", "2026-03",
  "2026-08/usbp_apprehension_data_april_2026.xlsx", "monthly", "2026-04", "2026-04",
  "2026-08/usbp_apprehension_may_2026.xlsx", "monthly", "2026-05", "2026-05",
  "2026-08/usbp_apprehension_june_2026.xlsx", "monthly", "2026-06", "2026-06",
  "2026-08/usbp_apprehension_july_2026.xlsx", "monthly", "2026-07", "2026-07",
  "2026-10/usbp_apprehension_august_2026.xlsx", "monthly", "2026-08", "2026-08"
) %>%
  mutate(
    url = paste0(foia_base, path),
    file = str_replace_all(URLdecode(basename(path)), c(" \\(1\\)" = "", " " = "_")),
    dest = here("Data", "raw", "foia", file),
    from = ym(from),
    to = ym(to)
  ) %>%
  select(file, family, from, to, url, dest)

registry_months <- registry %>%
  mutate(month = map2(from, to, \(a, b) seq(a, b, by = "month"))) %>%
  unnest(month)

stopifnot(
  !anyDuplicated(registry$file),
  !anyDuplicated(registry_months$month),
  identical(
    sort(registry_months$month),
    seq(ymd("2007-10-01"), ymd("2026-08-01"), by = "month")
  )
)

# Download ----------------------------------------------------------------
# cbp.gov rejects requests without a browser User-Agent. Existing files are
# kept; new ones go to a .part file that is renamed once complete.

user_agent <- paste(
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 14_0) AppleWebKit/537.36",
  "(KHTML, like Gecko) Chrome/130 Safari/537.36"
)

dir.create(here("Data", "raw", "foia", "cache"), recursive = TRUE, showWarnings = FALSE)

for (i in which(!file.exists(registry$dest))) {
  tmp <- paste0(registry$dest[i], ".part")
  download.file(
    registry$url[i], tmp,
    mode = "wb", method = "libcurl", quiet = TRUE,
    headers = c("User-Agent" = user_agent)
  )
  file.rename(tmp, registry$dest[i])
  message("Downloaded ", registry$file[i])
}

stopifnot(all(file.exists(registry$dest)))

# Read one file -----------------------------------------------------------
# Each family names its columns differently. A sheet's header row is the
# first row with a citizenship column; sheets without one are skipped.
# Names are matched after upper-casing and collapsing whitespace.

column_aliases <- tribble(
  ~field, ~pattern,
  "date", "^(APPR[ _]DT[ _]TIME|APP_DT_TIME|ENCOUNTER_DT_TIME|APPREHENSION DATE|APPREHENSION_DT|ARREST DATE)$",
  "citizenship", "^(CITIZENSHIP|CITIZENSHIP_CD)$",
  "sector", "^(SECTOR|APPREHENSION SECTOR|ARREST SECTOR)$",
  "previous", "^(NUMBER OF PREVIOUS (APPREHENSIONS?|ENCOUNTER)|# ?OF PREVIOUS (APPS|APPREHENSIONS))$"
)

normalize_names <- \(x) str_squish(str_to_upper(x))

# Dates are Excel serial numbers with a time fraction. Rounding to the
# second first keeps 23:59:59.9999 float noise from moving a day.
excel_day <- function(x) {
  serial <- suppressWarnings(as.numeric(x))
  as_date(floor(round(serial * 86400) / 86400), origin = "1899-12-30")
}

read_sheet <- function(path, sheet) {
  top <- read_xlsx(
    path, sheet = sheet, col_names = FALSE, n_max = 20,
    col_types = "text", .name_repair = "minimal"
  )
  is_header <- apply(top, 1, \(r) any(str_detect(normalize_names(r), "^CITIZENSHIP(_CD)?$"), na.rm = TRUE))
  if (!any(is_header)) {
    message("  skipped sheet without a header: ", sheet)
    return(NULL)
  }
  raw <- read_xlsx(
    path, sheet = sheet, skip = which(is_header)[1] - 1,
    col_types = "text", .name_repair = "minimal"
  )
  hdr <- normalize_names(names(raw))
  cols <- map_int(column_aliases$pattern, \(p) {
    j <- which(str_detect(hdr, p))
    stopifnot(length(j) <= 1)
    if (length(j) == 0) NA_integer_ else j
  }) %>%
    set_names(column_aliases$field)
  stopifnot(!is.na(cols[c("date", "citizenship", "sector")]))

  tibble(
    date = excel_day(raw[[cols["date"]]]),
    citizenship_raw = str_squish(raw[[cols["citizenship"]]]),
    sector_raw = str_squish(raw[[cols["sector"]]]),
    previous = if (is.na(cols["previous"])) NA_integer_ else
      suppressWarnings(as.integer(raw[[cols["previous"]]])),
    has_previous = !is.na(cols["previous"])
  )
}

# Daily counts per file, cached next to the file. Bump the version when the
# reader changes, so stale caches are ignored.
reader_version <- "v1"

file_counts <- function(path) {
  cache <- here(
    "Data", "raw", "foia", "cache",
    paste0(tools::file_path_sans_ext(basename(path)), ".", reader_version, ".rds")
  )
  if (file.exists(cache)) return(read_rds(cache))
  message("Reading ", basename(path))
  out <- map(excel_sheets(path), \(s) read_sheet(path, s)) %>%
    bind_rows() %>%
    group_by(date, citizenship_raw, sector_raw) %>%
    summarise(
      records = n(),
      first_time = if (all(has_previous)) sum(previous == 0, na.rm = TRUE) else NA_integer_,
      previous_missing = if (all(has_previous)) sum(is.na(previous)) else NA_integer_,
      .groups = "drop"
    ) %>%
    arrange(date, citizenship_raw, sector_raw)
  tmp <- paste0(cache, ".part")
  write_rds(out, tmp)
  file.rename(tmp, cache)
  out
}

counts_raw <- registry %>%
  mutate(counts = map(dest, file_counts)) %>%
  select(file, family, from, to, counts) %>%
  unnest(counts)

# Coverage ----------------------------------------------------------------

coverage <- counts_raw %>%
  group_by(file) %>%
  summarise(
    no_date = sum(records[is.na(date)]),
    min_date = min(date, na.rm = TRUE),
    max_date = max(date, na.rm = TRUE),
    records = sum(records),
    .groups = "drop"
  )

print(
  registry %>%
    select(file, family, from, to) %>%
    left_join(coverage, by = "file"),
  n = Inf, width = Inf
)

# Drops -------------------------------------------------------------------
# Every record leaves the pipeline here or reaches the output. Records with a
# missing sector or citizenship are kept, with NA in that column.

counts_tagged <- counts_raw %>%
  mutate(
    drop_reason = case_when(
      citizenship_raw == "CITIZENSHIP" ~ "repeated header row",
      is.na(date) ~ "no apprehension date",
      floor_date(date, "month") < from | floor_date(date, "month") > to ~
        "month taken from another file",
      .default = NA_character_
    )
  )

drop_log <- counts_tagged %>%
  filter(!is.na(drop_reason)) %>%
  count(file, drop_reason, wt = records, name = "records")

cat("\nDropped records\n")
print(drop_log, n = Inf, width = Inf)

counts_kept <- filter(counts_tagged, is.na(drop_reason))

# Sectors -----------------------------------------------------------------
# Most files use 3-letter codes. The FY2026 files add an "/E" suffix in
# October 2025 (and one August 2026 record) and spell out names such as
# "Big Bend Sector" in June 2026.

sectors <- tribble(
  ~border, ~region, ~sector_name,
  "BBT", "Southwest", "Big Bend", "DRT", "Southwest", "Del Rio",
  "ELC", "Southwest", "El Centro", "EPT", "Southwest", "El Paso",
  "LRT", "Southwest", "Laredo", "RGV", "Southwest", "Rio Grande Valley",
  "SDC", "Southwest", "San Diego", "TCA", "Southwest", "Tucson",
  "YUM", "Southwest", "Yuma",
  "BLW", "Northern", "Blaine", "BUN", "Northern", "Buffalo",
  "DTM", "Northern", "Detroit", "GFN", "Northern", "Grand Forks",
  "HLT", "Northern", "Houlton", "HVM", "Northern", "Havre",
  "SPW", "Northern", "Spokane", "SWB", "Northern", "Swanton",
  "MIP", "Coastal", "Miami", "NLL", "Coastal", "New Orleans",
  "RMY", "Coastal", "Ramey"
)

sector_map <- counts_kept %>%
  count(sector_raw, wt = records, name = "records") %>%
  mutate(
    border = coalesce(
      if_else(str_remove(sector_raw, "/E$") %in% sectors$border, str_remove(sector_raw, "/E$"), NA),
      sectors$border[match(str_remove(sector_raw, " Sector$"), sectors$sector_name)]
    )
  )

stopifnot(is.na(sector_map$sector_raw) == is.na(sector_map$border))

cat("\nSector values that are not plain codes\n")
print(filter(sector_map, is.na(sector_raw) | sector_raw != border), n = Inf)

# Citizenship -------------------------------------------------------------
# Most files spell out the EID country name in capitals; title case gives
# the existing panels' spelling. The FY2025 subject-details file and the
# Oct-Dec 2025 and June 2026 monthly files use 5-letter EID codes instead.
# A code maps to the one country name that starts with it, unless listed
# below. The listed codes were checked against counts in adjacent name-based
# files (e.g. NIGIA ~ Nigeria, NIGE ~ Niger, UK is not Ukraine).

country_names <- union(
  read_rds(here("Data", "clean", "apprehensions_t8_fy2019_fy2024td.rds"))$country,
  read_rds(here("Data", "clean", "apprehensions_2007_2020.rds"))$country
)

code_exceptions <- tribble(
  ~code, ~name,
  "BISSA", "Guinea-Bissau", "BVI", "British Virgin Islands",
  "CAFRI", "Central African Republic", "CAPEV", "Cape Verde",
  "COTED", "Ivory Coast", "CZREP", "Czech Republic",
  "DECON", "Dem Rep Of The Congo", "DR", "Dominican Republic",
  "INICA", "Dominica", "MAUTA", "Mauritania",
  "NETHE", "Netherlands", "NIGE", "Niger", "NIGIA", "Nigeria",
  "RALIA", "Australia", "SAFRI", "South Africa", "SKORE", "South Korea",
  "SOSUD", "South Sudan", "SRBIA", "Serbia", "STMAR", "Sint Maarten(Dutch)",
  "STRIA", "Austria", "UAE", "United Arab Emirates", "UINEA", "Guinea",
  "UK", "United Kingdom", "WSAHA", "Western Sahara"
)

# The FY2019-2024 panel's spelling wins where the two panels differ.
respell <- c("Turkey" = "Turkiye", "Macedonia" = "North Macedonia")

compact <- \(x) str_remove_all(str_to_upper(x), "[^A-Z]")

unique_prefix <- function(code) {
  hits <- country_names[startsWith(compact(country_names), code)]
  if (length(hits) == 1) hits else NA_character_
}

citizenship_map <- counts_kept %>%
  count(citizenship_raw, wt = records, name = "records") %>%
  mutate(
    titled = if_else(str_to_title(citizenship_raw) %in% country_names, str_to_title(citizenship_raw), NA),
    is_code = nchar(citizenship_raw) <= 5 & is.na(titled),
    citizenship = coalesce(
      code_exceptions$name[match(citizenship_raw, code_exceptions$code)],
      titled,
      if_else(is_code, map_chr(citizenship_raw, unique_prefix), NA)
    ),
    citizenship = recode(citizenship, !!!respell)
  )

unmapped <- filter(citizenship_map, !is.na(citizenship_raw), is.na(citizenship))
cat("\nUnmapped citizenship values (kept as given)\n")
print(select(unmapped, citizenship_raw, records))

citizenship_map <- citizenship_map %>%
  mutate(citizenship = coalesce(citizenship, citizenship_raw))

# Daily and monthly panels ------------------------------------------------
# first_time counts records whose previous-apprehensions field is 0.
# previous_missing counts records where that field is blank, which is 2-23%
# of a fiscal year in the subject-details files; first_time is a lower bound
# and first_time + previous_missing an upper bound. Both are NA for months
# from a family without the field.

daily <- counts_kept %>%
  left_join(select(sector_map, sector_raw, border), by = "sector_raw") %>%
  left_join(select(citizenship_map, citizenship_raw, citizenship), by = "citizenship_raw") %>%
  left_join(select(sectors, border, region), by = "border") %>%
  group_by(date, citizenship, border, region, source_file = file) %>%
  summarise(
    apprehensions = sum(records),
    first_time = sum(first_time),
    previous_missing = sum(previous_missing),
    .groups = "drop"
  )

stopifnot(sum(daily$apprehensions) == sum(counts_kept$records))

apprehensions_monthly <- daily %>%
  mutate(
    month = floor_date(date, "month"),
    fiscal_year = as.integer(year(month) + (month(month) >= 10))
  ) %>%
  group_by(month, fiscal_year, citizenship, border, region, source_file) %>%
  summarise(
    apprehensions = sum(apprehensions),
    first_time = sum(first_time),
    previous_missing = sum(previous_missing),
    .groups = "drop"
  ) %>%
  arrange(month, citizenship, border, region, source_file)

stopifnot(
  !anyDuplicated(select(apprehensions_monthly, month, citizenship, border)),
  all(count(distinct(apprehensions_monthly, month, source_file), month)$n == 1)
)

write_rds(
  apprehensions_monthly,
  here("Data", "clean", "apprehensions_records_monthly.rds")
)

# Validation --------------------------------------------------------------
# Thresholds, set before looking at results:
# - national total per fiscal year within 0.5% of the official figure;
# - misallocation across citizenship x sector cells (sum of absolute cell
#   differences over the official total) at most 1%;
# - every month within 1% of the CBP encounters CSV (USBP, Title 8).
# References: the FY2007-2020 panel for FY2008-2018; the Title 8 FOIA panel
# for FY2019-2024, whose FY2024 stops at August 13, 2024; the CSV for
# October 2019 on. FY2020 in the older panel includes Title 42.

reference_cells <- bind_rows(
  read_rds(here("Data", "clean", "apprehensions_2007_2020.rds")) %>%
    filter(year %in% 2008:2018),
  read_rds(here("Data", "clean", "apprehensions_t8_fy2019_fy2024td.rds"))
) %>%
  transmute(
    fiscal_year = as.integer(year),
    citizenship = recode(country, !!!respell),
    border,
    official = replace_na(migrants, 0)
  ) %>%
  count(fiscal_year, citizenship, border, wt = official, name = "official")

record_cells <- daily %>%
  mutate(fiscal_year = as.integer(year(date) + (month(date) >= 10))) %>%
  filter(fiscal_year != 2024 | date <= ymd("2024-08-13")) %>%
  count(fiscal_year, citizenship, border, wt = apprehensions, name = "records")

cells <- full_join(
  filter(record_cells, fiscal_year %in% reference_cells$fiscal_year),
  reference_cells,
  by = c("fiscal_year", "citizenship", "border")
) %>%
  mutate(across(c(records, official), \(x) replace_na(x, 0)), diff = records - official)

annual_check <- cells %>%
  group_by(fiscal_year) %>%
  summarise(
    records = sum(records),
    official = sum(official),
    pct_diff = 100 * (records / official - 1),
    misallocated_pct = 100 * sum(abs(diff)) / official,
    .groups = "drop"
  )

csv_monthly <- read_rds(here("Data", "clean", "encounters_monthly_fy2020_fy2027.rds")) %>%
  filter(component == "U.S. Border Patrol", authority == "Title 8") %>%
  count(month, wt = encounters, name = "csv")

monthly_check <- apprehensions_monthly %>%
  count(month, fiscal_year, wt = apprehensions, name = "records") %>%
  inner_join(csv_monthly, by = "month") %>%
  mutate(pct_diff = 100 * (records / csv - 1))

validation <- apprehensions_monthly %>%
  count(fiscal_year, wt = apprehensions, name = "records") %>%
  left_join(rename_with(annual_check, \(x) paste0("cells_", x), -fiscal_year), by = "fiscal_year") %>%
  left_join(
    monthly_check %>%
      group_by(fiscal_year) %>%
      summarise(
        csv = sum(csv),
        csv_pct_diff = 100 * (sum(records) / sum(csv) - 1),
        worst_month_pct = pct_diff[which.max(abs(pct_diff))]
      ),
    by = "fiscal_year"
  ) %>%
  mutate(
    pass = (is.na(cells_pct_diff) | abs(cells_pct_diff) <= 0.5) &
      (is.na(cells_misallocated_pct) | cells_misallocated_pct <= 1) &
      (is.na(worst_month_pct) | abs(worst_month_pct) <= 1)
  )

cat("\nValidation by fiscal year (cells_* compare citizenship x sector cells;",
    "FY2024 cells stop at Aug 13, 2024; csv_* compare monthly national totals)\n")
print(
  mutate(validation, across(where(is.double) & !c(cells_official, csv), \(x) round(x, 3))),
  n = Inf, width = Inf
)

cat("\nLargest citizenship x sector differences\n")
print(arrange(cells, desc(abs(diff)), fiscal_year, citizenship, border), n = 15)

cat("\nFirst-time apprehensions by fiscal year\n")
print(
  daily %>%
    mutate(fiscal_year = as.integer(year(date) + (month(date) >= 10))) %>%
    group_by(fiscal_year) %>%
    summarise(
      records = sum(apprehensions),
      first_time_share = round(sum(first_time) / records, 3),
      previous_missing_share = round(sum(previous_missing) / records, 3)
    ),
  n = Inf
)

cat("\nMonths without first_time\n")
apprehensions_monthly %>%
  distinct(month, has_first_time = !is.na(first_time)) %>%
  mutate(spell = cumsum(has_first_time != lag(has_first_time, default = TRUE))) %>%
  filter(!has_first_time) %>%
  group_by(spell) %>%
  summarise(from = min(month), to = max(month)) %>%
  print()

if (!all(validation$pass)) {
  warning("Validation failed for FY ", paste(validation$fiscal_year[!validation$pass], collapse = ", "))
}

cat("\nRows:", nrow(apprehensions_monthly), " Runtime:",
    round(difftime(Sys.time(), start_time, units = "secs")), "s\n")
