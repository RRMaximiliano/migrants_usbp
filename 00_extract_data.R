
# Packages ----------------------------------------------------------------

library(tidyverse)
library(readxl)
library(here)

# Sector lookup -----------------------------------------------------------

sector_regions <- tribble(
  ~border, ~region,
  "BBT", "Southwest", "DRT", "Southwest", "ELC", "Southwest",
  "EPT", "Southwest", "LRT", "Southwest", "RGV", "Southwest",
  "SDC", "Southwest", "TCA", "Southwest", "YUM", "Southwest",
  "BLW", "Northern",  "BUN", "Northern",  "DTM", "Northern",
  "GFN", "Northern",  "HLT", "Northern",  "HVM", "Northern",
  "SPW", "Northern",  "SWB", "Northern",
  "MIP", "Coastal",   "NLL", "Coastal",   "RMY", "Coastal"
)

# USBORD parser -----------------------------------------------------------
# The USBORD sheets have title rows, a CITIZENSHIP row, a row of sector codes
# (BBT..YUM, "SBO Total", BLW..SWB, "NBO Total", MIP NLL RMY, "CBO Total",
# Nationwide Total), one row per country, a TOTAL row, and "Page x of y" lines.
# Country names are upper case; titles and page lines are not.

parse_usbord <- function(raw, year) {
  header_row <- which(apply(raw, 1, \(r) "BBT" %in% r))[1]
  codes <- as.character(raw[header_row, ])
  sector_cols <- which(str_detect(codes, "^[A-Z]{3}$"))
  stopifnot(setequal(codes[sector_cols], sector_regions$border))

  country <- raw[[1]]
  is_country <- seq_along(country) > header_row &
    !is.na(country) &
    country == str_to_upper(country) &
    !country %in% c("CITIZENSHIP", "TOTAL")

  values <- sapply(raw[sector_cols], \(x) suppressWarnings(as.numeric(x)))
  colnames(values) <- codes[sector_cols]
  # Every non-blank cell in a country row must be a number.
  stopifnot(is.na(values[is_country, ]) == is.na(raw[is_country, sector_cols]))

  # Parsed country rows must add up to the sheet's TOTAL row, sector by sector.
  total_row <- which(country == "TOTAL")
  stopifnot(length(total_row) == 1)
  stopifnot(
    colSums(values[is_country, ], na.rm = TRUE) ==
      replace_na(values[total_row, ], 0)
  )

  as_tibble(values[is_country, ]) %>%
    mutate(year = year, country = str_to_title(country[is_country])) %>%
    pivot_longer(-c(year, country), names_to = "border", values_to = "migrants") %>%
    left_join(sector_regions, by = "border") %>%
    select(year, country, region, border, migrants)
}

read_usbord <- function(path, sheet = NULL, year) {
  raw <- read_xlsx(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    .name_repair = "minimal"
  )
  parse_usbord(raw, year)
}

# USBORD_3.xlsx stacks one block per fiscal year from FY2007, each starting
# at AFGHANISTAN. Block 0 (rows above the first AFGHANISTAN) holds the
# sector-code header, so it is passed along with every block.
read_usbord_stacked <- function(path, first_year) {
  raw <- read_xlsx(
    path, col_names = FALSE, col_types = "text", .name_repair = "minimal"
  )
  block <- cumsum(replace_na(raw[[1]] == "AFGHANISTAN", FALSE))
  map(
    seq_len(max(block)),
    \(k) parse_usbord(raw[block %in% c(0, k), ], first_year + k - 1)
  ) %>%
    bind_rows()
}

# Apprehensions FY2007-2020 -----------------------------------------------
# FY2007-2017 come from the stacked file (its later blocks are superseded by
# the single-year files). FY2020 counts Title 8 apprehensions plus Title 42
# expulsions from March 2020 on.

apprehensions_2007_2020 <- bind_rows(
  read_usbord_stacked(here("Data", "excel", "USBORD_3.xlsx"), 2007) %>%
    filter(year <= 2017),
  read_usbord(here("Data", "excel", "USBORD_3_2018.xlsx"), year = 2018),
  read_usbord(here("Data", "excel", "USBORD_3_2019.xlsx"), year = 2019),
  read_usbord(here("Data", "excel", "USBORD_3_2020.xlsx"), year = 2020)
)

write_rds(
  apprehensions_2007_2020,
  here("Data", "clean", "apprehensions_2007_2020.rds")
)

# Title 8 apprehensions FY2019-2024TD (FOIA) ------------------------------
# Deportable migrants only, no Title 42. Sheet "FY2024 to Aug" stops at
# August 13, 2024, so year 2024 is a partial fiscal year.

foia_path <- here(
  "Data", "raw", "cbp",
  "usbp_apps_by_citizenship_and_sector_only_fy19-fy24td_to_aug_13.xlsx"
)

apprehensions_t8 <- map(
  excel_sheets(foia_path),
  \(sheet) read_usbord(foia_path, sheet, year = as.numeric(str_extract(sheet, "\\d{4}")))
) %>%
  bind_rows()

stopifnot(setequal(apprehensions_t8$year, 2019:2024))

# FY2019 is Title 8 only in both sources, so the FOIA sheet must match the
# old panel cell by cell. The FOIA file spells Turkey as Turkiye.
fy2019 <- full_join(
  filter(apprehensions_t8, year == 2019) %>%
    mutate(country = recode(country, Turkiye = "Turkey")),
  filter(apprehensions_2007_2020, year == 2019),
  by = c("year", "country", "region", "border")
)
stopifnot(replace_na(fy2019$migrants.x, 0) == replace_na(fy2019$migrants.y, 0))

write_rds(
  apprehensions_t8,
  here("Data", "clean", "apprehensions_t8_fy2019_fy2024td.rds")
)

# Monthly encounters FY2020-2027 ------------------------------------------
# Every CBP encounters CSV in Data/raw/cbp. Files overlap and CBP revises
# earlier months, so each fiscal year comes from the newest file covering it,
# where newest means the file whose data run to the latest month.

encounters_header <- c(
  "Fiscal Year", "Month Grouping", "Month (abbv)", "Component",
  "Land Border Region", "Area of Responsibility", "AOR (Abbv)", "Demographic",
  "Citizenship", "Title of Authority", "Encounter Type", "Encounter Count"
)

read_encounters <- function(path) {
  raw <- read_csv(path, col_types = cols(.default = col_character()))
  stopifnot(identical(names(raw), encounters_header))

  out <- raw %>%
    transmute(
      fiscal_year = as.integer(str_extract(`Fiscal Year`, "^\\d{4}")),
      month_num = match(`Month (abbv)`, str_to_upper(month.abb)),
      month = make_date(
        if_else(month_num >= 10, fiscal_year - 1L, fiscal_year), month_num, 1
      ),
      component = Component,
      land_border_region = `Land Border Region`,
      aor = `Area of Responsibility`,
      aor_abbv = `AOR (Abbv)`,
      demographic = Demographic,
      citizenship = Citizenship,
      authority = `Title of Authority`,
      encounter_type = `Encounter Type`,
      encounters = as.numeric(`Encounter Count`),
      vintage = basename(path)
    ) %>%
    select(-month_num)

  stopifnot(!anyNA(out))
  out
}

encounters_all <- list.files(
  here("Data", "raw", "cbp"),
  pattern = "^nationwide-encounters-.*-aor\\.csv$",
  full.names = TRUE
) %>%
  map(read_encounters) %>%
  bind_rows()

encounters <- encounters_all %>%
  group_by(vintage) %>%
  mutate(vintage_end = max(month)) %>%
  group_by(fiscal_year) %>%
  filter(vintage_end == max(vintage_end)) %>%
  ungroup() %>%
  select(-vintage_end) %>%
  arrange(
    fiscal_year, month, component, land_border_region, aor, demographic,
    citizenship, authority, encounter_type
  )

stopifnot(
  n_distinct(encounters$fiscal_year) == n_distinct(encounters_all$fiscal_year),
  all(count(distinct(encounters, fiscal_year, vintage), fiscal_year)$n == 1)
)

# USBP Title 8 encounters are the FOIA apprehensions. FY2024 is left out
# because the FOIA sheet stops at August 13, 2024.
usbp_t8 <- encounters %>%
  filter(component == "U.S. Border Patrol", authority == "Title 8") %>%
  count(year = fiscal_year, wt = encounters, name = "csv")

foia_totals <- apprehensions_t8 %>%
  count(year, wt = migrants, name = "foia")

t8_check <- inner_join(usbp_t8, foia_totals, by = "year") %>%
  filter(year %in% 2020:2023)

stopifnot(nrow(t8_check) == 4, t8_check$csv == t8_check$foia)

write_rds(
  encounters,
  here("Data", "clean", "encounters_monthly_fy2020_fy2027.rds")
)
