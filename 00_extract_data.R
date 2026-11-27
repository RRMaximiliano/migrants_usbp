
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

# Gotaways and turnbacks FY2019-2026TD (FOIA) -----------------------------
# Nationwide USBP counts by day; the file has no sector detail. The daily
# sheet has title rows, then a header row (FY, "(b)(7)(E) Date" as an Excel
# serial, GA, TB) and one row per day. The other sheets print monthly and
# fiscal-year totals. The newest file runs to May 20, 2026, so May 2026 is
# a partial month and FY2026 a partial year; month_complete flags this.

read_gotaways <- function(path, sheet) {
  raw <- read_xlsx(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    .name_repair = "minimal"
  )
  header_row <- which(apply(raw, 1, \(r) "FY" %in% r))[1]
  header <- as.character(raw[header_row, ])
  rows <- raw[-seq_len(header_row), ]
  rows <- rows[!is.na(rows[[which(header == "FY")]]), ]

  out <- tibble(
    fiscal_year = as.integer(str_extract(rows[[which(header == "FY")]], "\\d{4}")),
    date = as.Date(as.numeric(rows[[str_which(header, "Date$")]]), origin = "1899-12-30"),
    gotaway = as.numeric(rows[[which(header == "GA")]]),
    turnback = as.numeric(rows[[which(header == "TB")]])
  )

  # One row per day with no gaps, each in the fiscal year its date implies.
  stopifnot(
    !anyNA(out),
    all(diff(out$date) == 1),
    out$fiscal_year == year(out$date) + (month(out$date) >= 10)
  )
  out
}

# Printed totals: a label column (month, "Nationwide Total", or fiscal year)
# followed by GA and TB columns. In the monthly sheet the fiscal year sits
# above each GA column; in the yearly sheet it is the label.
read_gotaway_totals <- function(path, sheet) {
  raw <- read_xlsx(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    .name_repair = "minimal"
  )
  type_row <- which(apply(raw, 1, \(r) "GA" %in% r))[1]
  types <- as.character(raw[type_row, ])
  value_cols <- which(types %in% c("GA", "TB"))
  label_col <- min(value_cols) - 1
  fy_above <- tibble(fy = as.character(raw[type_row - 1, ])) %>% fill(fy) %>% pull(fy)
  body <- raw[-seq_len(type_row), ]
  body <- body[!is.na(body[[label_col]]), ]

  map(value_cols, \(j) tibble(
    label = body[[label_col]],
    fiscal_year = as.integer(str_extract(coalesce(fy_above[j], label), "\\d{4}")),
    type = recode(types[j], GA = "gotaway", TB = "turnback"),
    count = as.numeric(body[[j]])
  )) %>%
    bind_rows() %>%
    filter(!is.na(count))
}

gotaways_path <- here(
  "Data", "raw", "cbp",
  "usbp_gotaways_and_turnbacks_fy19_through_05.20.2026.xlsx"
)

gotaways_daily <- read_gotaways(gotaways_path, "Tab 1")

gotaways_turnbacks <- gotaways_daily %>%
  pivot_longer(c(gotaway, turnback), names_to = "type", values_to = "count") %>%
  mutate(
    month = floor_date(date, "month"),
    month_complete = ceiling_date(date, "month") - 1 <= max(date)
  ) %>%
  select(fiscal_year, month, date, type, count, month_complete) %>%
  arrange(date, type)

# Daily rows must add up to the printed monthly (Tab 2) and fiscal-year
# (Tab 2 "Nationwide Total" and Tab 3) totals, cell by cell.
by_month <- gotaways_turnbacks %>%
  count(fiscal_year, label = month.abb[month(month)], type, wt = count, name = "daily")
by_year <- gotaways_turnbacks %>%
  count(fiscal_year, type, wt = count, name = "daily")

printed_month <- read_gotaway_totals(gotaways_path, "Tab 2")
printed_total <- filter(printed_month, label == "Nationwide Total")
printed_year <- read_gotaway_totals(gotaways_path, "Tab 3")

month_check <- full_join(
  by_month, filter(printed_month, label %in% month.abb),
  by = c("fiscal_year", "label", "type")
)
year_check <- by_year %>%
  full_join(select(printed_total, -label), by = c("fiscal_year", "type")) %>%
  full_join(select(printed_year, fiscal_year, type, tab3 = count),
            by = c("fiscal_year", "type"))

# One known inconsistency in the source: May 2026 daily turnbacks sum to
# 4,996, but the file prints 4,994 for the month and 60,382 (not 60,384)
# for FY2026. The daily values are kept as published; any other mismatch
# fails.
stopifnot(
  nrow(month_check) == 2 * n_distinct(gotaways_turnbacks$month),
  nrow(year_check) == 2 * n_distinct(gotaways_turnbacks$fiscal_year),
  !anyNA(month_check), !anyNA(year_check),
  identical(
    filter(month_check, daily != count) %>%
      transmute(fiscal_year, label, type, gap = daily - count),
    tibble(fiscal_year = 2026L, label = "May", type = "turnback", gap = 2)
  ),
  identical(
    filter(year_check, daily != count | daily != tab3) %>%
      transmute(fiscal_year, type, gap = daily - count, gap3 = daily - tab3),
    tibble(fiscal_year = 2026L, type = "turnback", gap = 2, gap3 = 2)
  )
)

# Vintage check: the earlier FOIA release (FY2019-2024, as of 10/4/24) must
# match the newest release day by day on every date they share.
gotaways_vintage <- inner_join(
  gotaways_daily,
  read_gotaways(
    here("Data", "raw", "cbp", "usbp_gotaway_and_turnbacks_fy19-fy24.xlsx"),
    "Sheet1"
  ),
  by = c("fiscal_year", "date")
)
stopifnot(
  nrow(gotaways_vintage) == sum(gotaways_daily$fiscal_year <= 2024),
  gotaways_vintage$gotaway.x == gotaways_vintage$gotaway.y,
  gotaways_vintage$turnback.x == gotaways_vintage$turnback.y
)

write_rds(
  gotaways_turnbacks,
  here("Data", "clean", "gotaways_turnbacks.rds")
)
