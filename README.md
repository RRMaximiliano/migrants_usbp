
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Migrants (USBC)

U.S. Border Patrol apprehensions by citizenship, sector, and month, plus
monthly CBP encounters and daily gotaways and turnbacks. Fiscal year
runs from October of one calendar year through September 30 of the next.

## Which series to use

- **Apprehensions by country and sector:** use
  `apprehensions_records_monthly.rds`. It counts Title 8 apprehensions,
  the same measure in every month from October 2007 to August 2026, for
  every country.
- **Title 42 expulsions** (March 2020 to May 2023) are a different legal
  action with heavy repeat crossing. They are in
  `encounters_monthly.rds` (21 named countries plus `OTHER`) and should
  be reported next to Title 8, not added to it.
- The two table-based apprehension panels are the official figures the
  monthly panel is checked against. Don’t sum across years in
  `apprehensions_2007_2020.rds`: its FY2020 includes Title 42.

## Pipeline

1.  `00_download_data.R` downloads the public CBP tables into
    `Data/raw/cbp/`. It reads CBP’s Nationwide Encounters page for new
    monthly releases, so a rerun picks up the latest month with no
    edits. It skips files that already exist.
2.  `00_extract_data.R` builds the table-based datasets below and checks
    them against the totals printed in each source. It stops if CBP
    revises a file and a check no longer holds.
3.  `00_extract_records.R` downloads CBP’s person-level FOIA files
    (about 2.4 GB) into `Data/raw/foia/`, which git ignores, and
    collapses them to monthly counts. Only the counts are committed. The
    first run takes a few minutes; later runs read a cache.
4.  `01_nicaragua.R` draws the Nicaragua figures in `Figs/`.

## Datasets

### `Data/clean/apprehensions_2007_2020.rds`

USBP apprehensions by citizenship and sector, FY2007 to FY2020, from the
USBORD_3 tables in `Data/excel/`. One row per year, country, and sector,
with columns `year`, `country`, `region` (Southwest, Northern, Coastal),
`border` (sector code), and `migrants`. Blank cells are `NA`. FY2007 to
FY2019 count Title 8 apprehensions of deportable migrants. FY2020 counts
Title 8 apprehensions plus Title 42 expulsions from March 2020 on.

``` r
apprehensions
#> # A tibble: 41,220 × 5
#>     year country     region    border migrants
#>    <dbl> <chr>       <chr>     <chr>     <dbl>
#>  1  2007 Afghanistan Southwest BBT          NA
#>  2  2007 Afghanistan Southwest DRT          NA
#>  3  2007 Afghanistan Southwest ELC          NA
#>  4  2007 Afghanistan Southwest EPT          NA
#>  5  2007 Afghanistan Southwest LRT          NA
#>  6  2007 Afghanistan Southwest RGV          NA
#>  7  2007 Afghanistan Southwest SDC          NA
#>  8  2007 Afghanistan Southwest TCA          NA
#>  9  2007 Afghanistan Southwest YUM           1
#> 10  2007 Afghanistan Northern  BLW          NA
#> # ℹ 41,210 more rows
```

### `Data/clean/apprehensions_t8_fy2019_fy2024td.rds`

USBP Title 8 apprehensions of deportable migrants by citizenship and
sector, FY2019 to FY2024, from CBP’s FOIA release
`usbp_apps_by_citizenship_and_sector_only_fy19-fy24td_to_aug_13.xlsx`.
Same columns as above. FY2024 stops at August 13, 2024. Title 42
expulsions are not included, so FY2020 here differs from FY2020 in the
dataset above. FY2019 matches it cell by cell. The file spells Turkey as
Turkiye.

``` r
apprehensions_t8 %>% count(year, wt = migrants, name = "apprehensions")
#> # A tibble: 6 × 2
#>    year apprehensions
#>   <dbl>         <dbl>
#> 1  2019        859501
#> 2  2020        207665
#> 3  2021        621472
#> 4  2022       1160143
#> 5  2023       1513414
#> 6  2024       1465060
```

### `Data/clean/encounters_monthly.rds`

Monthly nationwide encounters, October 2019 to the latest month CBP has
published, from CBP’s Nationwide Encounters files
(`nationwide-encounters-*-aor.csv`). Covers both components (U.S. Border
Patrol and the Office of Field Operations), both authorities (Title 8
and Title 42), area of responsibility, demographic, and encounter type.
Citizenship has 21 named countries plus `OTHER`. `month` is the first
day of the calendar month. Each fiscal year comes from the newest file
that covers it, and `vintage` names that file.

``` r
encounters
#> # A tibble: 92,059 × 12
#>    fiscal_year month      component            land_border_region aor   aor_abbv
#>          <int> <date>     <chr>                <chr>              <chr> <chr>   
#>  1        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  2        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  3        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  4        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  5        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  6        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  7        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  8        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#>  9        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#> 10        2020 2019-10-01 Office of Field Ope… Northern Land Bor… Bost… Boston  
#> # ℹ 92,049 more rows
#> # ℹ 6 more variables: demographic <chr>, citizenship <chr>, authority <chr>,
#> #   encounter_type <chr>, encounters <dbl>, vintage <chr>
encounters %>%
  count(fiscal_year, component, authority, wt = encounters) %>%
  pivot_wider(names_from = authority, values_from = n, values_fill = 0)
#> # A tibble: 16 × 4
#>    fiscal_year component                  `Title 42` `Title 8`
#>          <int> <chr>                           <dbl>     <dbl>
#>  1        2020 Office of Field Operations       9412    232374
#>  2        2020 U.S. Border Patrol             197371    207665
#>  3        2021 Office of Field Operations      30380    263972
#>  4        2021 U.S. Border Patrol            1040695    621472
#>  5        2022 Office of Field Operations      49457    502473
#>  6        2022 U.S. Border Patrol            1054509   1160143
#>  7        2023 Office of Field Operations      28806   1108646
#>  8        2023 U.S. Border Patrol             550278   1513414
#>  9        2024 Office of Field Operations          0   1343823
#> 10        2024 U.S. Border Patrol                  0   1557319
#> 11        2025 Office of Field Operations          0    437723
#> 12        2025 U.S. Border Patrol                  0    254183
#> 13        2026 Office of Field Operations          0    261038
#> 14        2026 U.S. Border Patrol                  0    121452
#> 15        2027 Office of Field Operations          0     17309
#> 16        2027 U.S. Border Patrol                  0     10581
```

### `Data/clean/apprehensions_records_monthly.rds`

Monthly USBP Title 8 apprehensions by citizenship and sector, October
2007 to August 2026, every country, built from CBP’s person-level FOIA
files ([CBP Border Patrol
Statistics](https://www.cbp.gov/document/foia-record/cbp-border-patrol-statistics)).
One row per month, citizenship, and sector. Columns: `month`,
`fiscal_year`, `citizenship`, `border`, `region`, `source_file`,
`apprehensions`, `first_time`, and `previous_missing`.

- Each month comes from one file. The registry in `00_extract_records.R`
  lists them. March 2020 to May 2023 come from files without Title 42,
  because the “encounter subject details” files for those months include
  Title 42 expulsions.
- The script checks every fiscal year against the official tables
  (citizenship by sector, FY2008 to Aug 13, 2024) and every month
  against the encounters CSV (FY2020 on). National totals for FY2008 to
  FY2025 match within 0.03%. FY2026 does not: the May 2026 file has
  9,632 records against 11,921 in the CSV, and October and November 2025
  are about 1% low. The script warns on every run.
- `apprehensions` counts events. A person caught three times counts
  three times. `first_time` counts records whose number of previous
  apprehensions is
  0\. `previous_missing` counts records where that field is blank. So
  `first_time` is a lower bound on first-time apprehensions and
  `first_time + previous_missing` an upper bound. The blanks rise during
  surges, so don’t treat them as zeros or drop them. Report the share
  among filled records together with both bounds, as in the example
  below. Both are `NA` for FY2008 to FY2009 and March 2020 to May 2023,
  where the files lack the field.
- Spellings follow the FY2019-2024 FOIA tables (for example Turkiye).

``` r
records %>%
  group_by(fiscal_year) %>%
  summarise(
    apprehensions = sum(apprehensions),
    countries = n_distinct(citizenship[apprehensions > 0]),
    first_time = sum(first_time),
    first_time_share = round(first_time / (apprehensions - sum(previous_missing)), 3),
    share_lower = round(first_time / apprehensions, 3),
    share_upper = round((first_time + sum(previous_missing)) / apprehensions, 3)
  )
#> # A tibble: 19 × 7
#>    fiscal_year apprehensions countries first_time first_time_share share_lower
#>          <int>         <int>     <int>      <int>            <dbl>       <dbl>
#>  1        2008        723862       155         NA           NA          NA    
#>  2        2009        555944       161         NA           NA          NA    
#>  3        2010        463382       158     199451            0.44        0.43 
#>  4        2011        340252       165     153579            0.46        0.451
#>  5        2012        364768       142     183083            0.512       0.502
#>  6        2013        420789       144     219713            0.537       0.522
#>  7        2014        486651       145     259409            0.593       0.533
#>  8        2015        337117       136     176447            0.567       0.523
#>  9        2016        415816       130     229977            0.623       0.553
#> 10        2017        310531       141     172624            0.641       0.556
#> 11        2018        404141       141     234216            0.669       0.58 
#> 12        2019        859501       148     507734            0.768       0.591
#> 13        2020        207665       132         NA           NA          NA    
#> 14        2021        621472       146         NA           NA          NA    
#> 15        2022       1160143       171         NA           NA          NA    
#> 16        2023       1513414       177         NA           NA          NA    
#> 17        2024       1557319       172    1066824            0.836       0.685
#> 18        2025        254114       154     182531            0.718       0.718
#> 19        2026        107536       138      61000            0.573       0.567
#> # ℹ 1 more variable: share_upper <dbl>
```

### `Data/clean/gotaways_turnbacks.rds`

Daily USBP gotaways and turnbacks, nationwide, October 1, 2018 to May
20, 2026, from CBP’s FOIA release
`usbp_gotaways_and_turnbacks_fy19_through_05.20.2026.xlsx`. A gotaway is
a person seen crossing who was not apprehended; a turnback is a person
seen crossing who returned. The file has no sector detail. Columns:
`fiscal_year`, `month`, `date`, `type`, `count`, and `month_complete`
(`FALSE` for May 2026). Gotaways are zero on 40 of the 44 days from
April 6, 2026; no earlier year has a zero day, so read FY2026 gotaways
with care.

``` r
gotaways %>%
  count(fiscal_year, type, wt = count) %>%
  pivot_wider(names_from = type, values_from = n)
#> # A tibble: 8 × 3
#>   fiscal_year gotaway turnback
#>         <int>   <dbl>    <dbl>
#> 1        2019  151466   100400
#> 2        2020  136808   128987
#> 3        2021  387398   175207
#> 4        2022  606131   144700
#> 5        2023  670674   137635
#> 6        2024  250855   101896
#> 7        2025   73355    93211
#> 8        2026    9186    60384
```

## Nicaragua

The monthly figure shows nationwide encounters of Nicaraguans (all CBP
components, Title 8 and Title 42) for the last three fiscal years. The
regular-year figure shows the full monthly series from October 2019. The
yearly figure stacks Border Patrol Title 8 apprehensions (FY2007 on),
Border Patrol Title 42 expulsions, and port-of-entry encounters (both
from FY2020), so the change in what is counted stays visible.

<img src="Figs/encounters.png" alt="" width="4480" /><img src="Figs/regyear_encounters.png" alt="" width="4480" /><img src="Figs/encounters_yearly.png" alt="" width="4480" />
