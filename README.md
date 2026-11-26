
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Migrants (USBC)

U.S. Border Patrol apprehensions by citizenship, sector, and fiscal
year, plus monthly CBP encounters. Fiscal year runs from October of one
calendar year through September 30 of the next.

## Pipeline

1.  `00_download_data.R` downloads the public CBP files listed in its
    registry into `Data/raw/cbp/`. It skips files that already exist.
2.  `00_extract_data.R` builds the three datasets below and checks them
    against the totals printed in each source. It stops if CBP revises a
    file and a check no longer holds.
3.  `01_nicaragua.R` draws the Nicaragua figures in `Figs/`.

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

### `Data/clean/encounters_monthly_fy2020_fy2027.rds`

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

## Nicaragua

Nationwide encounters of Nicaraguans, all components, Title 8 and Title
42. The yearly figure uses the apprehensions panel for FY2007 to FY2019.

<img src="Figs/encounters.png" alt="" width="4480" /><img src="Figs/regyear_encounters.png" alt="" width="4480" /><img src="Figs/encounters_yearly.png" alt="" width="4480" />
