# TECmakeR

Produce, complete and validate the Eurostat "International Trade in Goods - Trade by Enterprise Characteristics" (DSD: ITGS_TEC) statistic in R.

The package works from a base table of strictly positive integer values in base units, at the enterprise x flow x country x product level, and generates the breakdown tables (B1, B2, ..., B11) while filling the required combinations that are missing with zeros. It also validates the datasets against the Eurostat rules and applies secondary confidentiality.

The Eurostat requirements for each breakdown (code lists, which variables are detailed in which breakdown, activity aggregates, priorities for secondary confidentiality) are read from the Data Structure Definition (DSD) Matrix, as well as from the other files that Eurostat delivers to reporting countries through the CIRCABC platform. The package heavily relies on consistent formatting and syntax of these files, which Eurostat updates each year: 
* ITGS_TEC_DSD_Matrix
* Validation_rules
* Inter_dataset_consistency

Requires dplyr >= 1.2.0.

## Workflow

```r
library(TECmakeR)
setup <- tec_setup("path/to/this_year/ITGS_TEC_DSD_Matrix.xlsx", year = 2025, sending_country = "CH")

bd    <- build_breakdowns(base, setup,                     # B1 ... B11
                          conf_status  = function(cells) ifelse(cells$ENT < 4, "C", "F"),  # your own rule
                          obs_status   = function(cells) "A",
                          embargo_time = function(cells) NA)
fill  <- fill_combinations(bd, setup)                      # fill$filled, fill$added
res   <- run_validation_pipeline(fill$filled, setup,
                                 rules_file   = "path/to/this_year/Validation_rules.xlsx",
                                 overlap_file = "path/to/this_year/Inter_dataset_consistency.xlsx")
save_results(res, "results/")
```

* All Eurostat files are passed with their exact path by the user; nothing is searched automatically in the drive.

* If no cell in any dataset has `CONF_STATUS = "C"`, `run_validation_pipeline()` warns that no secondary confidentiality was applied.

* The rows of every dataset are generated from the Matrix (all combinations of the codes it lists for the breakdown) and sorted by the dimensions of the DSD in DSD order, each dimension in the order of its code sheet. Trade population `PI` with indicator `TRDR` in B11 is optional: the rows the country provides are kept, none is added.

* The output files follow the Eurostat rules for file transmission (SDMX-CSV, SDMX v1 compliant): header row starting with `DATAFLOW`, columns in the order of the DSD, semicolon as field separator, CRLF as record separator, UTF-8, no quotes.

## Observation attributes (CONF_STATUS, OBS_STATUS, EMBARGO_TIME)

The three attributes are set per cell by independent rules given to `build_breakdowns()`: `conf_status`, `obs_status` and `embargo_time`. Each rule is a function that receives the table of cells (the dimensions of the breakdown plus `ENT` and `STAT_VAL`, and `TRDR` in B11) and returns one value per row. The rules are national choices, so the package has no rule of its own: by default every cell is free (`F`), has status `A` and no embargo. `embargo_time` may return a time stamp `"YYYY-MM-DDTHH:MM:SS"`, a `Date` or a `POSIXct`; the datasets always carry the Matrix format. All values are checked against the Matrix.

The rules act on cells, not on single observations: the indicators of a cell (ENT, STAT_VAL, and TRDR in B11) with identical dimensions form a pair and always get the same attributes. Different `OBS_STATUS`, `CONF_STATUS` or `EMBARGO_TIME` for the indicators of one cell are not possible. Combinations added by `fill_combinations()` always get `CONF_STATUS = "F"` and `OBS_VALUE = 0`; their `obs_status` and `embargo_time` are rules of that function, in the same form (they see the added cells with `ENT` and `STAT_VAL` equal to 0).

Users can also pass a naive function that always returns a specific value, e.g. `function(cells) "A"`

## Base table contract

One row per _enterprise_ x _flow_ x _country_ x _product_, with the value `STAT_VAL` (strictly positive integers in base units), and exactly these columns (capitalized variables are final Eurostat concepts):
`legalunit_id, enterprise_id, activity_3d (section letter + 3 digits, or _U), NUMBER_EMPL, TYPE_CONTROL,
EXPORTS_INTENSITY, TYPE_TRADER, TRADE_POPULATION, is_BRM (logical indicator for enterprises with missing business register
characteristics as defined in compilers manual), FLOW,
country_isoalpha2 (partner), PRODUCT, STAT_VAL`.

* `legalunit_id` and `enterprise_id`: in the ITGS context the traders are legal units, and an enterprise is made of one or more legal units
  (compilers' manual, paras 106-107). The package counts the distinct `legalunit_id` as the number of traders (`TRDR`, B11) and the
  distinct `enterprise_id` as the number of enterprises (`ENT`). The two columns may hold the same values (an enterprise of one legal unit), but a
  legal unit must belong to exactly one enterprise (`check_base_table()` stops otherwise). Private individuals (`PI`) and non-resident traders (`NRT`)
  are only counted as traders, and unknown traders (`_U`) are only summed in B11, so `enterprise_id` may be missing for `PI`, `NRT` and `_U`, and
  `legalunit_id` for `_U`; every other population needs both. Each `PI` and `NRT` trader needs a `legalunit_id` with a suffix specific to the individual
  trader (e.g. `PI_<suffix>`, `NRT_<suffix>`), otherwise they would be counted as one trader. Internally the package sets the `enterprise_id` of `PI` and `NRT` to their
  `legalunit_id`, and both ids of `_U` to the placeholder `UNKNOWN`, so these rows never carry a missing value into the breakdowns.
  Where a breakdown has both indicators, `TRDR` cannot be below `ENT`; if it is, the package warns that this is suspicious.
* `STAT_VAL` must be positive integers (no decimals, no negatives, no zeros) in base units (e.g. USD, not millions of USD): the datasets are reported with `DECIMALS = 0` and `UNIT_MULT = 0`, which the package cannot verify for the unit.
* No missing values: `check_base_table()` only checks and never modifies, so any `NA` is an error. Unknown values must be `_U`.
  The helpers below set `NA` to `_U` with a warning stating how many values were set.
* All other coded columns must use codes of the Matrix.
* The partner `country_isoalpha2` must be a code of the table of partner countries of the package (`data-raw/counterpart_areas.csv`, from the Eurostat geonomenclature): the 249 officially assigned ISO 3166-1 alpha-2 codes, the reserved `IC` (Canary Islands, counted with Spain) and `UK` (counted as `GB`), `EL` (Greece, counted as `GR`), the user-defined codes `XC`, `XI`, `XK`, `XL`, `XS`, `XU`, and the special codes `QP`, `QR`, `QS`, `QV`, `QW`, `QY` and `QZ`. The package stops on any other code, because every trade must be assigned to a recognised country (there is no `_U` for COUNTERPART_AREA): double-check your codes, and contact the package maintainer if you suspect a mistake in the table. Territories without a code of their own count with their country (`GP` with `FR`). The codes `QQ`, `QU`, `QX` and `EA` also stop the package: the institute has to allocate this trade to the most relevant partner area before, recoding `QQ` to `QR` (intra-EU) or `QS` (extra-EU), `QU` to `QV` or `QW`, `QX` to `QY` or `QZ`, and `EA` (Ceuta and Melilla) to `XC` or `XL`.
* The package derives the regional area of the partner, intra-EU (`B00`) or extra-EU (`D0`) and `W1` from the partner, so they are not part of the base table (see "Partner countries" below).
* `NUMBER_PARTNERS` is not part of the base table either: the package counts the distinct partners of each enterprise (`enterprise_id`) by flow and by counterpart (`W1`, `B00` and `D0`; EFTA&CC countries only `W1`), following the compilers' manual (unknown partners of intra-EU trade count as one partner, those of extra-EU trade as another).
* activity_3d must be valid for the NACE revision of the year (Rev. 2 up to 2024, Rev. 2.1 from 2025).
* PRODUCT must be valid for the CPA version of the year (CPA 2.1 up to 2024, CPA 2.2 from 2025).
* `tec_setup()` stops if the Matrix is not the one of the year: it reads the NACE revision and the CPA version from the Overview sheet and compares them with the year.
* Helpers to create the variables from raw data: `number_empl_from_employees()`,
  `exports_intensity_from_values()`, `type_trader_from_flows()`,
  `trade_population()`, `add_section_letter()` (adds the section letter of NACE or CPA codes), `product_from_cpa()` (CPA division to the PRODUCT code of the Matrix: use it where you create PRODUCT, so the base table keeps the final codes).

## Partner countries

`data-raw/counterpart_areas.csv` (built into `sysdata.rda`) lists every accepted partner code (`iso_alpha2`, unique) with
the code it counts as (`geonom_code`), its regional area, its EU membership (`eu_from`, `eu_to`) and the `source` of the code
(ISO 3166-1 alpha-2 officially assigned or exceptionally reserved codes, or the user-assigned codes of the Eurostat
geonomenclature, 2025 edition). A trade counts for the partner (`geonom_code`; a territory without a code of its own counts
with its country, e.g. `GP` with `FR`), its regional area (B3 and B4), intra-EU (`B00`) or extra-EU (`D0`), and `W1`.

* **Area `E0`**: the table lists `E0` (Europe as a whole) for every European country, EU member or not. `E0` is not a Matrix code and
  never appears in a dataset: for the reference year the package assigns `G4` (European countries excluding the EU) to the countries
  that are not EU members that year, and no regional area to the EU member states. The other areas (`F4`, `F1XF4`, `A5`, `A2`, `A7`,
  `S3`, `S6`, `O2`) are used as listed.
* **EU membership by year**: a country is a member for the whole reference year if it joined up to that year and did not leave in it.
  The United Kingdom is therefore in `B00` up to 2019 and, from 2020, in `D0` and `G4`; Croatia is in `B00` from 2013. This is the
  composition of the `B00` validation rules of Eurostat.
* **Unknown partners**: `QR`, `QV`, `QY` count as `B09` (unknown intra-EU, part of `B00`) and `QP`, `QS`, `QW`, `QZ` as `D09`
  (unknown extra-EU, part of `D0`). `QQ`, `QU`, `QX` and `EA` have no `geonom_code` and stop the package; `recode_to` says what to use.

## Notes

* Reporting country: reporting group (`MS` or `EFTA&CC`) and currency come from `reporting_countries_table()`
  (source: `data-raw/reporting_countries.csv`; please check it, rebuild with `data-raw/build_sysdata.R`).
  Where the Matrix marks COUNTERPART_AREA as partly used (`%`), member states report W1, B00 and D0,
  EFTA&CC countries only W1 (fixed).
* Tests: `testthat::test_local()`.

## Contents of the package

R code (`R/`):
* `TECmakeR-package.R`: package header.
* `setup.R`: `tec_setup()` (year, country and the Matrix) and its print method.
* `countries.R`: reporter info (reporting group MS or EFTA&CC, currency) and the table of reporting countries.
* `matrix.R`: reads the Eurostat Matrix workbook (allowed codes, layout) and checks its countries and currencies against the internal tables.
* `variables.R`: derived variables (class bands, type trader, trade population BR/PI/NCL, `is_BRM`).
* `section.R`: `add_section_letter()`, the section letter of NACE and CPA codes (shared by `activity_3d` and `product_from_cpa()`).
* `nace.R`: NACE structure and the list of valid groups.
* `cpa.R`: `product_from_cpa()`, from CPA division to the PRODUCT code of the Matrix.
* `activity.R`: activity aggregates and mapping (3-digit up to the aggregates).
* `checks.R`: `check_base_table()`, the input checks on the base table.
* `partners.R`: table of partner countries (areas, EU membership, special codes), counterpart codes and `NUMBER_PARTNERS`.
* `rows.R`: row generator (rows, DSD dimension order, DATAFLOW) used by `fill_combinations()`.
* `breakdowns.R`: `build_breakdowns()` and one function per table (`.tec_B1` to `.tec_B11`).
* `fill.R`: generates the rows required by the Matrix, adds the missing combinations (zeros) and writes the fill report.
* `priority.R`: priority tiers for secondary confidentiality (generic, activity, and the combined `.build_priority()`).
* `engine.R`: rulebook reading and rule compilation; validation (`.run_validation()`, `.run_rule()`, `.check_ct()`); CONF constraints and the secondary step (`.fix_secondary_confidentiality()`, including the cleanup of redundant flags); overlap and propagation checks; dataset order.
* `pipeline.R`: `run_validation_pipeline()` and saving the results and datasets.
* `sysdata.rda`: internal data (NACE and CPA structure, partner countries, reporting countries). Do not edit it by hand: change the CSVs in `data-raw/` and run `Rscript data-raw/build_sysdata.R` from the package root.

Other folders:
* `data-raw/`: source tables for `sysdata.rda` and the script that builds it (not part of the installed package).
* `tests/`: tests of the package's behaviour.
* `man/`: R documentation files.
* `renv/`, `renv.lock`: package versions used (restore with `renv::restore()`); not part of the installed package.
