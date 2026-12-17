# TECmakeR

Produce, complete and validate the Eurostat "International Trade in Goods - Trade by Enterprise Characteristics" (DSD: ITGS_TEC) statistic in R.

The package works from a user-supplied base table at the legal-unit x flow x country x product level, and generates all breakdown tables (B1, B2, ..., B11). The package also validates the datasets against the Eurostat rules, which includes filling in the missing combinations and applying secondary confidentiality.

The Eurostat requirements for each breakdown (code lists, which variables are detailed in which breakdown, activity aggregates, etc.) are read from the Data Structure Definition (DSD) Matrix, as well as from the other files that Eurostat updates and delivers yearly to reporting countries through the CIRCABC platform. As a consequence, the package heavily relies on consistent formatting and syntax of these files:
* ITGS_TEC_DSD_Matrix
* Validation_rules
* Inter_dataset_consistency

The package was built to produce the TEC breakdowns in the structure valid from 2025 (DSD Matrix 2.0, NACE Rev. 2.1, CPA 2.2, dataflows `COMEXT_TEC2B*_A`). Years up to 2024 are supported by the same code (NACE Rev. 2, CPA 2.1, dataflows `COMEXT_TECB*_A`), but the package may or may not work for formats before 2022, as they were not tested.

Requires dplyr >= 1.2.0.

## Workflow

```r
library(TECmakeR)
setup <- tec_setup("path/to/this_year/ITGS_TEC_DSD_Matrix.xlsx", year = 2025, sending_country = "CH")

# Build breakdowns (B1 to B11)
bd <- build_breakdowns(base, setup,
                       conf_status  = function(cells) ifelse(cells$ENT < 4, "C", "F"),  # your own rule
                       obs_status   = function(cells) "A",
                       embargo_time = function(cells) NA)

# Fill missing combinations and write report
fill <- fill_combinations(bd, setup)
write_fill_report(fill$added, "results/added_combinations.log")

# Run validation pipeline and write report
res <- run_validation_pipeline(fill$filled, setup,
                               rules_file   = "path/to/this_year/Validation_rules.xlsx",
                               overlap_file = "path/to/this_year/Inter_dataset_consistency.xlsx")
write_confidentiality_log(res$log, "results/secondary_confidentiality_log.csv")

# Save final results (also works for bd/fill$filled and format can be "Rdata")
save_datasets(res$datasets, "results/", format = "csv")

```

* All Eurostat files are passed with their exact path by the user; nothing is searched automatically in the drive.

* If no cell in any dataset has `CONF_STATUS = "C"`, `run_validation_pipeline()` warns that no secondary confidentiality was applied.

* The rows of every dataset are generated from the Matrix (all combinations of the codes it lists for the breakdown) and sorted by the dimensions of the DSD in DSD order, each dimension in the order of its code sheet. Trade population `PI` with indicator `TRDR` in B11 is optional: the rows the country provides are kept, none is added.

* The output files follow the Eurostat rules for file transmission (SDMX-CSV, SDMX v1 compliant): header row starting with `DATAFLOW`, columns in the order of the DSD, semicolon as field separator, CRLF as record separator, UTF-8, no quotes.

## Observation attributes (CONF_STATUS, OBS_STATUS, EMBARGO_TIME)

The three attributes are set per cell by independent rules given to `build_breakdowns()`: `conf_status`, `obs_status` and `embargo_time`. Each rule is a function that receives the table of cells (the dimensions of the breakdown plus `ENT` and `STAT_VAL`, and `TRDR` in B11) and returns one value per row. The rules are national choices, so the package has no rule of its own: by default every cell is free (`F`), has status `A` and no embargo. `embargo_time` may return a time stamp `"YYYY-MM-DDTHH:MM:SS"`, a `Date` or a `POSIXct`; the datasets always carry the Matrix format. All values are checked against the Matrix.

The rules act on cells, not on single observations: the indicators of a cell (ENT, STAT_VAL, and TRDR in B11) with identical dimensions form a pair and always get the same attributes. Different `OBS_STATUS`, `CONF_STATUS` or `EMBARGO_TIME` for the indicators of one cell are not possible. Combinations added by `fill_combinations()` always get `CONF_STATUS = "F"` and `OBS_VALUE = 0`.

Users can also pass a naive function that always returns a specific value, e.g. `function(cells) "A"`.

## Base table contract

One row per _legal unit_ x _flow_ x _country_ x _product_, with columns named exactly as follows:
* **Identifying variables expected:**
  * `legalunit_id`
  * `FLOW`
  * `country_isoalpha2`
  * `PRODUCT`
* **Enterprise level variables expected:**
  * `enterprise_id`
  * `activity_3d`
  * `NUMBER_EMPL`
  * `TYPE_CONTROL`
  * `EXPORTS_INTENSITY`
  * `TYPE_TRADER`
  * `TRADE_POPULATION`
  * `is_BRM`
* **Value variable expected:**
  * `STAT_VAL`
  
More details about the columns:
* Uppercase variables are final Eurostat concepts, as defined in the compilers manual. No codes outside of those declared in the DSD Matrix will be accepted (importantly, for `PRODUCT` the CPA codes must be consistent with the version valid in the specified year: CPA 2.1 up to 2024, CPA 2.2 from 2025). No missing values are allowed: `check_base_table()` only checks and never modifies, so any `NA` is an error. Unknown values must be defined as `_U`. The helpers provided by the package (see below) will set `NA` to `_U` with a warning stating how many values were set.
* `STAT_VAL` must be positive integers (no decimals, no negatives, no zeros) in base units (e.g. EUR, not millions of EUR): the datasets are reported with `DECIMALS = 0` and `UNIT_MULT = 0`, which the package cannot verify for the unit.
* `legalunit_id` and `enterprise_id`: traders are legal units, and an enterprise is made of one or more legal units. The distinct `legalunit_id` are counted as `TRDR` (B11) and the distinct `enterprise_id` as `ENT`. The two columns may hold the same values, but a legal unit must belong to exactly one enterprise, and the firm variables must have one value per `enterprise_id` (`check_base_table()` stops otherwise). See [Legal units and enterprises](#legal-units-and-enterprises) for more details on missing ids and pseudo traders.
* `country_isoalpha2` must be a code of the table of partner countries of the package (any other code stops the package, as there is no `_U` for `COUNTERPART_AREA`), and `QQ`, `QU`, `QX` and `EA` must be recoded before. See [Partner countries](#partner-countries) for further details.
* `activity_3d` must be the enterprises' NACE group (section letter + 3 number digits, or `_U`) and must be consistent with the NACE revision valid in the specified year (Rev. 2 up to 2024, Rev. 2.1 from 2025).
* `is_BRM` must be a logical indicator at the enterprise level, taking the value `TRUE` for enterprises with missing business register characteristics as defined in compilers' manual.
* The concepts not listed here are generated automatically within the package (e.g. `ACTIVITY`, `COUNTERPART_AREA`, `NUMBER_PARTNERS`, `TOP_ENTERPRISES`).

There are some helper functions provided by the package to generate some of the Eurostat concepts from raw data:
| Helper                            |   | Generates...                            |
|:----------------------------------|:--|:----------------------------------------|
| `number_empl_from_employees()`    | → | `NUMBER_EMPL`                           |
| `exports_intensity_from_values()` | → | `EXPORTS_INTENSITY`                     |
| `type_trader_from_flows()`        | → | `TYPE_TRADER`                           |
| `trade_population()`              | → | `TRADE_POPULATION` & `is_BRM`           |
| `product_from_cpa()`              | → | `PRODUCT`                               |
| _`add_section_letter()`_          | → | _Useful for `PRODUCT` or `activity_3d`_ |

## Legal units and enterprises

* **Missing ids**: private individuals (`PI`) and non-resident traders (`NRT`) are only counted as traders, and unknown traders (`_U`) are only summed in B11. So `enterprise_id` may be missing for `PI`, `NRT` and `_U`, and `legalunit_id` for `_U`; every other population needs both (though they are allowed to be identical).
* **Pseudo traders**: each `PI` and `NRT` trader needs a `legalunit_id` with a suffix specific to the individual trader (e.g. `PI_<suffix>`, `NRT_<suffix>`), otherwise they would be counted as one single trader.
* **Internal handling**: the package sets the `enterprise_id` of `PI` and `NRT` to their `legalunit_id`, and both ids of `_U` to the placeholder `UNKNOWN`, so these rows never carry a missing value into the breakdowns.
* **`TRDR` and `ENT`**: in B11, `TRDR` count should never be below the `ENT` one for the same population. If it is, the package warns that this is suspicious (no error).

## Partner countries

`data-raw/counterpart_areas.csv` lists every accepted partner code (`iso_alpha2`, unique). The package then builds `COUNTERPART_AREA` based on the assigned `geonom_code`. Based on the specific breakdown, the same trade may count for the partner (`geonom_code`), its regional area (`G4`, `F4`, `F1XF4`, `A5`, `A2`, `A7`, `S3`, `S6`, `O2`), intra-EU (`B00`) or extra-EU (`D0`), and `W1`.
* **Reassignment**: as the package moves from `iso_alpha2` to `geonom_code` it reassigns and/or combines a few territories based on Eurostat's Geonomenclature, e.g. Guadeloupe (`GP`) with France (`FR`).
* **Area `E0`**: the table lists `E0` (Europe as a whole) for every European country, EU member or not. `E0` is not a Matrix code and
  never appears in a dataset: for the reference year the package assigns `G4` ("European countries excluding the EU") to the countries
  that are not EU members that year, and no regional area to the EU member states. The other regional areas are used as listed.
* **EU membership by year**: a country is a member for the whole reference year if it joined up to that year and did not leave in it.
  The United Kingdom is therefore in `B00` up to 2019 and, from 2020, in `D0` and `G4`; Croatia is in `B00` from 2013. This assignment reflects the `B00` validation rules of Eurostat.
* **Unknown partners**: `QR`, `QV`, `QY` are merged into `B09` (unknown intra-EU, part of `B00`) and `QP`, `QS`, `QW`, `QZ` into `D09`
  (unknown extra-EU, part of `D0`).
* **Codes to recode before**: `QQ`, `QU`, `QX` and `EA` are recognised but have no `geonom_code`, so they stop the package: the
  institute has to allocate this trade to the most relevant partner area before. The column `recode_to` of the table says how:
  `QQ` to `QR` (intra-EU) or `QS` (extra-EU), `QU` to `QV` or `QW`, `QX` to `QY` or `QZ`, and `EA` (Ceuta and Melilla) to `XC` or `XL`.

## Contribution

Alongside the files delivered yearly by Eurostat, the package relies on a few tables in `data-raw/` that are the ground truth for the package. They are built into `sysdata.rda` with `Rscript data-raw/build_sysdata.R` (from the package root):

* `nace_structure.csv`: NACE sections, divisions and groups by revision.
* `cpa_structure.csv`: CPA sections and divisions by version.
* `counterpart_areas.csv`: partner countries (codes, regional areas, EU membership by year, recoding rules).
* `reporting_countries.csv`: reporting countries (reporting group `MS` or `EFTA&CC`, currency, euro adoption).

If you notice something wrong or outdated in any of these tables (e.g. a changed EU membership, a new currency, a new code in a classification), please report it as an [issue on GitHub](https://github.com/mivazq/TECmakeR/issues) so it can be fixed.

## Contents of the package

R code (`R/`):
* `TECmakeR-package.R`: package header.
* `setup.R`: `tec_setup()` (year, country and the Matrix) and its print method.
* `countries.R`: reporter info (reporting group MS or EFTA&CC, currency).
* `matrix.R`: reads the Eurostat Matrix workbook (allowed codes, layout) and checks its countries and currencies against the internal tables.
* `variables.R`: derived variables (class bands, type trader, trade population BR/PI/NCL, `is_BRM`).
* `section.R`: `add_section_letter()`, the section letter of NACE and CPA codes (shared by `activity_3d` and `product_from_cpa()`).
* `nace.R`: NACE structure and the list of valid groups.
* `cpa.R`: `product_from_cpa()`, from CPA division to the `PRODUCT` code of the Matrix.
* `activity.R`: activity aggregates and mapping (3-digit up to the aggregates).
* `checks.R`: `check_base_table()`, the input checks on the base table.
* `partners.R`: table of partner countries (areas, EU membership, special codes), counterpart codes and `NUMBER_PARTNERS`.
* `rows.R`: row generator (rows, DSD dimension order, `DATAFLOW`) used by `fill_combinations()`.
* `breakdowns.R`: `build_breakdowns()` and one function per table.
* `fill.R`: generates the rows required by the Matrix, adds the missing combinations (zeros) and writes the fill report.
* `priority.R`: priority tiers for secondary confidentiality.
* `rulebook.R`, `rules.R`, `validation.R`: reading and compilation of the Eurostat rules, and validation of the datasets.
* `secondary_confidentiality.R`: secondary confidentiality (including the cleanup of redundant flags).
* `overlaps.R`: overlap and propagation checks between datasets.
* `pipeline.R`: `run_validation_pipeline()`, `save_datasets()` and `write_confidentiality_log()`.
* `sysdata.rda`: internal data (NACE and CPA structure, partner countries, reporting countries).

Other folders:
* `data-raw/`: source tables for `sysdata.rda` and the script that builds it (not part of the installed package).
* `tests/`: tests of the package's behaviour.
* `man/`: R documentation files.
* `renv/`, `renv.lock`: package versions used (restore with `renv::restore()`); not part of the installed package.
