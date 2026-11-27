# TECmakeR

Produce, complete and validate the Eurostat ITGS_TEC datasets (B1 - B11) from an
enterprise-level base table. Everything that changes from year to year (code lists, which
variable is detailed in which breakdown, activity aggregates, priorities for secondary
confidentiality) is read from the DSD Matrix that Eurostat delivers.

Requires dplyr >= 1.2.0.

## Workflow

```r
library(TECmakeR)
setup <- tec_setup("path/to/ITGS_TEC_DSD_Matrix.xlsx", year = 2025, sending_country = "CH",
                   template_file = "path/to/one_template.csv")

base  <- check_base_table(base, setup$codes, 2025)         # strict contract, see below
bd    <- build_breakdowns(base, setup)                     # B1 ... B11
fill  <- fill_combinations(bd, c("path/to/template_B1.csv", "path/to/template_B2.csv"),   # all 11 files
                           setup)                          # fill$filled, fill$added
res   <- run_validation_pipeline(fill$filled, setup,
                                 rules_file   = "path/to/Validation_rules.xlsx",
                                 overlap_file = "path/to/Inter_dataset_consistency.xlsx")
save_results(res, "results/3_after_validations")
```

All Eurostat files are passed with their exact path; nothing is searched automatically. The
breakdown of a template is read from its `TABLE_IDENTIFIER` column.

## Base table contract

One row per enterprise x flow x country x product with exactly these columns (final Eurostat codes):
`entid, ACTIVITY_3D (section letter + 3 digits, or _U), NUMBER_EMPL, TYPE_CONTROL,
EXPORTS_INTENSITY, TYPE_TRADER, NUMBER_PARTNERS, TRADE_POPULATION, is_BRM, FLOW,
country_isoalpha2, geo_area, eco_area, PRODUCT, CHF_VALUE`.

* Trader id (`entid`) of private individuals / non-resident traders / missing ids must make the
  number of distinct `entid` equal the number of traders (e.g. `PI_<postcode>`, `NRT_<postcode>`, `U_<postcode>`: one trader per postcode and population).
* Missing values in ACTIVITY_3D, NUMBER_EMPL, TYPE_CONTROL, EXPORTS_INTENSITY, NUMBER_PARTNERS
  become `_U` with a warning stating the number of observations; elsewhere they are an error.
* ACTIVITY_3D must be valid for the NACE revision of the year (Rev. 2 up to 2024, Rev. 2.1 from 2025).
* Helpers to create the variables from raw data: `number_empl_from_employees()`,
  `number_partners_from_count()`, `exports_intensity_from_values()`, `type_trader_from_flows()`,
  `trade_population()`, `add_nace_section()`.

## Notes

* Reporting country: group (`MS` or `EFTA&CC`) and currency come from `reporting_countries_table()`
  (source: `data-raw/reporting_countries.csv`; please check it, rebuild with `data-raw/build_sysdata.R`).
  Where the Matrix marks COUNTERPART_AREA as partly used (`%`), member states report W1, B00 and D0,
  EFTA&CC countries only W1 (fixed).
* Equivalence with the previous scripts on synthetic data: `data-raw/equiv_breakdowns.R`.
* Tests: `devtools::test()`.
