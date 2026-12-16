# FedScope counts of SI separations

Quarterly counts of separation type SI, Termination or Removal (Discipline/Performance), exported by Mark Richardson from the online tables at www.fedscope.opm.gov. FedScope's downloadable individual-level files leave SI out, so these tables are the only labelled SI counts FWOC has for these years.

| File | Coverage | Exported |
|---|---|---|
| `si_totals_fy_2015_2019_10-10-2022.csv` | October 2014 to September 2019 | October 10, 2022 |
| `si_totals_fy_2020_2024_10-10-2022.csv` | October 2019 to April 2022 | October 10, 2022 |

- **The counts are fixed at the export date.** OPM adds delayed submissions in later releases, so current FWD counts can differ from these, most of all for the latest quarters.
- **The last quarter is incomplete.** The column for April to June 2022 appears to hold April only. Do not use it.
- **Format.** The files are unmodified exports: UTF-16, tab-separated, with fiscal-year quarters in columns.

They support the statement in the User Guide, Coverage: Personnel Actions, that the FOIA data are missing most SI separations. The comparison count is SL in the FWD data minus SK and SL in FedScope's downloadable files. As compared on December 16, 2026, with FWD data through October 2026, the two are equal in all 11 quarters from October 2014 through June 2017. Over the 30 quarters through March 2022 they total 81,399 (FedScope) and 81,335 (FWD), and no quarter differs by more than 5 percent.

`check_si.R` verifies the 11 quarters, the 2015 totals, and the shares of separations missing from the FOIA data by year, NSFTP status and agency. It also reads FedScope's downloadable files, which are not in the repository.
