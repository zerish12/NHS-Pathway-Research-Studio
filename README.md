# NHS Pathway Research Studio 2.1
Dr Muhammad Zahir Khan — independent research prototype, 17 December 2026

## Launch
Unzip into a separate folder; leave V1 and V2 unchanged.
In RStudio, stop any running Shiny server with Esc, then:
```r
setwd("~/Downloads/NHS_Pathway_Research_Studio_V2_1")
needed <- c("shiny","ggplot2","plotly","lpSolve","scales","zip")
missing <- needed[!vapply(needed,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing)
source("tests/test_R.R")       # 45 original reference scenarios
source("tests/test_v2_R.R")    # 30 new reference scenarios and hypothetical queries
source("tests/test_v21_R.R")   # new release helper checks
shiny::runApp(".",launch.browser=TRUE)
```
If an error occurs, capture the exact Console message before continuing.
Default Barts Aug–Oct 2026 is preserved for direct comparison. Conditional analysis is disabled until explicitly enabled. Age optimiser and optional stress/stock/query modules support at most 6 transition months; count models and monitoring support the entire available interval.

## Data
19 consecutive months April 2025–October 2026; 3,462,294 raw rows parsed, 36,993 provider-part records structurally valid, 560 distinct provider codes, 8,023 complete provider-month transitions (7,935 nonzero residuals). Not all providers report every month. C_999, excludes NONC and overlapping Part 2A; no imputation of missing parts or unknown ages. All 6,084 V1 records exactly reproduced. Official archives (including revised 2025 releases) listed in data/sources.tsv and SHA-256 in extract_audit.csv. Independent workbook cross-checks remain for Aug–Oct 2026 only (1,553 new-period and 524 October incomplete matches); other months structurally checked, not independently workbook-validated. Provider code continuity and semantics need further research. This is not a live data feed. Fetch the raw archives from source manifest and run tests/prepare_data.py with raw directory if needed; original files not bundled.

## Version 2.1 changes
- Chronological stock-flow bridge with explicit values, using the latest selected month.
- Count and age-informed query plots and tables display both estimands, absolute width reductions in percentage points and relative reductions in percent (undefined if baseline width is zero).
- Longitudinal decision-margin shading and separate historical interval-width plot; different monthly cohorts are not a calibrated sequential alarm.
- Endpoint labels, consistent query colours, reduced label crowding in age composition, explicit IQR units, complete reset of additional controls.
- Two guided Barts scenarios in Research methods (5% and 10% caps, 50% hypothetical answer).
- 600 DPI PNG and vector PDF downloads for identification, flow bridge, query comparisons and monitoring; bundle also includes width plots.
- Research bundle: all selected controls, selected provider age-band data, peer tables, model inputs, observed/output tables, conditional availability log, figures, R/package versions, data provenance, complete processed-data app snapshot and MD5 integrity manifest. Raw NHS archives are not included.
- To independently re-run available selected-scenario checks after extracting a research export, use the extracted bundle directory as R working directory and run source("verify_bundle.R"). This verifies checksums and available count/age/stock/query scenarios, not every figure or rolling sensitivity result. Inspect export_status.csv for omitted/unavailable components.
- Original V1 and V2 statistical engines are unchanged.
- For 10% Barts example, the age-informed hypothetical opening-stop answer 22,801 leaves the longer-wait stop rate interval unchanged (0–36.4557%) but reduces the rate-difference width from 70.4082 to 56.8684 pp (13.5397 pp, 19.23% relative reduction). For 5%, the selected query is 28,923 and longer-rate width gain is about 3.44 pp.

## Scientific model
See M0_BACKGROUND.md for V1 concepts. Stop age eligibility uses generous closed calendar-day envelopes and allows unknown stop ages. New V2 terminal stock is another set of demands in the same bipartite transportation network. Source capacity can be assigned to a reported clock stop OR terminal stock, never both. Opening-age eligibility for terminal stock uses the exact elapsed calendar duration; new-source maximum age uses the preceding month-end. Extra source ages unrestricted. Unused source capacities are allowed (opening or new may leave the system for other reasons; declared extra capacities need not be utilised). Intermediate closing stocks are NOT imposed. Thus the terminal extension is still a relaxation, not a full NHS path history; terminal-stock bounds are sharp only for that network, conditional on its assumptions. Integral margins imply an integral optimum for the ordinary transportation network. Infeasibility or solver failure is reported, never silently repaired.

Age-informed query asks for hypothetical total clock stops from the opening cohort. The ordinary network provides feasible query extremes by optimisation. A separate exact query equality is added and solved by continuous LP; resulting interval is an **outer bound**, not certified integer-sharp. Neither answer nor transfers are observed. No probability distribution, financial value, causal effect or clinical interpretation is claimed. Query extremes and gain at a selected hypothetical answer are not expected value of information. Rolling monitoring compares distinct opening cohorts and is not calibrated for sequential error rates.

## Validation
V1 user runtime and 45-case R reference suite passed on Mac; original engine unchanged. V2 data structure and original 6,084 records independently checked. Python/SciPy V2 reference checked a constructed stock-tightening example and 30 real provider/model/cap scenarios with nesting and hypothetical query consistency. Complete reference CSV is in tests/v2_reference.csv. The user reported both V2 R comparison suites passing on macOS (45 original and 30 newer scenarios). V2 export independently checked against archived hashes, count formulas, and stored independent SciPy reference results. V2.1 engines and frozen data are identical to V2. New R helper tests and bundle verifier are provided, but V2.1 R runtime, browser rendering and actual ZIP generation still require Mac testing: R is unavailable in this development workspace. Static checks are not a substitute for R execution.

## Remaining research
Comprehensive mathematical competitor audit, independently validated gross-adjustment bounds, full time-expanded intermediate stock constraints, uncertainty-aware calibrated sequential decision rules, optimal multi-query information acquisition with costs, multi-year/provider continuity audit and linked-data external validation. No claim of methodological novelty or journal acceptance. Research software, not NHS endorsed or approved for clinical decisions.

## Data provenance and attribution

The application uses published NHS England
referral-to-treatment aggregate statistics.

See [Data Attribution and Licensing](DATA_ATTRIBUTION.md)
for source information, licensing conditions and
research-use limitations.


## Licensing

Original research software:
[MIT License](LICENSE).

See [LICENSING.md](LICENSING.md) for licensing scope
and [DATA_ATTRIBUTION.md](DATA_ATTRIBUTION.md)
for NHS England data attribution.

## Citation

See [CITATION.cff](CITATION.cff) for academic citation
information.
