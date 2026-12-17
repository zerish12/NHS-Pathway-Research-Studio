# NHS Waiting List Intelligence Lab — M0
17 December 2026 | Independent research prototype for Dr Muhammad Zahir Khan

## Run on Mac (RStudio)
1. Unzip the bundle to a new folder, preserving the data/ subdirectory.
2. In RStudio open app.R from that folder. Install shiny once if required: install.packages("shiny").
3. Click Run App, or set the working directory to the extracted folder and execute shiny::runApp(".").
No deployment, accounts, or access tokens are required. Data are frozen at the October 2026 release; not live.
R was unavailable in the development workspace: app.R and engine.R have not been executed in R, and UI/runtime validation is outstanding. test_bounds.py is an independent Python oracle, not an R test.

## Real data and checks
Three monthly full extracts Aug–Oct 2026 and three independent new-periods workbooks were downloaded from https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2026-27/; also October incomplete provider workbook. Source URLs are in data/sources.tsv, extract SHA-256 in data/extract_audit.csv. data/provider_bands.csv is a derived provider-level snapshot (not patient-level), retaining the 105 published age bins. Original ZIP/XLSX not bundled; fetch them from the manifest if needed, then run python3 prepare_data.py /path/to/raw_files and python3 crosscheck.py /path/to/raw_files. The crosscheck expects filenames in sources.tsv.
Provider totals C_999 only (do not sum specialty subtotals), non-overlapping parts 1A, 1B, 2, 3; exclude NONC commissioner rows to align with provider workbooks. Part 2A overlaps part 2 and is not counted. Blank auxiliary totals are reconciled against numeric band sums; any excess is preserved as unallocated, never assigned to a band. New totals have no meaningful age bins (stored as zero solely for common schema). Missing part rows are not imputed. Cross-check 1,553 new-period totals and 524 October incomplete totals matched exactly; 34 workbook rows did not have comparable extract rows (32 new-period, 2 incomplete). All 6084 selected provider-part groups passed structural reconciliation. This is not a full independent validation of admitted/nonadmitted counts or other months' stock totals.
925 provider-month transitions had all 5 required counts; 917 had nonzero accounting residual, 8 zero. Residual is net only and cannot infer gross adjustments. Negative residual is not evidence of hidden deterioration. The app does not produce unconditional cohort conclusions or clinical decisions.

## Conditional mathematical baseline
Opening shorter and longer populations S and L. For a prefix t, C_t is cumulative observed completions, A_t cumulative new periods, B_t cumulative user-declared upper allowance of other distinct sources, with unused source capacity carried forward. Only one completion per opening cohort pathway; no repeat completions in this relaxation. These are assumptions, not established real RTT identities. Allowance B is not identified by the stock–flow residual.
Feasibility requires C_t <= S+L+A_t+B_t for each prefix.
At horizon T, L_min=max(0,max_t(C_t-S-A_t-B_t)), L_max=min(L,C_T).
S_min=max(0,max_t(C_t-L-A_t-B_t)), S_max=min(S,C_T).
Rate difference extremal sets are attained by preferentially allocating completions to the opposite opening group then other sources, with the target group last, or the reverse. This count relaxation does not use closing age bins for constraints and therefore is not sharp for the full age-structured NHS pathway problem. Python oracle compared exact enumeration on 8,100 two-period integer scenarios, including infeasible prefixes. It is a check, not a general proof or NHS validation.
Value-of-information tab: hypothetical one-month known opening-cohort completion count O; then long completions are between max(0,O-S) and min(L,O), conditional on O being feasible. Width reduction is an identification-width illustration, not monetary VOI. Do not interpret as causal, clinical equity, patient prioritisation, or legal compliance.
Decision tab labels relative completion proportions under assumptions, with an inconclusive option; it does not establish longitudinal deterioration. Forecasting and sequential error-rate calibration are not implemented.

## Scientific competitor audit — initial, not exhaustive
- IFS (2025), Can the government achieve its 18-week elective waiting time target? https://ifs.org.uk/sites/default/files/2025-03/18%20week%20report%20with%20cover%20pdf.pdf — age-structured stock-flow model already exists.
- NHSRwaitinglist https://nhs-r-community.github.io/NHSRwaitinglist/ — queuing pressure metrics already exist.
- Elzayn et al., Monotone Ecological Inference https://www.cambridge.org/core/journals/political-analysis/article/monotone-ecological-inference/4090B0DA4A8B2ACF493795EDD60AF093 — sharp bounds with aggregate data already exist.
- Montiel Olea et al., Decision Theory for Treatment Choice Problems with Partial Identification https://academic.oup.com/restud/article-abstract/93/6/3981/8488610 — decisions under partial identification already exist.
- NHS England RTT recording and reporting guidance https://www.england.nhs.uk/wp-content/uploads/sites/2/2025/02/Recording-and-reporting-RTT-waiting-times-guidance-v5.0-Feb25.pdf — administrative scope, clock rules and validation must inform a feasible age-transition model.

## Research gates
M1: systematic competitor audit plus NHS data dictionary, scope and reconciliation explanation; validate all parts independently.
M2: age-structured network flow with explicit calendar durations, new starts, completions, transfers, corrections and unknown age; derive defensible gross-adjustment bounds. Prove sharpness or report outer bounds and test against enumerated histories.
M3: multi-period feasible sets and nesting results when information pertains to the same target and assumptions; no guaranteed strict tightening.
M4: sequential monitoring and loss-calibrated three-way decision rules; robust false-alarm and detection study.
M5: value of information across possible additional cross-tabs, robust acquisition policy and cost/loss definitions.
M6: simulation and external validation on linked data if available; empirical provider-level study and reproducibility package.
M7: deploy after R tests, usability and methodological review. No novelty or manuscript acceptance guarantee.
