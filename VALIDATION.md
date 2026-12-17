# Version 2.1 development checks

- PASS: both statistical engines, both original R regression scripts and all frozen data files are byte-identical to the user-verified V2 baseline.
- PASS: independent arithmetic for Barts flow bridge and both-estimand reference information gains.
- PASS: quote/comment-aware delimiter scan for all R source files; UI output references connected by static inspection.
- PENDING: R parsing, V2.1 runtime and actual Shiny browser/ZIP export testing on macOS (no R interpreter available in the development environment).
- PENDING: scientific novelty, external validation, full time-expanded model, calibrated alarms.

The original 45 and 30 scenario suites were confirmed passing by the user for V2. Re-run them along with tests/test_v21_R.R before releasing 2.1 publicly.
