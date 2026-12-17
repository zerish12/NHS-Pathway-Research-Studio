# NHS Pathway Research Studio

## Research question

Can publicly available aggregate NHS waiting-list
statistics establish the relative progression of
original longer-waiting and shorter-waiting pathways,
or must the evidence remain inconclusive?

## Statistical framework

- Stock-flow accounting and residual auditing.
- Partial identification of opening-cohort outcomes.
- Multi-period count constraints.
- Clock-age eligibility optimisation.
- Terminal-stock constrained relaxation.
- Sensitivity analysis under unobserved sources.
- Three-way analytical decision rules.
- Longitudinal identification-width monitoring.
- Hypothetical aggregate information acquisition.

## Computational verification

The local R implementation has passed:

- Independent SciPy-reference comparisons on 45 scenarios.
- V2 reference comparisons on 30 model/cap scenarios
  and conditional queries.
- V2.1 waterfall accounting and both-estimand
  information-gain checks.

A selected-scenario exported research bundle has
also passed its 61-file MD5 manifest verification
and available numerical reproduction checks.

## Limitations

This is independent research software.

It is not endorsed by NHS England and must not
be used for clinical or operational decisions.

Identification intervals are conditional on the
specified model and assumptions. They are not
statistical confidence intervals.

Research originality, external validity and
clinical utility remain to be established.

## Author

Dr Muhammad Zahir Khan
ORCID: 0009-0005-7645-8960
