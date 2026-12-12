# Hyperparameter analysis

Run `poetry run analyse` in this directory to generate `cx.csv`,
`dom_thresh.csv`, and `mutation.csv` from the corresponding run directories.
Mean generations and time use 95% BCa bootstrap bounds with 10,000 resamples
and seed 42. The former symmetric `ci_*` half-width columns are omitted
because bootstrap intervals can be asymmetric. The generations interval is
`N/A (0% converged)` when no runs converge; otherwise it includes recorded
generation caps for non-converged runs and is not censoring-adjusted.
