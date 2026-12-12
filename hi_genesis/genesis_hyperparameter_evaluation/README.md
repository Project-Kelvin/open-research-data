# GENESIS hyperparameter evaluation

Generate the single-column Milan hyperparameter Kaplan-Meier figure:

```sh
cd experiments/hi_genesis/genesis_hyperparameter_evaluation
poetry install
poetry run hyperparameter-km
```

The script reads the run-level `aggregation.csv` files in this directory and
writes `hyperparameter_km.pdf` and `hyperparameter_km.png` here. Columns are Milan A
(easy), B (hard), and C (hardest); rows are rejection point and sigma. Curves
show the proportion not yet converged with 95% confidence intervals.
Non-converged runs are right-censored at their recorded generation.
Rejection point panels use a linear generation axis. Sigma panels use a
symmetric logarithmic axis (linear from 0 to 1 generation) to separate early
convergence while retaining the full 0-100 generation range.

The six experiment analyses report 95% BCa bootstrap bounds for mean
generations, time, and hypervolume using 10,000 resamples and seed 42.
Their summary CSVs omit the former symmetric `ci_*` half-width columns.
For groups with no converged runs, the generations interval is
`N/A (0% converged)`. Other generation intervals include recorded caps for
non-converged runs and are not adjusted for censoring. The figure's
Kaplan-Meier confidence intervals are separate from these summary intervals.
