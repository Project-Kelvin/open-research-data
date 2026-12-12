# Meta-individual convergence

Run `poetry run plot-km` from this directory to generate `km_plot.pdf` at
3.5-inch single-column width. The Kaplan-Meier curves use `aggregation.csv`,
with non-converged runs right-censored at their recorded generation and shaded
95% confidence intervals.

Run `poetry run analyse` to regenerate the summaries. Mean generations, time,
and hypervolume use 95% BCa bootstrap bounds with 10,000 resamples and seed 42;
the former symmetric `ci_*` half-width columns are omitted. Generations
intervals are `N/A (0% converged)` when no runs converge. Otherwise they
include recorded generation caps for non-converged runs and are not
censoring-adjusted. These summary intervals differ from the Kaplan-Meier
confidence bands.
