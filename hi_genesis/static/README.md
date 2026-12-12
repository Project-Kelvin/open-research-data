# Static HI-GENESIS analysis

Run `poetry run python analysis/meta_population_heatmap.py` from this directory
to generate `meta_population_heatmaps.pdf`, with one column for each dataset.
The plots use the fitness generation as the horizontal axis and map each
fitness record's root generation to its `root.csv` meta-population size.
Rows are sorted by their last recorded non-emulator fitness generation (run
numbers are not shown); white
cells are unobserved, not zero or carried-forward values. The panels share the
same generation axis and a discrete colour legend for observed population sizes.
No convergence markers are shown.

Run `poetry run python analysis/final_parameter_distributions.py` to generate
`final_parameter_distributions.pdf`. Each panel compares the 20 recorded final
values per configuration: `Sigma` and `Rejection Rate` in `experiment.txt` (the
latter labelled rejection point). Points represent individual runs; boxes show
the median and interquartile range, with whiskers extending to the most extreme
values within 1.5 interquartile ranges. Repeated identical parameter values for
multiple qualified individuals in one run count only once.
