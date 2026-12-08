# Missing data in static and dynamic Bayesian networks (MIMIC-IV)

Sources and references: https://gist.github.com/LoWoop2003/b6d19df4c8932934341a862e75210d65

## Data access
- **Demo data (open):** MIMIC-IV Clinical Database Demo v2.2 – https://physionet.org/content/mimic-iv-demo/2.2/
- **Full data (restricted):** MIMIC-IV v3.1 – https://physionet.org/content/mimiciv/3.1/
  Requires a credentialed PhysioNet account, CITI "Data or Specimens Only Research" training and signing the data use agreement.

No data are included in this repository. Only Sarene Mun and Louisa Woop had credentialed access and ran the pipeline on the full data; Timon Münster and Florian Staaden worked with aggregated results only, in line with the PhysioNet data use agreement.

## Setup
1. Download the data and copy `config/paths.example.R` to `config/paths.R`.
2. Set the paths to the MIMIC folders and DuckDB files, and `DATASET` to `"demo"` or `"full"`.
3. Required R packages: DBI, duckdb, bnlearn, pROC (+ gridExtra, showtext for figures).
4. Delete `results/checkpoints/` before a fresh run, otherwise saved models are reused.

## Structure
- `pgm_pipeline.R` – main pipeline: cohort, outcome, features, split, M1–M3 for BN and DBN, evaluation
- `scripts/post_analysis.R` – DeLong tests, ROC/PR curves
- `scripts/explore_*.R` – exploratory analyses (MAP, features)
- `scripts/predictor_change_figures.R`, `scripts/visualize_graphs.R` – figures for the slides
- `results/` – aggregated results and figures
- `docs/` – proposal and final presentation (report tbd)
