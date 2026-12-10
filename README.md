# Maternal Complications Prediction in Preeclampsia & Eclampsia

<!-- badges: start -->
<!-- badges: end -->

This repository contains the R modeling pipelines, evaluation results, and thesis documentation for predicting adverse maternal outcomes in severe preeclampsia and eclampsia in a low-income setting, comparing statistical models (Logistic Regression, Ridge, Bayesian LR, LogitBoost) and machine learning algorithms (GBM, XGBoost, Random Forest, SVM, ANN) across original and synthetic-augmented datasets (KDE and Copula).

## Repository Structure

```text
.
├── R/                  # R scripts (cleaning, augmentation, modeling, evaluation, bootstrap)
├── models/             # Saved .rds model objects
├── results/            # Model performance summaries and significant variable tables (.csv, .xlsx)
├── figures/            # Standalone evaluation and ROC plots (.png, .jpg)
└── docs/
    ├── thesis/         # Main thesis LaTeX/Quarto source (quarto-draft-fixed.tex) and PDF
    ├── manuscript/     # Journal manuscript (Elsarticle)
    ├── presentation/   # Defense presentation slides
    └── protocol/       # Research protocol documents
```

> **Note:** Raw patient datasets (`data/`) and local scratch/build files are excluded via `.gitignore` and kept locally only.

## Building the Thesis PDF

```bash
cd docs/thesis
latexmk -pdf quarto-draft-fixed.tex
```
