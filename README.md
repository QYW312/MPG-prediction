# Auto MPG Linear Regression Analysis

STAT GR5205 — Linear Regression
Columbia University, Fall 2026

## Research Questions

1. Which vehicle characteristics are most strongly
   associated with fuel efficiency?

2. Is vehicle origin associated with MPG after adjusting for vehicle weight
   and model year in the selected regression?
3. How well does the selected model predict MPG for later model years?

## Dataset

UCI Auto MPG Dataset

- Training set: 1970–1979
- Test set: 1980–1982

## Methodology

- Exploratory Data Analysis
- Multiple Linear Regression
- AIC-based Model Selection
- Ten-Fold Cross-Validation
- Hypothesis Testing
- Model Diagnostics
- Out-of-Sample Validation

## Project Structure

- `data/` contains the raw Auto MPG data and the saved chronological splits.
- `report new/neurips/` contains the final paper, its LaTeX source, and its figures.
- `report new/reproduce.R` generates the analysis for the final paper.
- `analysis/` contains the earlier exploratory notebook.
- `deprecated/` contains archived Overleaf material and figures.

## Reproduce the final report

Run from the project root:

```sh
Rscript --vanilla "report new/reproduce.R"
```

The script reads `data/auto-mpg.data`, reconstructs the 1970–1979 training
sample and the 1980–1982 test sample, and verifies any saved split files.
If a split file is missing, the script writes it from the raw data. It
refits the candidate and final models, recomputes the tables, and regenerates
the figures and numerical LaTeX block for the final report.

To also rebuild the PDF and the NeurIPS source ZIP, run:

```sh
Rscript --vanilla "report new/reproduce.R" --pdf
```

The final PDF is `report new/neurips/main.pdf`. The paper was reproduced
with R 4.4.1, `ggplot2` 3.5.1, `car` 3.1-3, and `multcomp` 1.4-28.
The `--pdf` option also uses `latexmk`, `pdflatex`, and `zip`.

## Compile on Overleaf

For the project linked to this repository, use the root `main.tex` as
the main document and select pdfLaTeX. The standalone NeurIPS source ZIP
can also be opened as an Overleaf project.
