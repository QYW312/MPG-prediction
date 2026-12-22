# Auto MPG Linear Regression Analysis

STAT GR5205 — Linear Regression
Columbia University, Fall 2026

## Research Questions

1. Which vehicle characteristics are most strongly
   associated with fuel efficiency?

2. Does vehicle origin affect MPG after controlling
   for weight, horsepower, and model year?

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

- data/: Raw and processed data
- analysis/: Statistical analysis
- report/: Final report
- [figures/](figures/): Visualizations. Files starting with `figure-01-` through `figure-05-` follow the figure numbers in the report. The PDF report uses the vector PDFs, and the HTML report uses the PNGs. Rendering either the analysis or the report regenerates both formats.

## Requirements

- R
- ggplot2
- car
- knitr
- rmarkdown
- Pandoc
- LaTeX
