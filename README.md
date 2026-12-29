# Missing data and well-being: listwise deletion vs. MICE (ESS 2023-2024)

Bachelor's thesis project (SGH Warsaw School of Economics, 2026), code and results. It answers two questions with **European Social Survey Round 11** data for **Poland (n = 1,431) and Sweden (n = 1,226)**:

1. What determines whether people report being happy?
2. Does the way missing data is handled change how well the model predicts?

## TL;DR

- **Multiple imputation (MICE) beats listwise deletion** in both countries: test-set AUC +0.026 in Poland (0.726 → 0.752) and +0.027 in Sweden (0.731 → 0.757). Dropping incomplete rows threw away 30% of the Polish sample (5% of the Swedish one).
- **Religiosity works differently by country:** highly religious Swedes have ~6x higher odds of being happy (OR 5.99, 95% CI 2.3-15.6), while in Poland there is no significant effect (OR 1.11).
- **Age:** happiness in Poland follows an inverted U, peaking around 63-65 years, rather than the U-shape often reported in the literature.

![AUC comparison](images/01_auc_comparison.png)

## Data and model

- **Source:** ESS Round 11 (2023-2024), respondents from Poland and Sweden, survey weights `anweight`.
- **Target:** happy = 1 if self-rated happiness is 7 or more on the 0-10 scale.
- **Predictors:** age (with a squared term), household income decile, self-rated health, frequency of social meetings, religiosity (4 groups), unemployment in the last 3 months, gender.
- **Model:** weighted logistic regression, estimated separately per country.
- **Missing data, two strategies:**
  - *listwise deletion*: drop every respondent with any missing value;
  - *MICE*: 20 imputed datasets (PMM for numeric, logistic / polytomous / proportional-odds models for categorical variables), 10 iterations, results pooled with Rubin's rules. Survey weights are excluded from the imputation model and added back afterwards.
- **Evaluation:** 70/30 train-test split, AUC, accuracy, precision, recall, F1 (seed 2026).

## Results

| Model | AUC | Accuracy | Precision | Recall | F1 | Train n | Test n |
|---|---|---|---|---|---|---|---|
| Poland - listwise deletion | 0.726 | 0.759 | 0.796 | 0.921 | 0.854 | 697 | 299 |
| **Poland - MICE** | **0.752** | 0.788 | 0.808 | 0.959 | 0.877 | 1,002 | 429 |
| Sweden - listwise deletion | 0.731 | 0.869 | 0.879 | 0.983 | 0.928 | 820 | 351 |
| **Sweden - MICE** | **0.757** | 0.842 | 0.855 | 0.977 | 0.912 | 858 | 368 |

MICE improves AUC (ranking quality) in both countries. In Sweden accuracy and F1 at the default 0.5 threshold are slightly lower with MICE. Most Swedish respondents are happy, so threshold-based metrics are dominated by the majority class. That is why AUC is the main comparison metric.

### Religiosity: Sweden vs. Poland

![Religiosity odds ratios](images/02_religiosity_or.png)

In secular Sweden, high religiosity is strongly associated with happiness. In Poland, where religiosity is the norm, it makes no measurable difference. One possible explanation is that religion gives a stronger sense of community where it is a minority, but the cross-sectional data cannot test this.

## Repository structure

```
R/analysis.R              full pipeline: data prep, descriptives, MICE, models, evaluation, charts
R/make_readme_charts.py   the two README charts, built from the result tables
wyniki/                   model summaries (07, 08) and result tables (09, 12)
images/                   charts used in this README
```

Code comments, variable labels and file names are in Polish (the language of the thesis).

## How to run

1. Register at the [ESS data portal](https://ess.sikt.no), download **ESS Round 11** in SPSS format (`ESS11.sav`) and put it in the project root. The data is not included in this repository.
2. In R (4.x), from the project root:
   ```r
   source("R/analysis.R")
   ```
   Required packages are installed automatically: tidyverse, haven, mice, pROC, caret, performance, broom, knitr, kableExtra, VIM, ggcorrplot, corrplot.
3. MICE with m = 20 takes a few minutes per country.

## Limitations

- Cross-sectional survey data: associations, not causal effects.
- Happiness is dichotomised at 7, which loses information compared with the 0-10 scale.
- The MICE gain is measured on one train-test split. Repeated cross-validation would give a more robust estimate.
- MICE assumes data is missing at random (MAR), which cannot be verified.

## Tools

R: tidyverse, haven, mice, pROC, caret, ggplot2. Python (matplotlib) for the README charts.
