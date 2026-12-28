# Is studying all that matters?

What predicts how university students do in their second semester: their first semester, their background, or the course they chose? We studied 4,424 students from a Portuguese university with mixed-effects models, Bayesian models (MCMC) and Kriging on a "social space".

Group project for the Applied Statistics course at Politecnico di Milano, by Pietro Casano, Nicolò Bernard, Matteo Bardone, Lucia Angrigiani and Daniele Ciribeni.

[![Project poster](figures/poster.png)](poster.pdf)

## Main findings

1. **The first semester matters most.** First-semester results are the strongest predictors, both of passing exams and of the average grade.
2. **It is not the whole story.** With the same first semester, students with debts and male students do slightly worse, and results differ between courses.
3. **Family background adds little** once the first semester is known.

These are associations, not causes.

### Passing at least one exam in the second semester

Mixed logistic regression, 4,244 students, random intercept for course.

| Comparison | Odds ratio | 95% interval |
|---|---|---|
| Passed something in semester 1 vs. nothing | 14.2 | 9.0 to 22.2 |
| Semester 1 pass rate, +1 standard deviation | 7.8 | 5.9 to 10.2 |
| Debts vs. no debts | 0.57 | 0.40 to 0.82 |
| Male vs. female | 0.67 | 0.49 to 0.91 |

### Average grade of students who passed

Linear mixed model, 3,554 students, grades from 0 to 20. Each course has its own intercept, age effect and residual variance.

| Comparison | Grade points | 95% interval |
|---|---|---|
| Semester 1 grade, +1 standard deviation | +1.00 | 0.96 to 1.05 |
| Semester 1 pass rate, +1 standard deviation | +0.40 | 0.35 to 0.45 |
| Debts vs. no debts | -0.17 | -0.28 to -0.06 |
| Male vs. female | -0.13 | -0.20 to -0.06 |

Grades vary most in Informatics Engineering and least in Nursing.

### Performance on unseen students

10-fold cross-validation: each model is fitted on nine tenths of the students and tested on the rest.

| | Same students | Unseen students | Simple baseline |
|---|---|---|---|
| Passing: AUC | 0.955 | **0.952** | 0.50 (random guess) |
| Passing: accuracy | 94.6% | **94.5%** | 83.7% (always "passed") |
| Grade: typical error (RMSE) | 0.95 | **0.97** | 1.31 (course average) |
| Grade: R² | 0.52 | **0.50** | 0.10 (course average) |

Performance barely drops on new students. The first model finds 98.6% of the students who pass and 73.3% of those who do not.

### Bayesian check

We fitted both models again with MCMC (`brms`), using a truncated normal for grades. The logit estimates are almost identical. In the grade model the effects are slightly larger, with the same sign. All chains converged (largest Rhat 1.003, no divergences).

![Classic and Bayesian estimates](figures/drivers-of-passing.png)

The chart shows the raw coefficients. The script uses sum-to-zero coding, so the gap between two groups is twice the coefficient. The tables above already account for this.

### Kriging on a social space

We placed each student on two axes built with PCA: family background (parents' education and occupation), and personal path (previous studies, age, unemployment rate in the enrolment year). Then we asked whether students who are close in this space get similar grades.

**They do, but only slightly.** Kriging moves the cross-validated R² from 0.266 to 0.276. The variogram keeps rising and never levels off, so we cannot say at what distance the similarity ends, or what share of the variability is spatial: the estimate goes from 10% to 88% depending on the curve, while predictions stay the same.

![Three variogram shapes on the same data](figures/variogram-shapes.png)

## Run it

You need R (tested on 4.5.1) and a C++ compiler for Stan.

```r
install.packages(c("settings", "dplyr", "tidyr", "ggplot2", "lattice", "patchwork",
                   "janitor", "nlme", "lme4", "brms", "posterior", "bayesplot", "loo",
                   "psych", "sp", "gstat", "hexbin"))

source("Project1.R")         # full analysis, about 17 minutes on a laptop
source("out_of_sample.R")    # cross-validation of the two main models, same session
source("variogram_check.R")  # variogram shapes, same session
```

## Files

| File | Content |
|---|---|
| `Project1.R` | Full analysis (comments in Italian) |
| `out_of_sample.R` | Cross-validation of the two main models |
| `variogram_check.R` | Comparison of variogram shapes |
| `dataset_factorized_new.csv` | UCI dataset with readable labels instead of codes |
| `occupation_isei_mapping.csv` | Occupational status score for each parent's job |
| `poster.pdf` | Project poster |

## Limits

- One university, one country: the results may not apply elsewhere, or to later years. The unseen students come from the same university and years.
- Students who enrolled but were never evaluated count as not passed.
- The grade model only covers students who passed at least one exam.
- The logit priors are defined in the script but not passed to the Bayesian model, which uses the `brms` defaults.

## Sources

- **Data:** Realinho, V., Vieira Martins, M., Machado, J. and Baptista, L. (2021). *Predict Students' Dropout and Academic Success*. UCI Machine Learning Repository. https://doi.org/10.24432/C5MC89. Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We replaced the numeric codes with text labels and use 34 of the 36 original features (previous qualification grade and admission grade are not included).
- **Occupational status:** based on the ISEI-08 scale by H. B. G. Ganzeboom, http://www.harryganzeboom.nl/isco08.
