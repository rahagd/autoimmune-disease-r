# Autoimmune Disease Classification in R

> **Note:** The data is simulated for educational purposes.
> It does not represent real patients and must not be used for medical decisions.

## Groups
Healthy, Rheumatoid Arthritis (RA), Lupus (SLE), Multiple Sclerosis (MS).
75 cases per group (300 total).

## Methods
- Descriptive statistics and plots
- One-way ANOVA with Tukey HSD
- Multinomial logistic regression (70/30 split)

## Results
- ESR, log(CRP) and vitamin D differed between groups (p < 0.001)
- Test accuracy: 89.1%

## How to run
Run `autoimmune_project.R` in R or RStudio (uses the `nnet` package).
## Plot

![Vitamin D by diagnosis](vitamin_d_boxplot.png)
