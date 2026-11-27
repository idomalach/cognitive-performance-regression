# What explains a cognitive score? A linear regression study in R

Final project of the linear regression course, Industrial Engineering and Management, Ben-Gurion University of the Negev (2026).

## The question

Which personal and daily factors help explain a person's cognitive score, and how well can a linear model describe it?

## The data

2,500 records with a cognitive score (0 to 100) and nine explanatory variables: age, gender, sleep, stress, diet, screen time, exercise, caffeine and reaction time. Six records that broke the data rules were removed. The data file was provided by the course and is not included here.

## Method

1. **Exploration:** distributions, outliers and relations between variables
2. **Preparation:** partial F tests to remove variables, testing new variable forms and interactions
3. **Selection:** backward and forward selection by AIC, both reaching the same model
4. **Checks:** normality, equal variance, linearity, influential points and multicollinearity
5. **Improvement:** a log transformation of reaction time

## Results

The final model uses six variables and explains about 81% of the variation in the score (adjusted R² = 0.812).

| Factor (others held fixed) | Change in score |
|---|---|
| One more hour of sleep | +2.0 points |
| One level higher stress (1 to 10) | -1.8 points |
| One more daily hour of screen time | -1.4 points |
| Medium instead of low exercise | +10.0 points |
| High instead of low exercise | +15.0 points |
| 100 mg more caffeine | -1.4 points |

Reaction time is the strongest predictor: slower reactions go with lower scores.

**An interesting finding:** an interaction between reaction time and exercise looked significant at first (p < 0.001). After the log transformation it disappeared (p = 0.254). It came from the curved shape of the data and was not a real effect.

![Linear and log fit](figures/linear_vs_log.png)

## How good is the model?

| | Before the log transformation | Final model |
|---|---|---|
| Adjusted R² | 0.796 | 0.812 |
| AIC (lower is better) | 18,720.9 | 18,514.6 |
| Normal residuals (p value) | 0.00005, rejected | 0.088, not rejected |
| Equal variance (p value) | below 0.001, rejected | 0.044, borderline |
| Linearity, runs test (p value) | 0.336, not rejected | 0.004, rejected |

Limitations: the score is limited to the range 0 to 100, which a linear model does not fully handle. A few extreme observations remain, as the plots below show. The results show associations and do not prove cause.

![Final model checks](figures/final_model_checks.png)

![Score against each continuous variable](figures/predictors.png)

## My part

This was a two person team project. I worked on all its stages, from data cleaning to the final model and its checks.

## Tools

R, readxl, base R graphics

## Files

| File | Content |
|---|---|
| `01_exploration.R` | Data cleaning and exploration |
| `02_model.R` | Model building, checks and improvement |
| `figures/` | Selected plots |
