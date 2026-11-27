# Linear Regression — Part B, Group 47

library(readxl)

# Data load (same cleaning policy as Part A)
path <- file.choose()
dataset <- read_excel(path)

df_clean <- subset(dataset,
                   Cognitive_Score >= 0 & Cognitive_Score <= 100 &
                   Sleep_Duration <= 24 &
                   Stress_Level <= 10 &
                   Reaction_Time > 0)

df_clean$Exercise_Frequency <- factor(df_clean$Exercise_Frequency,
                                      levels = c("Low", "Medium", "High"))

# Full additive model — starting point for the discussion
full <- lm(Cognitive_Score ~ Age + Gender + Sleep_Duration + Stress_Level +
             Diet_Type + Daily_Screen_Time + Exercise_Frequency +
             Caffeine_Intake + Reaction_Time, data = df_clean)
summary(full)
AIC(full)

#___variable_removal_____:

# Partial F-test for each weak variable (does it add anything?)
anova(update(full, . ~ . - Age),       full)
anova(update(full, . ~ . - Gender),    full)
anova(update(full, . ~ . - Diet_Type), full)

# Adjusted R^2 with vs. without each candidate (backs Table 2)
summary(full)$adj.r.squared
summary(update(full, . ~ . - Age))$adj.r.squared
summary(update(full, . ~ . - Gender))$adj.r.squared
summary(update(full, . ~ . - Diet_Type))$adj.r.squared

# Visual check: is the score really flat across the categorical groups?
par(mfrow = c(1, 2))
boxplot(Cognitive_Score ~ Gender,    data = df_clean, main = "Score by Gender")
boxplot(Cognitive_Score ~ Diet_Type, data = df_clean, main = "Score by Diet type")
par(mfrow = c(1, 1))

# Broad look: the score against every continuous predictor, each with a simple fit line
cont <- c("Age", "Sleep_Duration", "Stress_Level",
          "Daily_Screen_Time", "Caffeine_Intake", "Reaction_Time")
par(mfrow = c(2, 3))
for (v in cont) {
  plot(df_clean[[v]], df_clean$Cognitive_Score, xlab = v, ylab = "Cognitive_Score")
  abline(lm(df_clean$Cognitive_Score ~ df_clean[[v]]), col = "red")
}
par(mfrow = c(1, 1))

#___variable_adaptation_____:

# (1) Age into age bands — check if the mean score really changes with age
df_clean$Age_band <- cut(df_clean$Age, breaks = c(0, 30, 45, 60, 200),
                         labels = c("<30", "30-45", "45-60", "60+"))
tapply(df_clean$Cognitive_Score, df_clean$Age_band, mean)
table(df_clean$Age_band)

# (2) Diet: merge Vegan + Vegetarian into one "plant-based" group
df_clean$Diet_plant <- factor(ifelse(df_clean$Diet_Type == "Non-Vegetarian",
                                     "NonVeg", "Plant"))
tapply(df_clean$Cognitive_Score, df_clean$Diet_plant, mean)
t.test(Cognitive_Score ~ Diet_plant, data = df_clean)

# (3) Caffeine as a dose category — does a non-linear dose fit better than linear?
df_clean$Caf_dose <- cut(df_clean$Caffeine_Intake, breaks = c(-1, 0, 150, 300, 1e4),
                         labels = c("none", "low", "moderate", "high"))
tapply(df_clean$Cognitive_Score, df_clean$Caf_dose, mean)
# (its AIC is compared inside the reduced-6 model below, together with (4)-(6))

# (4) merge Exercise (Low vs Medium+High), (5) sleep deficit |S-8|, (6) screen/sleep ratio
df_clean$Ex2       <- factor(ifelse(df_clean$Exercise_Frequency == "Low", "Low", "Med+High"))
df_clean$Sleep_def <- abs(df_clean$Sleep_Duration - 8)
df_clean$SS_ratio  <- df_clean$Daily_Screen_Time / df_clean$Sleep_Duration
red6 <- lm(Cognitive_Score ~ Sleep_Duration + Stress_Level + Daily_Screen_Time +
             Exercise_Frequency + Caffeine_Intake + Reaction_Time, data = df_clean)
# Adaptation tests vs. the reduced-6 baseline
AIC(red6,
    update(red6, . ~ . - Caffeine_Intake + Caf_dose),
    update(red6, . ~ . - Exercise_Frequency + Ex2),
    update(red6, . ~ . + Sleep_def),
    update(red6, . ~ . + SS_ratio))

#___dummy_variables_____:

# Exercise_Frequency -> two dummies, Low is the reference category
contrasts(df_clean$Exercise_Frequency)

#___interactions_____:

# Reduced model after removing Age, Gender, Diet_Type
red6 <- lm(Cognitive_Score ~ Sleep_Duration + Stress_Level + Daily_Screen_Time +
             Exercise_Frequency + Caffeine_Intake + Reaction_Time, data = df_clean)
summary(red6)

# Test each interaction we hypothesized (partial F-test against red6)
m_rx <- update(red6, . ~ . + Reaction_Time:Exercise_Frequency)   # speed x exercise
m_cs <- update(red6, . ~ . + Caffeine_Intake:Sleep_Duration)     # caffeine x sleep
m_ss <- update(red6, . ~ . + Stress_Level:Sleep_Duration)        # stress x sleep
anova(red6, m_rx)
anova(red6, m_cs)
anova(red6, m_ss)

# Fit and AIC of each single-interaction model (backs Table 6)
c(summary(m_rx)$adj.r.squared, summary(m_cs)$adj.r.squared, summary(m_ss)$adj.r.squared)
AIC(m_rx, m_cs, m_ss)

# Visualize the significant interaction: a separate regression line per exercise group
plot(df_clean$Reaction_Time, df_clean$Cognitive_Score,
     col = df_clean$Exercise_Frequency, xlab = "Reaction_Time", ylab = "Cognitive_Score")
for (g in levels(df_clean$Exercise_Frequency))
  abline(lm(Cognitive_Score ~ Reaction_Time, data = subset(df_clean, Exercise_Frequency == g)))

# The two interactions we did NOT keep: split Sleep into thirds, one line per third.
# Near-parallel lines => the slope does not change with sleep => no interaction.
df_clean$Sleep_grp <- cut(df_clean$Sleep_Duration,
                          quantile(df_clean$Sleep_Duration, c(0, 1/3, 2/3, 1)),
                          include.lowest = TRUE)
par(mfrow = c(1, 2))
plot(df_clean$Caffeine_Intake, df_clean$Cognitive_Score, type = "n",
     xlab = "Caffeine_Intake", ylab = "Cognitive_Score", main = "Caffeine x Sleep")
for (g in levels(df_clean$Sleep_grp))
  abline(lm(Cognitive_Score ~ Caffeine_Intake, data = subset(df_clean, Sleep_grp == g)))
plot(df_clean$Stress_Level, df_clean$Cognitive_Score, type = "n",
     xlab = "Stress_Level", ylab = "Cognitive_Score", main = "Stress x Sleep")
for (g in levels(df_clean$Sleep_grp))
  abline(lm(Cognitive_Score ~ Stress_Level, data = subset(df_clean, Sleep_grp == g)))
par(mfrow = c(1, 1))

# Interaction terms (formally): Reaction*D_Medium, Reaction*D_High, Caffeine*Sleep, Stress*Sleep
# Processed model: reduced model + ALL three defined interactions (kept for the selection stage)
proc <- lm(Cognitive_Score ~ Sleep_Duration + Stress_Level + Daily_Screen_Time +
             Exercise_Frequency + Caffeine_Intake + Reaction_Time +
             Reaction_Time:Exercise_Frequency +
             Caffeine_Intake:Sleep_Duration + Stress_Level:Sleep_Duration, data = df_clean)
summary(proc)
AIC(proc)

#___variable_selection_____:

# Two algorithms, same criterion (AIC): backward and forward
scope <- lm(Cognitive_Score ~ (Age + Gender + Sleep_Duration + Stress_Level +
              Diet_Type + Daily_Screen_Time + Exercise_Frequency +
              Caffeine_Intake + Reaction_Time) +
              Reaction_Time:Exercise_Frequency +
              Caffeine_Intake:Sleep_Duration + Stress_Level:Sleep_Duration, data = df_clean)
null <- lm(Cognitive_Score ~ 1, data = df_clean)

back <- step(scope, direction = "backward", trace = 0)
fwd  <- step(null, scope = list(lower = null, upper = scope),
             direction = "forward", trace = 0)
formula(back)
formula(fwd)
identical(sort(all.vars(formula(back))),
          sort(all.vars(formula(fwd))))   # TRUE => same set of terms

# Selected model (both algorithms converge to this)
m <- back

#___assumptions_visual_____:

# Standardized residuals vs fitted, and a QQ-plot
plot(fitted(m), rstandard(m),
     xlab = "Fitted values", ylab = "Standardized residuals",
     main = "Standardized residuals vs Fitted")
abline(h = 0, col = "red")

qqnorm(rstandard(m), main = "Normal Q-Q plot")
qqline(rstandard(m), col = "red")

# Histogram of the standardized residuals, with a standard-normal curve on top
hist(rstandard(m), breaks = 40, freq = FALSE,
     xlab = "Standardized residuals", main = "Histogram of standardized residuals")
curve(dnorm(x), add = TRUE, col = "red")

#___assumptions_formal_____:

# Normality — Kolmogorov-Smirnov against a standard normal
ks.test(rstandard(m), "pnorm")

# Equal variance — Breusch-Pagan idea: regress |residuals| on fitted, test the slope
summary(lm(abs(resid(m)) ~ fitted(m)))

# Linearity — runs test on the signs of the residuals ordered by fitted value
s  <- sign(resid(m)[order(fitted(m))])
s  <- s[s != 0]
R  <- 1 + sum(s[-1] != s[-length(s)])
n1 <- sum(s > 0); n2 <- sum(s < 0); N <- n1 + n2
ER <- 2 * n1 * n2 / N + 1
VR <- 2 * n1 * n2 * (2 * n1 * n2 - N) / (N^2 * (N - 1))
z  <- (R - ER) / sqrt(VR)
2 * pnorm(-abs(z))            # p-value

# Influential points (Cook's distance) and multicollinearity (auxiliary R^2)
cd <- cooks.distance(m)
sum(cd > 1)
max(cd)

# VIF for every continuous predictor in the model (auxiliary regressions)
1 / (1 - summary(lm(Reaction_Time ~ Sleep_Duration + Stress_Level +
       Daily_Screen_Time + Caffeine_Intake, data = df_clean))$r.squared)
1 / (1 - summary(lm(Sleep_Duration ~ Reaction_Time + Stress_Level +
       Daily_Screen_Time + Caffeine_Intake, data = df_clean))$r.squared)
1 / (1 - summary(lm(Stress_Level ~ Reaction_Time + Sleep_Duration +
       Daily_Screen_Time + Caffeine_Intake, data = df_clean))$r.squared)
1 / (1 - summary(lm(Daily_Screen_Time ~ Reaction_Time + Sleep_Duration +
       Stress_Level + Caffeine_Intake, data = df_clean))$r.squared)
1 / (1 - summary(lm(Caffeine_Intake ~ Reaction_Time + Sleep_Duration +
       Stress_Level + Daily_Screen_Time, data = df_clean))$r.squared)

#___model_improvement_____:

# Reaction_Time is right-skewed and dominant — compare transformations
m_log  <- update(m, . ~ . - Reaction_Time - Reaction_Time:Exercise_Frequency +
                   log(Reaction_Time) + log(Reaction_Time):Exercise_Frequency)
m_sqrt <- update(m, . ~ . - Reaction_Time - Reaction_Time:Exercise_Frequency +
                   sqrt(Reaction_Time) + sqrt(Reaction_Time):Exercise_Frequency)
m_poly <- update(m, . ~ . + I(Reaction_Time^2))
AIC(m, m_log, m_sqrt, m_poly)

# Normality (KS) and equal variance (BP slope p) under each transformation (backs Table 8)
ks.test(rstandard(m_log),  "pnorm")
ks.test(rstandard(m_sqrt), "pnorm")
ks.test(rstandard(m_poly), "pnorm")
summary(lm(abs(resid(m_log))  ~ fitted(m_log)))$coefficients[2, 4]
summary(lm(abs(resid(m_sqrt)) ~ fitted(m_sqrt)))$coefficients[2, 4]
summary(lm(abs(resid(m_poly)) ~ fitted(m_poly)))$coefficients[2, 4]

# Why log: plot the score vs reaction time with a linear and a log fit overlaid
plot(df_clean$Reaction_Time, df_clean$Cognitive_Score,
     xlab = "Reaction_Time", ylab = "Cognitive_Score")
xx <- seq(min(df_clean$Reaction_Time), max(df_clean$Reaction_Time), length = 200)
fit_lin <- lm(Cognitive_Score ~ Reaction_Time,      data = df_clean)
fit_log <- lm(Cognitive_Score ~ log(Reaction_Time), data = df_clean)
lines(xx, predict(fit_lin, data.frame(Reaction_Time = xx)), col = "blue")
lines(xx, predict(fit_log, data.frame(Reaction_Time = xx)), col = "red")
legend("topright", c("linear", "log"), col = c("blue", "red"), lwd = 1)

# After the log transform the interaction is no longer needed — re-run selection
scope_log <- lm(Cognitive_Score ~ (Age + Gender + Sleep_Duration + Stress_Level +
                  Diet_Type + Daily_Screen_Time + Exercise_Frequency +
                  Caffeine_Intake + log(Reaction_Time)) +
                  Exercise_Frequency:log(Reaction_Time), data = df_clean)
final <- step(scope_log, direction = "both")
summary(final)
AIC(final); BIC(final)

# Re-check the assumptions on the final model
plot(fitted(final), rstandard(final),
     xlab = "Fitted values", ylab = "Standardized residuals",
     main = "Final model: residuals vs Fitted")
abline(h = 0, col = "red")
qqnorm(rstandard(final), main = "Final model: Normal Q-Q plot")
qqline(rstandard(final), col = "red")
ks.test(rstandard(final), "pnorm")
summary(lm(abs(resid(final)) ~ fitted(final)))

# Linearity (runs test) on the final model
sf <- sign(resid(final)[order(fitted(final))])
sf <- sf[sf != 0]
Rf <- 1 + sum(sf[-1] != sf[-length(sf)])
n1f <- sum(sf > 0); n2f <- sum(sf < 0); Nf <- n1f + n2f
ERf <- 2 * n1f * n2f / Nf + 1
VRf <- 2 * n1f * n2f * (2 * n1f * n2f - Nf) / (Nf^2 * (Nf - 1))
2 * pnorm(-abs((Rf - ERf) / sqrt(VRf)))

#___final_model_robustness_____:

# (1) Is Reaction_Time x Exercise still needed after the log transform?
m_int <- update(final, . ~ . + Exercise_Frequency:log(Reaction_Time))
anova(final, m_int)               # partial F for the interaction
AIC(final, m_int)
BIC(final, m_int)

# (2) Re-check the three dropped variables on the improved model (partial F)
anova(final, update(final, . ~ . + Age))
anova(final, update(final, . ~ . + Gender))
anova(final, update(final, . ~ . + Diet_Type))
