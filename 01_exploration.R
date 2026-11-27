# Linear Regression — Part A, Group 47

# install.packages("readxl")  # uncomment if needed

library(readxl)

skew_g1 <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  s <- sqrt(mean((x - m)^2))
  mean((x - m)^3) / s^3
}

# Data load
path <- file.choose()
dataset <- read_excel(path)

# Cleaning
df_clean <- subset(dataset,
                   Cognitive_Score >= 0 & Cognitive_Score <= 100 &
                   Sleep_Duration <= 24 &
                   Stress_Level <= 10 &
                   Reaction_Time > 0)

df_clean$Exercise_Frequency <- factor(df_clean$Exercise_Frequency,
                                      levels = c("Low", "Medium", "High"))

#___question3_____:

# Daily Screen Time vs. Stress Level
plot(df_clean$Daily_Screen_Time, df_clean$Stress_Level,
     main = "Daily Screen Time vs. Stress Level",
     xlab = "Daily Screen Time (hours)",
     ylab = "Stress Level",
     ylim = c(1, 10),
     pch = 1,
     col = "lightblue")
abline(lm(Stress_Level ~ Daily_Screen_Time, data = df_clean), col = "red")
cor(df_clean$Daily_Screen_Time, df_clean$Stress_Level, use = "complete.obs")

# Caffeine vs. Sleep Duration
plot(df_clean$Caffeine_Intake, df_clean$Sleep_Duration,
     main = "Caffeine Intake vs. Sleep Duration",
     xlab = "Caffeine Intake (mg)",
     ylab = "Sleep Duration (hours)",
     pch = 1,
     col = "lightblue")
abline(lm(Sleep_Duration ~ Caffeine_Intake, data = df_clean), col = "red")
cor(df_clean$Caffeine_Intake, df_clean$Sleep_Duration, use = "complete.obs")

# Age vs. Daily Screen Time
plot(df_clean$Age, df_clean$Daily_Screen_Time,
     main = "Age vs. Daily Screen Time",
     xlab = "Age",
     ylab = "Daily Screen Time (hours)",
     pch = 1, col = "lightblue")
abline(lm(Daily_Screen_Time ~ Age, data = df_clean), col = "red")
cor(df_clean$Age, df_clean$Daily_Screen_Time, use = "complete.obs")

# Age vs. Reaction Time
plot(df_clean$Age, df_clean$Reaction_Time,
     main = "Age vs. Reaction Time",
     xlab = "Age",
     ylab = "Reaction Time (Deciseconds)",
     pch = 1, col = "lightblue")
abline(lm(Reaction_Time ~ Age, data = df_clean), col = "red")
cor(df_clean$Age, df_clean$Reaction_Time, use = "complete.obs")

# Caffeine vs. Reaction Time
plot(df_clean$Caffeine_Intake, df_clean$Reaction_Time,
     main = "Caffeine Intake vs. Reaction Time",
     xlab = "Caffeine (mg)",
     ylab = "Reaction Time (Deciseconds)",
     pch = 1, col = "lightblue")
abline(lm(Reaction_Time ~ Caffeine_Intake, data = df_clean), col = "red")
cor(df_clean$Caffeine_Intake, df_clean$Reaction_Time, use = "complete.obs")

#___question4_____:

# Age
summary(df_clean$Age)
IQR(df_clean$Age, na.rm = TRUE)
sd(df_clean$Age, na.rm = TRUE)
skew_g1(df_clean$Age)
hist(df_clean$Age, main = "Age Distribution", xlab = "Age", col = "lightblue")

# Reaction Time
summary(df_clean$Reaction_Time)
IQR(df_clean$Reaction_Time, na.rm = TRUE)
sd(df_clean$Reaction_Time, na.rm = TRUE)
skew_g1(df_clean$Reaction_Time)
hist(df_clean$Reaction_Time, main = "Reaction Time Distribution",
     xlab = "Reaction Time (Deciseconds)", col = "lightblue")

# Sleep Duration
summary(df_clean$Sleep_Duration)
IQR(df_clean$Sleep_Duration, na.rm = TRUE)
sd(df_clean$Sleep_Duration, na.rm = TRUE)
skew_g1(df_clean$Sleep_Duration)
hist(df_clean$Sleep_Duration, main = "Sleep Duration Distribution",
     xlab = "Sleep Duration (hours)", col = "lightblue")

# Stress Level
summary(df_clean$Stress_Level)
IQR(df_clean$Stress_Level, na.rm = TRUE)
sd(df_clean$Stress_Level, na.rm = TRUE)
skew_g1(df_clean$Stress_Level)
hist(df_clean$Stress_Level, main = "Stress Level Distribution",
     xlab = "Stress Level", col = "lightblue")

# Cognitive Score
summary(df_clean$Cognitive_Score)
IQR(df_clean$Cognitive_Score, na.rm = TRUE)
sd(df_clean$Cognitive_Score, na.rm = TRUE)
skew_g1(df_clean$Cognitive_Score)
hist(df_clean$Cognitive_Score, main = "Cognitive Score Distribution",
     xlab = "Cognitive Score", col = "lightblue")

# Daily Screen Time
summary(df_clean$Daily_Screen_Time)
IQR(df_clean$Daily_Screen_Time, na.rm = TRUE)
sd(df_clean$Daily_Screen_Time, na.rm = TRUE)
skew_g1(df_clean$Daily_Screen_Time)
hist(df_clean$Daily_Screen_Time, main = "Daily Screen Time",
     xlab = "Daily Screen Time (hours)", col = "lightblue")

# Caffeine Intake
summary(df_clean$Caffeine_Intake)
IQR(df_clean$Caffeine_Intake, na.rm = TRUE)
sd(df_clean$Caffeine_Intake, na.rm = TRUE)
skew_g1(df_clean$Caffeine_Intake)
hist(df_clean$Caffeine_Intake, main = "Caffeine Intake",
     xlab = "Caffeine Intake (mg)", col = "lightblue")

# Categorical: Exercise_Frequency
tapply(df_clean$Cognitive_Score, df_clean$Exercise_Frequency, summary)
tapply(df_clean$Cognitive_Score, df_clean$Exercise_Frequency, sd, na.rm = TRUE)
tapply(df_clean$Cognitive_Score, df_clean$Exercise_Frequency, IQR, na.rm = TRUE)
tapply(df_clean$Cognitive_Score, df_clean$Exercise_Frequency, skew_g1)

#___question5_____:

# Pre-filter boxplots (raw dataset)
boxplot(dataset$Age, main = "Age", ylab = "Age", col = "lightblue")
boxplot(dataset$Sleep_Duration, main = "Sleep Duration",
        ylab = "Sleep Duration", col = "lightblue")
boxplot(dataset$Stress_Level, main = "Stress Level",
        ylab = "Stress Level", col = "lightblue")
boxplot(dataset$Daily_Screen_Time, main = "Daily Screen Time",
        ylab = "Hours", col = "lightblue")
boxplot(dataset$Caffeine_Intake, main = "Caffeine Intake",
        ylab = "Caffeine (mg)", col = "lightblue")
boxplot(dataset$Reaction_Time, main = "Reaction Time",
        ylab = "Deciseconds", col = "lightblue")
boxplot(dataset$Cognitive_Score, main = "Cognitive Score",
        ylab = "Cognitive Score", col = "lightblue")

# Post-filter boxplots
par(mfrow = c(2, 4))
boxplot(df_clean$Age,               main = "Age — After",
        ylab = "Age", col = "lightblue")
boxplot(df_clean$Sleep_Duration,    main = "Sleep Duration — After",
        ylab = "Hours", col = "lightblue")
boxplot(df_clean$Stress_Level,      main = "Stress Level — After",
        ylab = "Level", col = "lightblue")
boxplot(df_clean$Daily_Screen_Time, main = "Daily Screen Time — After",
        ylab = "Hours", col = "lightblue")
boxplot(df_clean$Caffeine_Intake,   main = "Caffeine Intake — After",
        ylab = "mg", col = "lightblue")
boxplot(df_clean$Reaction_Time,     main = "Reaction Time — After",
        ylab = "Deciseconds", col = "lightblue")
boxplot(df_clean$Cognitive_Score,   main = "Cognitive Score — After",
        ylab = "Cognitive Score", col = "lightblue")
par(mfrow = c(1, 1))

#___question6_____:

# Sleep Duration
par(mfrow = c(1, 2))
hist(df_clean$Sleep_Duration, probability = TRUE,
     main = "PDF - Sleep Duration", xlab = "Hours of Sleep", col = "lightblue")
lines(density(df_clean$Sleep_Duration, na.rm = TRUE), col = "blue", lwd = 2)
plot(ecdf(df_clean$Sleep_Duration),
     main = "CDF - Sleep Duration", xlab = "Hours of Sleep",
     ylab = "Cumulative Probability",
     col = "darkgreen", lwd = 2)

# Caffeine Intake
par(mfrow = c(1, 2))
hist(df_clean$Caffeine_Intake, probability = TRUE,
     main = "PDF - Caffeine Intake", xlab = "Caffeine (mg)", col = "lightblue")
lines(density(df_clean$Caffeine_Intake, na.rm = TRUE), col = "blue", lwd = 2)
plot(ecdf(df_clean$Caffeine_Intake),
     main = "CDF - Caffeine Intake", xlab = "Caffeine (mg)",
     ylab = "Cumulative Probability",
     col = "darkgreen", lwd = 2)

# Reaction Time
par(mfrow = c(1, 2))
hist(df_clean$Reaction_Time, probability = TRUE,
     main = "PDF - Reaction Time", xlab = "Reaction Time (Deciseconds)",
     col = "lightblue")
lines(density(df_clean$Reaction_Time, na.rm = TRUE), col = "blue", lwd = 2)
plot(ecdf(df_clean$Reaction_Time),
     main = "CDF - Reaction Time", xlab = "Reaction Time (Deciseconds)",
     ylab = "Cumulative Probability",
     col = "darkgreen", lwd = 2)
par(mfrow = c(1, 1))

#___question7_____:

plot(df_clean$Reaction_Time, df_clean$Cognitive_Score,
     col = as.factor(df_clean$Exercise_Frequency),
     pch = 19,
     main = "Cognitive Score vs. Reaction Time",
     xlab = "Reaction Time (Deciseconds)",
     ylab = "Cognitive Score")

# Per-group regression lines (colors match factor levels)
abline(lm(Cognitive_Score ~ Reaction_Time,
          data = subset(df_clean, Exercise_Frequency == "Low")),
       col = 1, lwd = 2)
abline(lm(Cognitive_Score ~ Reaction_Time,
          data = subset(df_clean, Exercise_Frequency == "Medium")),
       col = 2, lwd = 2)
abline(lm(Cognitive_Score ~ Reaction_Time,
          data = subset(df_clean, Exercise_Frequency == "High")),
       col = 3, lwd = 2)

legend("topright",
       legend = levels(as.factor(df_clean$Exercise_Frequency)),
       col = 1:length(levels(as.factor(df_clean$Exercise_Frequency))),
       pch = 19,
       title = "Exercise Frequency")

#___question8_____:

# cdplot — conditional density of sleep group given reaction time.
# Restricted to Reaction_Time <= 8 to keep within the data-dense range.
df_dense <- subset(df_clean, Reaction_Time <= 8)
sleep_group <- factor(cut(df_dense$Sleep_Duration,
                          breaks = c(0, 6, 8, Inf),
                          labels = c("Short", "Normal", "Long")))
cdplot(sleep_group ~ df_dense$Reaction_Time,
       xlab = "Reaction Time (Deciseconds)",
       ylab = "Sleep group",
       main = "Sleep Group Composition vs. Reaction Time",
       col = c("lightblue", "lightgreen", "lightcoral"))

# Mosaic plot — Diet_Type vs. Exercise_Frequency
mosaicplot(table(df_clean$Diet_Type, df_clean$Exercise_Frequency),
           main = "Diet Type vs. Exercise Frequency",
           xlab = "Diet Type",
           ylab = "Exercise Frequency",
           color = TRUE)

#___question9_____:

# Diet_Type frequencies
diet_counts <- table(df_clean$Diet_Type)
diet_counts
prop.table(diet_counts)
addmargins(diet_counts)

# Exercise_Frequency frequencies
exercise_counts <- table(df_clean$Exercise_Frequency)
exercise_counts
prop.table(exercise_counts)
addmargins(exercise_counts)

# Diet x Exercise
diet_by_exercise <- table(df_clean$Diet_Type, df_clean$Exercise_Frequency)
diet_by_exercise
prop.table(diet_by_exercise, margin = 1)
prop.table(diet_by_exercise, margin = 2)
addmargins(diet_by_exercise)
