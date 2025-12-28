## DATA CLEANING

# First always load the packages we need
library(ggplot2)
library(dplyr)
library(tidyr)
library(ggcorrplot)
library(forcats)
library(lmtest)

# if you need to install packages
# install.packages(c("ggplot2","dplyr","tidyr","ggcorrplot","forcats","lmtest"))

student_scores <- read.csv("student_scores.csv")
str(student_scores)
summary(student_scores)
student_scores$Gender <- as.factor(student_scores$Gender)
student_scores$Parental.Education.Level <- as.factor(student_scores$Parental.Education.Level)
student_scores$Test.Preparation.Course <- as.factor(student_scores$Test.Preparation.Course)
summary(student_scores)

View(student_scores) 

# OUTLIERS

# typo
sum(student_scores$Math.Score > 100)
which.max(student_scores$Math.Score)
student_scores[which.max(student_scores$Math.Score), ] # extract the 62th student
student_scores$Math.Score[62] <- 52
any(student_scores$Math.Score > 100)

# Boxplot / IQR method
summary(student_scores$Math.Score)
IQR <- quantile(student_scores$Math.Score, probs = 0.75) - quantile(student_scores$Math.Score, probs = 0.25)
IQR
lower.bound <- quantile(student_scores$Math.Score, probs = 0.25) - 1.5 * IQR
upper.bound <- quantile(student_scores$Math.Score, probs = 0.75) + 1.5 * IQR
c(lower.bound, upper.bound)
sum(student_scores$Math.Score < lower.bound)

# Boxplots do this for us!
ggplot(student_scores) + geom_boxplot(aes(Math.Score)) + coord_flip()
boxplot(student_scores$Math.Score, main = "Boxplot of Math Score", xlab = "Math Score")
boxplot(student_scores$Reading.Score, main = "Boxplot of Reading Score", xlab = "Reading Score")
boxplot(student_scores$Writing.Score, main = "Boxplot of Writing Score", xlab = "Writing Score")

# Going to focus on the math scores
# tidyverse solution
student_scores %>% filter(Math.Score  > upper.bound | Math.Score  < lower.bound)
nrow(student_scores)
student_scores <- student_scores %>% filter(Math.Score < upper.bound & Math.Score > lower.bound)
nrow(student_scores)

# Base R solution
# ind <- which(student_scores$Math.Score  > upper.bound | student_scores$Math.Score  < lower.bound)
# ind
# student_scores <- student_scores[- ind,]

# Fix typo in education level
# First using Base R
student_scores$Parental.Education.Level[student_scores$Parental.Education.Level == "bachelors degree"] <- "bachelor's degree"
summary(student_scores)
student_scores <- droplevels(student_scores)
summary(student_scores)

# or tidyverse
# student_scores$Parental.Education.Level <- fct_collapse(student_scores$Parental.Education.Level,
# "bachelor's degree" = c("bachelor's degree", "bachelors degree"))
# summary(student_scores)

# MISSING DATA
# look back at summary

any(is.na(student_scores$Parental.Education.Level)) # is.na is a logical test
any(is.na(student_scores$Test.Preparation.Course))

sum(is.na(student_scores$Test.Preparation.Course))
which(is.na(student_scores$Test.Preparation.Course))
which(is.na(student_scores$Writing.Score))

# Imputation to the most common answer for categorical outcome
# Using base R
# student_scores$Test.Preparation.Course[which(is.na(student_scores$Test.Preparation.Course))] <- "none" # for categorical varibales
# Using tidyverse
student_scores <- student_scores %>% replace_na(list(Test.Preparation.Course = 'none'))

# Use the median for continuous outcome
median(student_scores$Writing.Score) # try this out!
median(student_scores$Writing.Score, na.rm = TRUE)

# EXERCISE: Replace the missing writing score with the median value


## EXPLORATORY DATA ANALYSIS

# Correlation
corr <- round(cor(student_scores[, 4:6]), 2)
ggcorrplot(corr, 
           type = "lower",
           lab = TRUE,
           title = "Correlation between test scores")

# Boxplot

## Are there differences on students performance based on parents' education level?
# Base R
# student_scores$Mean.Score <- apply(student_scores[, 4:6], 1, mean)
# head(student_scores, 6)
# tidyverse solution
student_scores <- student_scores %>% mutate(Mean.Score = rowMeans(cbind(Math.Score,Reading.Score,Writing.Score)))
head(student_scores, 6)

# Then use a boxplot
ggplot(student_scores, aes(x = Parental.Education.Level, y = Mean.Score, 
                           fill = Parental.Education.Level)) + 
  geom_boxplot(outlier.colour = "red", outlier.shape = 8,
               outlier.size = 3) +
  ggtitle("Boxplot of Student Mean Scores based on Parental Education Level") 

## Bar chart: Are there differences in mean score based on test preparation course?

ggplot(student_scores) + 
  geom_bar(aes(Test.Preparation.Course, Mean.Score), 
           position = "dodge", stat = "summary") 


ggplot(student_scores) + 
  geom_bar(aes(Test.Preparation.Course, Mean.Score, fill = Gender), 
           position = "dodge", stat = "summary") +
  scale_fill_manual(values = c("grey","purple")) +
  labs(x = "Test Preparation Course", y = "Mean Score")

# EXERCISE: What is the relationship between reading and writing score?


## INFERENCE

# t-test

qqnorm(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"])
qqline(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"], 
       col = "red")
length(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"])

# one sample
t.test(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"],
       mu = 70, 
       alternative = "greater")

t.test(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"],
       alternative = "two.sided", 
       conf.level = 0.99)

# paired t-test
par(mfrow = c(1,2))
qqnorm(student_scores$Mean.Score[student_scores$Test.Preparation.Course=="completed"])
qqline(student_scores$Math.Score[student_scores$Test.Preparation.Course=="completed"],
       col = "red")
qqnorm(student_scores$Math.Score[student_scores$Test.Preparation.Course=="none"])
qqline(student_scores$Math.Score[student_scores$Test.Preparation.Course=="none"],
       col = "red")

t.test(x = student_scores$Mean.Score[student_scores$Test.Preparation.Course == "completed"], 
       y = student_scores$Mean.Score[student_scores$Test.Preparation.Course == "none"],
       mu = 0, 
       alternative = "greater")

# EXERCISE: Inference with a new dataset
data("mtcars")
summary(mtcars)
?mtcars

mtcars %>% group_by(am) %>% summarise(mean_mpg = mean(mpg))

## ANOVA
sd.high.school <- round(sd(student_scores$Mean.Score[student_scores$Parental.Education.Level 
                                                     == "high school"]), 3)
sd.bachelor <- round(sd(student_scores$Mean.Score[student_scores$Parental.Education.Level 
                                                  == "bachelor's degree"]), 3)
sd.master <- round(sd(student_scores$Mean.Score[student_scores$Parental.Education.Level 
                                                == "master's degree"]), 3)
c(sd.high.school, sd.bachelor, sd.master)

score.aov <- aov(formula = Mean.Score ~ Parental.Education.Level, data = student_scores)
summary(score.aov) 

?pairwise.t.test
pairwise.t.test(x = student_scores$Mean.Score, 
                g = student_scores$Parental.Education.Level)

## Simple linear regression
par(mfrow = c(1,1))
ggplot(student_scores) + geom_point(aes(x = Reading.Score, y = Writing.Score))

my.lr <- lm(Writing.Score ~ Reading.Score, data = student_scores)
summary(my.lr)
confint(my.lr)

plot(student_scores$Reading.Score, student_scores$Writing.Score, 
     xlab = "Reading Score", ylab = "Writing Score",
     main = "Writing score vs Reading score with a fitted regression line in red"
)
abline(my.lr, col = "red", lwd = 2)

# Checking assumptions
plot(my.lr)

bptest(my.lr) # test for heteroskedasticity
shapiro.test(resid(my.lr)) # check for normality of residuals

## Multiple linear regression
my.mlr <- lm(Writing.Score ~ Reading.Score + Test.Preparation.Course, data = student_scores)
summary(my.mlr)

# EXERCISE: Multiple linear regression with mtcars
cor(mtcars) # check for high correlation


# Check the models for multicollinearity
install.packages("car")
library(car) # name is unrelated!
car::vif(mod_cars)
car::vif(mod_cars_2)

# F-test to compare models
anova(mod_cars, mod_cars_2)
