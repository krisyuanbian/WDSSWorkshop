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
# make categorical variables factors
student_scores$Gender <- as.factor(student_scores$Gender)
student_scores$Parental.Education.Level <- as.factor(student_scores$Parental.Education.Level)
student_scores$Test.Preparation.Course <- as.factor(student_scores$Test.Preparation.Course)
summary(student_scores)

# fixing the typos
sum(student_scores$Math.Score > 100) # only one student
which(student_scores$Math.Score > 100)
student_scores[62,]
# Change math score to a 52
student_scores$Math.Score[62] <- 52 # ARROW: ALT - (Windows) or OPTION - (Mac)
summary(student_scores)

# Outliers and inter-quartile range
IQR <- quantile(student_scores$Math.Score, probs = 0.75) - quantile(student_scores$Math.Score, probs = 0.25)
lower.bound <- quantile(student_scores$Math.Score, probs = 0.25) - 1.5*IQR
upper.bound <- quantile(student_scores$Math.Score, probs = 0.75) + 1.5*IQR
sum(student_scores$Math.Score < lower.bound)

# Boxplots  identify outliers the same way
ggplot(student_scores) + geom_boxplot(aes(Math.Score)) + coord_flip()
# Base R
boxplot(student_scores$Math.Score, main = "Boxplot of math scores")
boxplot(student_scores$Reading.Score, main = "Boxplot of reading scores")
boxplot(student_scores$Writing.Score, main = "Boxplot of writing scores")

# Remove that outlier in math score
student_scores %>% filter(Math.Score > upper.bound | Math.Score < lower.bound) # OR
nrow(student_scores)
student_scores <- student_scores %>% filter(Math.Score < upper.bound & Math.Score > lower.bound)
nrow(student_scores)

# Base R: Find the index of the outliers
# ind <- which(student_scores$Math.Score > upper.bound | student_scores$Math.Score < lower.bound)

# Education level
# Base R
student_scores$Parental.Education.Level[student_scores$Parental.Education.Level == "bachelors degree"] <- "bachelor's degree"
# Delete empty factor or category
student_scores$Parental.Education.Level <- droplevels(student_scores$Parental.Education.Level)
student_scores <- droplevels(student_scores)
summary(student_scores)

# Tidyverse: Use forcats::fct_collapse
# student_scores$Parental.Education.Level <- fct_collapse(student_scores$Parental.Education.Level,
# "bachelor's degree" = c("bachelors degree", "bachelor's degree"))

# MISSING DATA
# Two missing values: Missing the Test.Preparation.Course, missing a writing score
# Assign most common value
student_scores$Test.Preparation.Course[which(is.na(student_scores$Test.Preparation.Course))] <- "none"
summary(student_scores)
# tidyverse:
# student_scores <- students_scores %>% replace_na(list(Test.Preparation.Course = "none"))
# Remove these rows from dataset (NOT the same as the line before):
# student_scores <- student_scores %>% filter(!is.na(Test.Preparation.Course))

# Replace missing writing score: Using the median
median(student_scores$Writing.Score)
median(student_scores$Writing.Score, na.rm = TRUE)

# EXERCISE: Replace the missing writing score with the median writing score
which(is.na(student_scores$Writing.Score)) # row 17
student_scores$Writing.Score[which(is.na(student_scores$Writing.Score))] 
student_scores$Writing.Score[which(is.na(student_scores$Writing.Score))] <- median(student_scores$Writing.Score, na.rm = TRUE)
summary(student_scores)
write.csv(student_scores, "student_scores_new.csv")

# DATA VISUALIZATION

corr <- round(cor(student_scores[,4:6]), 2)
ggcorrplot(corr, type = "upper", lab = TRUE,
           title = "Correlation between test scores")

# Base R
student_scores$Mean.Score <- apply(student_scores[,4:6], 1, mean)
summary(student_scores)
# Tidyverse
student_scores <- student_scores %>% mutate(Mean.Score = rowMeans(cbind(Math.Score, Reading.Score, Writing.Score)))

# Boxplot
ggplot(student_scores, aes(x = Parental.Education.Level, y = Mean.Score, fill = Parental.Education.Level)) +
  geom_boxplot(outlier.colour = "magenta", outlier.shape = 4, outlier.size = 3) +
  ggtitle("Boxplot of mean score based on parental education level")

ggplot(student_scores, aes(x = Parental.Education.Level, y = Mean.Score)) +
  geom_boxplot(outlier.colour = "magenta", outlier.shape = 4, outlier.size = 3) +
  ggtitle("Boxplot of mean score based on parental education level")

# Do students perform better if they take a course?
ggplot(student_scores) + geom_boxplot(aes(Test.Preparation.Course, Mean.Score))

# Bar chart
ggplot(student_scores) +
  geom_bar(aes(Test.Preparation.Course, Mean.Score), position = "dodge", stat = "summary")

# Does this change based on gender?
ggplot(student_scores) +
  geom_bar(aes(Test.Preparation.Course, Mean.Score, fill = Gender),
           position = "dodge", stat = "summary") +
  scale_fill_manual(values = c("steelblue","limegreen"))

# EXERCISE: What is the relationship between reading score and writing score?
# Different colours for students who did and did not take a test prep course.
# ?geom_point
# Starting point:
# ggplot(student_scores) + geom_point(aes(x = ?, y = ?))
ggplot(student_scores) + geom_point(aes(x = Reading.Score, y = Writing.Score))

ggplot(student_scores) + geom_point(aes(x = Reading.Score, y = Writing.Score, 
                                        col = Test.Preparation.Course)) # color!


# INFERENCE

# t-test for population mean

# Test for normality
qqnorm(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"])
qqline(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"],
       col = "purple")
length(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"])
# 59 -> assume normality

t.test(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"],
       mu = 70,
       alternative = "greater")

# What is the mean score for students whose parents have a masters degree?

t.test(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"],
       alternative = "two.sided",
       conf.level = 0.99)

# Two-sample t-test
par(mfrow = c(1,2))
qqnorm(student_scores$Mean.Score[student_scores$Test.Preparation.Course == 
                                   "completed"])
qqline(student_scores$Mean.Score[student_scores$Test.Preparation.Course == 
                                   "completed"], col = "orange")

qqnorm(student_scores$Mean.Score[student_scores$Test.Preparation.Course == "none"])
qqline(student_scores$Mean.Score[student_scores$Test.Preparation.Course == "none"], 
       col = "navy")

t.test(x = student_scores$Mean.Score[student_scores$Test.Preparation.Course == 
                                       "completed"],
       y = student_scores$Mean.Score[student_scores$Test.Preparation.Course == "none"],
       mu = 0,
       alternative = "greater")

# EXERCISE: Two-sample t-test with a new dataset
data("mtcars") # Motor Trends Cars
summary(mtcars)
?mtcars

mtcars %>% group_by(am) %>% summarise(mean_mpg = mean(mpg))

# "two.sided" means not equal

# one vector is x = mtcars$mpg[mtcars$am == 0]
# one vector is y = mtcars$mpg[mtcars$am == 1]
# mu = 0
# alternative = "two.sided"

t.test(x = mtcars$mpg[mtcars$am == 0],
       y = mtcars$mpg[mtcars$am == 1],
       mu = 0,
       alternative = "two.sided")

t.test(y = mtcars$mpg[mtcars$am == 0],
       x = mtcars$mpg[mtcars$am == 1],
       mu = 0,
       alternative = "two.sided")
# More simply
t.test(mpg ~ am, data = mtcars, alternative = "two.sided")

# ANOVA: ANalysis Of VAriance

summary(student_scores$Parental.Education.Level)
qqnorm(student_scores$Mean.Score[student_scores$Parental.Education.Level == "high school"])
par(mfrow = c(1,1))

# Comparing standard errors
sd.high.school <- sd(student_scores$Mean.Score[student_scores$Parental.Education.Level == "high school"])
sd.bachelor <- sd(student_scores$Mean.Score[student_scores$Parental.Education.Level == "bachelor's degree"])
sd.master <- sd(student_scores$Mean.Score[student_scores$Parental.Education.Level == "master's degree"])
c(sd.high.school, sd.bachelor, sd.master) # looks alright

score.aov <- aov(formula = Mean.Score ~ Parental.Education.Level,
                 data = student_scores)
summary(score.aov)

# Pairwise t-test
?pairwise.t.test
pairwise.t.test(x = student_scores$Mean.Score,
                g = student_scores$Parental.Education.Level)

# Simple linear regression

ggplot(student_scores) + geom_point(aes(x = Reading.Score, y = Writing.Score))

my.lr <- lm(Writing.Score ~ Reading.Score, data = student_scores)
summary(my.lr)

plot(student_scores$Reading.Score, student_scores$Writing.Score,
     xlab = "Reading Score", ylab = "Writing Score")
abline(my.lr, col = "red", lwd = 2)

# Checking assumptions
plot(my.lr)

# Test for 

bptest(my.lr) # no evidence against null hypothesis of homeskedasticity

# Normality of residuals
# Null: normally distributed
shapiro.test(resid(my.lr))


# Multiple linear regression with mtcars
cor(mtcars) # check the correlation
# no concerns about high correlation
mod_cars <- lm(mpg ~ am + hp, data = mtcars)
summary(mod_cars)
plot(mod_cars)

 # We check the correlation to determine if it's inflating variance
library(car)
car::vif(mod_cars)

mod_cars2 <- lm(mpg ~ am + hp + wt + cyl, data = mtcars)
car::vif(mod_cars2)
