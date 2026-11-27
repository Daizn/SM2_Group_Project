# Analysis: Linear model for BMI with an interaction, transformation and prediction
# Author: Daniel Hasani
# Purpose: interaction F-test, selection by F-tests, diagnostics, Box-Cox and prediction intervals for BMI.
library(MASS)
players <- read.csv("data/league_players.csv", header = T)
players$position <- factor(players$position, levels = c("DEF", "GK", "MID", "FWD"))
players$mins <- players$minutes_played / 1000
#bmi
boxplot(bmi ~ position, data = players, xlab = "Position", ylab = "BMI")
#interaction plot
players$age_group <- cut(players$age, breaks = quantile(players$age, c(0, 1/3, 2/3, 1)), include.lowest = T)
interaction.plot(players$age_group, players$position, players$bmi, xlab = "Age group", ylab = "Mean BMI", trace.label = "Position")
#pos x age
bmi.int <- lm(bmi ~ position * age, data = players)
bmi.add <- lm(bmi ~ position + age, data = players)
anova(bmi.add, bmi.int)
# F-test
F.int <- ((deviance(bmi.add) - deviance(bmi.int)) / 3) / (deviance(bmi.int) / df.residual(bmi.int))
1 - pf(F.int, 3, df.residual(bmi.int))
#drop terms
bmi.full <- lm(bmi ~ position + age + mins + prev_injuries, data = players)
drop1(bmi.full, test = "F")
bmi.fit <- update(bmi.full, . ~ . - mins - prev_injuries - age)
drop1(bmi.fit, test = "F")
#leverage outliers and Cook's distance
sum(hatvalues(bmi.fit) > 2 * mean(hatvalues(bmi.fit)))
rstudent(bmi.fit)[abs(rstudent(bmi.fit)) > 3]
par(mfrow = c(1, 2))
plot(fitted(bmi.fit), rstudent(bmi.fit), xlab = "Fitted values", ylab = "Studentised residuals")
abline(h = 0, lty = 2)
qqnorm(rstudent(bmi.fit))
qqline(rstudent(bmi.fit))
par(mfrow = c(1, 1))
plot(cooks.distance(bmi.fit), type = "h", xlab = "Obs. number", ylab = "Cook's distance")
#Box-Cox
bc <- boxcox(bmi.full, lambda = seq(-3, 4, 0.05))
bc$x[which.max(bc$y)]
#conf and pred int by pos
new.data <- data.frame(position = levels(players$position))
predict(bmi.fit, new.data, interval = "confidence")
predict(bmi.fit, new.data, interval = "prediction")

#No position x age interaction (p = 0.27) and BMI not associated with any variable, no transformation needed
