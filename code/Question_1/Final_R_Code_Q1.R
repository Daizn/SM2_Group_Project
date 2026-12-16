# Analysis: Q1 final code - training load, age and injury
# Author: Nuuh Muhammad, Yurii Simkiv
# Purpose: Complete analysis for Question 1, combining q1_week3.R, q1_week4.R, q1_week6_8.R and Q1_yurii.R,
# keeping only the parts used in the report.

#data
players <- read.csv("data/league_players.csv")
players$age_band <- cut(players$age, breaks = c(0, 22, 26, 100), labels = c("<=22", "23-26", "27+"))
players$load_group <- factor(ifelse(players$training_load >= 4, "High", "Low"), levels = c("Low", "High"))
players$high <- ifelse(players$training_load >= 4, 1, 0)
players$age_c <- players$age - 25
players$team <- factor(players$team)

#missing values, number of clubs and number injured
colSums(is.na(players))
nlevels(players$team)
sum(players$injured)

#injury rates overall, by age band and by load group
mean(players$injured)
tapply(players$injured, players$age_band, mean)
tapply(players$injured, players$load_group, mean)
rates <- tapply(players$injured, list(players$load_group, players$age_band), mean)
round(rates, 3)
barplot(rates, beside = T, col = c("grey50", "red3"), xlab = "Age band", ylab = "Injury rate",
        legend.text = rownames(rates), args.legend = list(x = "topleft"))

#three way table (load group, injured, age band) and the marginal table
tab3 <- table(players$load_group, players$injured, players$age_band)
tab3
marg <- apply(tab3, c(1, 2), sum)

#odds ratios of high vs low load with 95% conf int, ignoring age and within each age band
or <- function(t) (t[2, 2] * t[1, 1]) / (t[2, 1] * t[1, 2])
or.ci <- function(t) {
  l <- log(or(t))
  se <- sqrt(sum(1 / t))
  round(exp(c(l, l - 1.96 * se, l + 1.96 * se)), 2)
}
or.ci(marg)
sapply(1:3, function(k) or.ci(tab3[, , k]))

#Woolf test of a common odds ratio (2 df)
lor <- sapply(1:3, function(k) log(or(tab3[, , k])))
w <- sapply(1:3, function(k) 1 / sum(1 / tab3[, , k]))
X2 <- sum(w * (lor - sum(w * lor) / sum(w))^2)
c(X2 = X2, p = 1 - pchisq(X2, 2))

#Mantel-Haenszel common odds ratio
mantelhaen.test(tab3)

#training load as a number, a factor and a high load indicator
add.num <- glm(injured ~ age_c + prev_injuries + training_load, family = binomial, data = players)
add.fac <- update(add.num, . ~ . - training_load + factor(training_load))
add.high <- update(add.num, . ~ . - training_load + high)
AIC(add.num, add.fac, add.high)

#odds ratio from a linear combination of coefficients, with 95% conf int
ci <- function(m, L) {
  e <- sum(L * coef(m))
  se <- sqrt(c(t(L) %*% vcov(m) %*% L))
  round(exp(c(e, e - 1.96 * se, e + 1.96 * se)), 2)
}

#age band by high load interaction
band.add <- glm(injured ~ age_band + high + prev_injuries, family = binomial, data = players)
band.int <- glm(injured ~ age_band * high + prev_injuries, family = binomial, data = players)
anova(band.add, band.int, test = "Chisq")
nm <- names(coef(band.int))
ci(band.int, nm == "high")
ci(band.int, nm %in% c("high", "age_band23-26:high"))
ci(band.int, nm %in% c("high", "age_band27+:high"))

#age (centred at 25) by training load interaction
load.int <- glm(injured ~ age_c * training_load + prev_injuries, family = binomial, data = players)
anova(add.num, load.int, test = "Chisq")
AIC(add.num, band.int, load.int)
round(coef(load.int), 3)

#training load odds ratio at ages 22, 26 and 30
or.age <- function(m, age) {
  nm <- names(coef(m))
  ci(m, (nm == "training_load") + (age - 25) * (nm == "age_c:training_load"))
}
sapply(c(22, 26, 30), or.age, m = load.int)

#odds ratio for each extra previous injury
ci(load.int, names(coef(load.int)) == "prev_injuries")

#estimated probability of injury at load 2 and 5, ages 22 and 30, with the median number of previous injuries
new <- expand.grid(training_load = c(2, 5), age = c(22, 30), prev_injuries = median(players$prev_injuries))
new$age_c <- new$age - 25
cbind(new, p = round(predict(load.int, new, type = "response"), 2))

#training load by previous injuries interaction
load.prev <- update(load.int, . ~ . + training_load:prev_injuries)
anova(load.int, load.prev, test = "Chisq")
AIC(load.int, load.prev)

#club sensitivity
load.club <- update(load.int, . ~ . + team)
anova(load.int, load.club, test = "Chisq")
sapply(c(22, 26, 30), or.age, m = load.club)

#observed and expected injuries for each club
club.tab <- cbind(observed = tapply(players$injured, players$team, sum),
                  expected = round(tapply(fitted(load.int), players$team, sum), 1))
club.tab[order(club.tab[, 1] - club.tab[, 2], decreasing = T), ]

#refit without the five most influential players
cook <- cooks.distance(load.int)
top5 <- order(cook, decreasing = T)[1:5]
load.sens <- update(load.int, data = players[-top5, ])
rbind(original = summary(load.int)$coef["age_c:training_load", ],
      without.top5 = summary(load.sens)$coef["age_c:training_load", ])

#observed and expected injuries in ten groups of predicted risk
p.hat <- fitted(load.int)
decile <- ceiling(10 * rank(p.hat, ties.method = "first") / length(p.hat))
obs <- tapply(players$injured, decile, sum)
expd <- tapply(p.hat, decile, sum)
n <- tapply(players$injured, decile, length)
cbind(n, observed = obs, expected = round(expd, 1))
HL <- sum((obs - expd)^2 / (expd * (1 - expd / n)))
c(X2 = HL, p = pchisq(HL, 8, lower.tail = F))
