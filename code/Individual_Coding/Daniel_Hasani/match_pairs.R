# Analysis: Matched pairs for home advantage
# Author: Daniel Hasani
# Purpose: Week 9, compare winning at home and away against the same opponent using McNemar's test and conditional logistic regression.

library(survival)
matches <- read.csv("data/ashford_matches.csv", header = T)
matches$home <- ifelse(matches$home_away == "Home", 1, 0)
matches$win <- ifelse(matches$goals_scored > matches$goals_conceded, 1, 0)
#each opponent played once home and once away
table(table(matches$opponent_rank, matches$home))
#paired table
pairs <- merge(matches[matches$home == 1, ], matches[matches$home == 0, ], by = "opponent_rank", suffixes = c(".h", ".a"))
tab <- table(home = pairs$win.h, away = pairs$win.a)
tab
#McNemar, with and without correction, and exact
mcnemar.test(tab)
mcnemar.test(tab, correct = F)
binom.test(tab["1", "0"], tab["1", "0"] + tab["0", "1"])
#conditional logistic
clr.fit <- clogit(win ~ home + strata(opponent_rank), data = matches)
summary(clr.fit)
#unmatched for comparison
glm.fit <- glm(win ~ home + opponent_rank, family = binomial, data = matches)
exp(cbind(coef(glm.fit), confint.default(glm.fit)))
#without match 8
summary(clogit(win ~ home + strata(opponent_rank), data = matches[-8, ]))

#Won only at home against 11 opponents and only away against 3 (OR 3.67), borderline evidence (McNemar p = 0.061) from 14 discordant pairs
