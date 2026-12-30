# Analysis: Q1 - training load, age and injury
# Author: Yurii Simkiv
# Purpose: Check how much the gap between loads 2 and 5 changes with age
# Based on Q1_yurii.R and the group's Q1 model. Run from SM2_Group_Project.

# Step 1: Check the numbers behind Figure 1

players <- read.csv("data/league_players.csv")
players$age_c <- players$age - 25
players$age_band <- cut(players$age, c(0, 22, 26, Inf),
                        labels = c("Up to 22", "23-26", "27+"))
players$high_load <- players$training_load >= 4

stopifnot(!anyNA(players), all(players$injured %in% 0:1))

# Only 5 of the 52 younger players on high load were injured
observed <- aggregate(cbind(injuries = injured, players = n) ~ age_band + high_load,
                      data = transform(players, n = 1), FUN = sum)
names(observed)[1:2] <- c("band", "high")
observed$rate_pct <- 100 * observed$injuries / observed$players
print(observed)

rates <- with(players, tapply(injured, list(age_band, high_load), mean))
by_load <- with(players, tapply(injured, training_load, mean))
by_history <- with(players, tapply(injured, pmin(prev_injuries, 3), mean))
older <- players$age >= 27 & players$high_load
ashford <- players$team == "Ashford United"

# Step 2: Same models as before, plus load x previous injuries

model_add <- glm(injured ~ age_c + training_load + prev_injuries,
                 data = players, family = binomial)

model_int <- glm(injured ~ age_c * training_load + prev_injuries,
                 data = players, family = binomial)

model_load_prev <- update(model_int, . ~ . + training_load:prev_injuries)

model_no_prev <- update(model_int, . ~ . - prev_injuries)
model_other <- update(model_int, . ~ . + minutes_played + position + bmi)
model_factor_int <- update(model_int, . ~ age_c * factor(training_load) + prev_injuries)

# Pull out the three numbers needed for each row in Table 1
lrt <- function(smaller, larger) {
  test <- anova(smaller, larger, test = "Chisq")
  c(LR = test$Deviance[2], df = test$Df[2], p = test[["Pr(>Chi)"]][2])
}

tests <- rbind(
  age_load = lrt(model_add, model_int),
  history = lrt(model_no_prev, model_int),
  other_terms = lrt(model_int, model_other),
  categorical_load = lrt(model_int, model_factor_int),
  history_load = lrt(model_int, model_load_prev)
)
print(tests)

# Step 3: Compare loads 2 and 5 for the same player profile
# One previous injury is the median. Use the same ages as in my first OR table.

ages <- c(22, 26, 30)
stopifnot(median(players$prev_injuries) == 1)

compare_loads <- function(model, previous = 1) {
  new_players <- data.frame(
    age_c = rep(ages - 25, each = 2),
    training_load = rep(c(2, 5), length(ages)),
    prev_injuries = previous
  )

  beta <- coef(model)
  V <- vcov(model)
  X <- model.matrix(delete.response(terms(model)), new_players)
  log_odds <- drop(X %*% beta)
  p <- plogis(log_odds)

  # The same coefficients go into each prediction, so keep their covariance
  interval <- function(estimate, change) {
    SE <- sqrt(rowSums((change %*% V) * change))
    margin <- qnorm(0.975) * SE
    cbind(estimate, lower = estimate - margin, upper = estimate + margin)
  }

  risk <- 100 * plogis(interval(log_odds, X))
  rownames(risk) <- paste(new_players$age_c + 25, new_players$training_load, sep = " / ")

  load2 <- which(new_players$training_load == 2)
  load5 <- which(new_players$training_load == 5)

  # Loads 2 and 5 are three points apart. The OR is for one point.
  change <- (X[load5, ] - X[load2, ]) / 3
  OR <- exp(interval(drop(change %*% beta), change))
  rownames(OR) <- ages

  # Delta method for the difference in probabilities
  gap <- p[load5] - p[load2]
  gradient <- X * (p * (1 - p))
  gap_gradient <- gradient[load5, ] - gradient[load2, ]

  # Last row compares the gap at 30 with the gap at 22
  differences <- 100 * interval(
    c(gap, gap[3] - gap[1]),
    rbind(gap_gradient, gap_gradient[3, ] - gap_gradient[1, ])
  )
  rownames(differences) <- c(paste("Age", ages), "30 minus 22")

  list(risk = risk, differences = differences, OR = OR)
}

main <- compare_loads(model_int)
extended <- compare_loads(model_load_prev)
print(round(main$differences, 1))
print(round(extended$differences, 1))

# At age 30 the extra interaction also lets the OR vary with injury history
OR_history <- rbind(None = compare_loads(model_load_prev, 0)$OR["30", ],
                    One = extended$OR["30", ],
                    Two = compare_loads(model_load_prev, 2)$OR["30", ])

# Step 4: Check the fit again
# My first script split ties by row order. Here equal risks stay together.

check_fit <- function(model, groups = 10) {
  p_hat <- fitted(model)
  cuts <- unique(quantile(p_hat, seq(0, 1, length.out = groups + 1)))
  group <- cut(p_hat, cuts, include.lowest = TRUE)

  n <- as.numeric(table(group))
  obs <- as.numeric(tapply(model$y, group, sum))
  expected <- as.numeric(tapply(p_hat, group, sum))
  HL_stat <- sum((obs - expected)^2 / (expected * (1 - expected / n)))
  df <- length(n) - 2
  p_value <- pchisq(HL_stat, df, lower.tail = FALSE)

  list(counts = data.frame(group = seq_along(n), n, obs, expected),
       test = c(X2 = HL_stat, df = df, p = p_value))
}

fit_main <- check_fit(model_int)
fit_extra <- check_fit(model_load_prev)
gof_table <- rbind(main = fit_main$test, extended = fit_extra$test)
print(gof_table)

# Does using ten groups make a difference?
group_checks <- data.frame(groups = 5:25, main = NA_real_, extended = NA_real_)
for (i in seq_len(nrow(group_checks))) {
  g <- group_checks$groups[i]
  group_checks$main[i] <- check_fit(model_int, g)$test["p"]
  group_checks$extended[i] <- check_fit(model_load_prev, g)$test["p"]
}

# Step 5: Leave out one club at a time
# Predict only for the club left out. Recheck the age comparison on the other 23.

clubs <- unique(players$team)
models <- list(additive = model_add, age_load = model_int,
               both_interactions = model_load_prev)
predicted <- matrix(NA_real_, nrow(players), length(models),
                    dimnames = list(NULL, names(models)))
club_checks <- matrix(NA_real_, length(clubs), 4,
                      dimnames = list(clubs, rownames(main$differences)))

for (club in clubs) {
  left_out <- players$team == club
  for (m in names(models)) {
    model <- update(models[[m]], data = players[!left_out, ])
    stopifnot(model$converged)
    predicted[left_out, m] <- predict(model, players[left_out, ], type = "response")

    if (m == "age_load") {
      club_checks[club, ] <- compare_loads(model)$differences[, "estimate"]
    }
  }
}

stopifnot(!anyNA(predicted), !anyNA(club_checks))
print(range(club_checks[, "30 minus 22"]))
print(club_checks["Ashford United", ])

# Brier score is the average squared error for the players left out
model_table <- data.frame(
  AIC = sapply(models, AIC),
  Brier = colMeans((predicted - players$injured)^2),
  age_difference_pp = c(compare_loads(model_add)$differences[4, 1],
                        main$differences[4, 1], extended$differences[4, 1])
)
print(model_table)

# Club jackknife interval as a check on the first interval
n_clubs <- length(clubs)
SE <- (n_clubs - 1) / sqrt(n_clubs) * apply(club_checks, 2, sd)
margin <- qt(0.975, n_clubs - 1) * SE
est <- main$differences[, "estimate"]
club_intervals <- cbind(est, lower = est - margin, upper = est + margin)

# Step 6: Check the five largest Cook's distances and allow for club effects

top5 <- order(cooks.distance(model_int), decreasing = TRUE)[1:5]
players_sens <- players[-top5, ]
without_5 <- lrt(update(model_add, data = players_sens),
                 update(model_int, data = players_sens))

# Centre age at 30 here so the load coefficient gives the OR at 30
model_club <- update(model_int, . ~ I(age - 30) * training_load + prev_injuries + factor(team))
club_OR <- exp(coef(model_club)["training_load"])

# Step 7: Save the tables separately from the original Q1 results

out <- "outputs/Question_1/Yurii_Q1"
if (dir.exists(out)) {
  out <- tempfile("Yurii_Q1_", tmpdir = "outputs/Question_1")
}
dir.create(out, recursive = TRUE)

save_table <- function(results, name) {
  write.csv(results, file.path(out, name), row.names = FALSE)
}

risk_table <- function(results, model) {
  data.frame(model, age = rep(ages, each = 2), previous_injuries = 1,
             load = rep(c(2, 5), length(ages)),
             risk_pct = results$risk[, 1], lower_pct = results$risk[, 2],
             upper_pct = results$risk[, 3], row.names = NULL)
}

risks <- rbind(risk_table(main, "main"), risk_table(extended, "extended"))
differences <- rbind(
  data.frame(model = "main", comparison = rownames(main$differences), main$differences),
  data.frame(model = "extended", comparison = rownames(extended$differences), extended$differences)
)
OR_table <- rbind(data.frame(model = "main", comparison = ages, main$OR),
                  data.frame(model = "extended", comparison = ages, extended$OR))
counts <- rbind(data.frame(model = "main", fit_main$counts),
                data.frame(model = "extended", fit_extra$counts))

save_table(observed, "Q1_observed.csv")
save_table(data.frame(term = rownames(tests), tests), "Q1_table1.csv")
save_table(risks, "Q1_risks_both_models.csv")
save_table(differences, "Q1_differences_pp.csv")
save_table(OR_table, "Q1_odds_ratios.csv")
save_table(data.frame(model = rownames(gof_table), gof_table), "Q1_grouped_tests.csv")
save_table(counts, "Q1_grouped_counts.csv")
save_table(group_checks, "Q1_grouping_sensitivity.csv")
save_table(data.frame(model = names(models), model_table), "Q1_model_comparison.csv")
save_table(data.frame(club_removed = clubs, club_checks, check.names = FALSE),
           "Q1_club_checks.csv")
save_table(data.frame(comparison = rownames(club_intervals), club_intervals),
           "Q1_club_intervals_pp.csv")

# Keep the extra checks together so they can be read without running R
results <- capture.output({
  cat("Q1 - Training load, age and injury\n")
  cat(nrow(players), "players,", n_clubs, "clubs,", sum(players$injured), "injuries\n")
  cat("Age range", range(players$age), "   Missing values", sum(is.na(players)), "\n")
  print(observed)
  cat("\nInjury rates by load, then by previous injuries (3 includes 3 or more)\n")
  print(by_load)
  print(by_history)

  cat("\nPlayers aged 27 or over on loads 4 and 5\n")
  print(c(players = sum(older), injured = sum(players$injured[older]),
          expected = sum(fitted(model_int)[older]), held_out = sum(predicted[older, "age_load"])))
  print(c(share_players = mean(older), share_injured = sum(players$injured[older]) / sum(players$injured)))
  print(c(Ashford = sum(older & ashford), injured = sum(players$injured[older & ashford])))

  cat("\nCoefficients and likelihood ratio tests\n")
  print(coef(model_int))
  print(coef(model_load_prev))
  print(tests)
  cat("\nOdds ratio per previous injury and change in the load OR per year of age\n")
  print(exp(cbind(OR = coef(model_int), confint.default(model_int)))[c("prev_injuries", "age_c:training_load"), ])

  cat("\nMain model, then extended model. One previous injury, 95% intervals.\n")
  cat("Risk in percent by age / load, differences in points, odds ratios per load point\n")
  print(main)
  print(extended)
  cat("\nLoad OR at 30 by previous injuries in the extended model\n")
  print(OR_history)

  cat("\nGrouped test and counts for both models, then p-values for 5 to 25 groups\n")
  print(gof_table)
  print(counts)
  print(group_checks)
  cat("\nAge x load test without the five highest Cook's distances\n")
  print(without_5)
  cat("\nLoad OR at 30 allowing for club effects\n")
  print(club_OR)
  cat("\nModel comparison and checks leaving clubs out\n")
  print(model_table)
  print(apply(club_checks, 2, range))
  print(club_checks["Ashford United", ])
  cat("\nClub jackknife intervals in percentage points\n")
  print(club_intervals)
})
writeLines(results, file.path(out, "Q1_calculations.txt"))

# Step 8: Figure 1 for the revised Q1

pdf(file.path(out, "Q1_figure.pdf"), width = 6.68, height = 1.84, pointsize = 11,
    family = "Helvetica", useDingbats = FALSE)
par(mfrow = c(1, 2), mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", bty = "n")
row_y <- c(66, 44, 22)

# Injury rates by age band
plot.new()
plot.window(c(-16, 46), c(-7, 131))
text(-15, 119, "Observed injury rates", adj = 0, font = 2)
points(c(-13, 12), c(94, 94), pch = c(1, 16), cex = 0.93)
text(c(-10, 15), 94, c("Loads 1-3", "Loads 4-5"), adj = 0, cex = 1)
for (i in 1:3) {
  text(-15, row_y[i], rownames(rates)[i], adj = 0, cex = 1)
  segments(0, row_y[i], 40, row_y[i], col = "grey88")
  segments(100*rates[i, 1], row_y[i], 100*rates[i, 2], row_y[i], lwd = 1.6)
  points(100*rates[i, ], rep(row_y[i], 2), pch = 21, bg = c("white", "black"),
         cex = 1.05, lwd = 1.2)
}
text(seq(0, 40, 10), 1, paste0(seq(0, 40, 10), "%"), cex = 1)

# Load 5 minus load 2, with the 95% intervals
plot.new()
plot.window(c(-46, 74), c(-7, 131))
text(-42, 119, "Estimated risk difference", adj = 0, font = 2)
text(-42, 94, "Load 5 minus load 2, percentage points", adj = 0, cex = 1)
plot_data <- main$differences[1:3, ]
text(-42, row_y, rownames(plot_data), adj = 0, cex = 1)
segments(-17, row_y, 65, row_y, col = "grey88")
segments(0, 12, 0, 76, col = "grey40", lty = 2)
segments(plot_data[, 2], row_y, plot_data[, 3], row_y, lwd = 1.5)
segments(plot_data[, 2], row_y-3, plot_data[, 2], row_y+3)
segments(plot_data[, 3], row_y-3, plot_data[, 3], row_y+3)
points(plot_data[, 1], row_y, pch = 16, cex = 1.05)
text(seq(-10, 60, 10), 1, seq(-10, 60, 10), cex = 1)
invisible(dev.off())
message("Saved Q1 calculations in ", out)
