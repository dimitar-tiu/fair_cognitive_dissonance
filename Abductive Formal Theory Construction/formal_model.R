# Set random seed
set.seed(1080749685)
# Set simulation parameters
n <- 100
# Simulate exogenous nodes
decision <- rnorm(n = n)
# Simulate endogenous nodes
attractiveness_discrepancy <- -(0.04 * decision) + rnorm(n = n)
decision_confidence <- 0.26 * decision + rnorm(n = n)
seeking_confirming_information <- -(0.38 * decision) + rnorm(n = n)
dissonance <- 0.24 * decision_confidence - (0.1 * attractiveness_discrepancy +      0.25 * seeking_confirming_information + 0.32 * decision) + rnorm(n = n)
df <- data.frame(
attractiveness_discrepancy = attractiveness_discrepancy,
decision = decision,
decision_confidence = decision_confidence,
dissonance = dissonance,
seeking_confirming_information = seeking_confirming_information
)
desc <- worcs::descriptives(df)
print(desc, digits = 2)
plot(density(df$intrinsic_motivation))
summary(lm(dissonance~decision, df))
plot(df$decision, df$dissonance)
abline(lm(decision ~ dissonance, df))
summary(lm(attractiveness_discrepancy ~ decision, data = df))
summary(lm(decision_confidence ~ decision, data = df))
summary(lm(seeking_confirming_information ~ decision, data = df))
summary(lm(dissonance ~ attractiveness_discrepancy, data = df))
summary(lm(dissonance ~ decision_confidence, data = df))
summary(lm(dissonance ~ seeking_confirming_information, data = df))