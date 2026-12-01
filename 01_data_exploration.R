library(CASdatasets)
library(tidyverse)

data(freMTPL2freq)
data(freMTPL2sev)

frequency <- freMTPL2freq
severity <- freMTPL2sev

dim(frequency)
dim(severity)

head(frequency)
head(severity)

summary(frequency)
summary(severity)

total_policies <- nrow(frequency)
total_claims <- sum(frequency$ClaimNb)
total_exposure <- sum(frequency$Exposure)
total_losses <- sum(severity$ClaimAmount)

annual_frequency <- total_claims / total_exposure
average_severity <- mean(severity$ClaimAmount)
pure_premium <- total_losses / total_exposure

total_policies
total_claims
total_exposure
total_losses
annual_frequency
average_severity
pure_premium

colSums(is.na(frequency))
colSums(is.na(severity))
sum(duplicated(frequency$IDpol))
sum(frequency$Exposure <= 0)
sum(frequency$Exposure > 1)
sum(frequency$ClaimNb > 0)
total_claims - nrow(severity)

# Investigating unusual observations
summary(frequency$Exposure[frequency$Exposure > 1])

sum(frequency$VehAge > 50)

table(frequency$ClaimNb)

quantile(severity$ClaimAmount,
         probs = c(0.90, 0.95, 0.99, 0.999, 1))

sum(severity$ClaimAmount > 100000)

sum(severity$ClaimAmount > 1000000)

# Checking consistency between datasets
sum(!severity$IDpol %in% frequency$IDpol)

claim_check <- severity %>%
  count(IDpol, name = "ActualClaims")

policy_check <- frequency %>%
  left_join(claim_check, by = "IDpol") %>%
  mutate(ActualClaims = replace_na(ActualClaims, 0))

sum(policy_check$ClaimNb != policy_check$ActualClaims)

# Aggregate insurance losses by policy
policy_losses <- severity %>%
  group_by(IDpol) %>%
  summarise(TotalLoss = sum(ClaimAmount),
            .groups = "drop")

# Combine frequency and severity data
insurance <- frequency %>%
  left_join(policy_losses, by = "IDpol") %>%
  mutate(TotalLoss = replace_na(TotalLoss, 0))

dim(insurance)
head(insurance)
sum(insurance$TotalLoss)

# Driver age analysis
age_analysis <- insurance %>%
  mutate(AgeGroup = cut(DrivAge,
                        breaks = c(18, 25, 35, 45, 55,
                                   65, 75, Inf),
                        right = FALSE,
                        labels = c("18-24", "25-34",
                                   "35-44", "45-54",
                                   "55-64", "65-74", "75+"))) %>%
  group_by(AgeGroup) %>%
  summarise(
    Policies = n(),
    Claims = sum(ClaimNb),
    Exposure = sum(Exposure),
    TotalLoss = sum(TotalLoss),
    AnnualFrequency = Claims / Exposure,
    AverageSeverity = TotalLoss / Claims,
    PurePremium = TotalLoss / Exposure,
    .groups = "drop"
  )

print(age_analysis, width = Inf)
ggplot(age_analysis,
       aes(x = AgeGroup, y = AnnualFrequency)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = annual_frequency,
             linetype = "dashed",
             color = "red") +
  labs(title = "Annual Claim Frequency by Driver Age",
       x = "Driver Age Group",
       y = "Annual Claim Frequency") +
  theme_minimal()

# Assign age groups to individual policies
insurance <- insurance %>%
  mutate(AgeGroup = cut(DrivAge,
                        breaks = c(18, 25, 35, 45, 55,
                                   65, 75, Inf),
                        right = FALSE,
                        labels = c("18-24", "25-34",
                                   "35-44", "45-54",
                                   "55-64", "65-74", "75+")))

# Attach driver age groups to individual claims
claim_details <- severity %>%
  left_join(insurance %>% select(IDpol, AgeGroup),
            by = "IDpol")

# Analyze claim severity by driver age
severity_analysis <- claim_details %>%
  group_by(AgeGroup) %>%
  summarise(
    Claims = n(),
    MeanSeverity = mean(ClaimAmount),
    MedianSeverity = median(ClaimAmount),
    MaximumClaim = max(ClaimAmount),
    ClaimsOver100k = sum(ClaimAmount > 100000),
    ClaimsOver1M = sum(ClaimAmount > 1000000),
    CappedSeverity = mean(pmin(ClaimAmount, 100000)),
    .groups = "drop"
  )

print(severity_analysis, width = Inf)

# Identify the ten largest claims
largest_claims <- claim_details %>%
  arrange(desc(ClaimAmount)) %>%
  head(10)

print(largest_claims)

# Compare original and capped pure premiums
premium_sensitivity <- age_analysis %>%
  left_join(severity_analysis %>%
              select(AgeGroup, CappedSeverity),
            by = "AgeGroup") %>%
  mutate(
    CappedPremium = AnnualFrequency * CappedSeverity
  ) %>%
  select(AgeGroup, PurePremium, CappedPremium)

print(premium_sensitivity, width = Inf)

ggplot(severity_analysis,
       aes(x = AgeGroup)) +
  geom_col(aes(y = MeanSeverity,
               fill = "Original severity"),
           position = "dodge") +
  geom_col(aes(y = CappedSeverity,
               fill = "Capped severity"),
           width = 0.45) +
  scale_fill_manual(values = c(
    "Original severity" = "steelblue",
    "Capped severity" = "orange")) +
  labs(title = "Claim Severity Sensitivity by Driver Age",
       x = "Driver Age Group",
       y = "Average Claim Severity (EUR)",
       fill = "Severity Measure") +
  theme_minimal()
# Split data into training and testing sets
set.seed(123)

train_index <- sample.int(
  nrow(insurance),
  size = floor(0.8 * nrow(insurance))
)

train_data <- insurance[train_index, ]
test_data <- insurance[-train_index, ]

dim(train_data)
dim(test_data)
# Bonus-malus analysis
bonus_analysis <- train_data %>%
  mutate(BonusGroup = cut(
    BonusMalus,
    breaks = c(49, 50, 75, 100, 125, Inf),
    labels = c("50", "51-75", "76-100",
               "101-125", "126+")
  )) %>%
  group_by(BonusGroup) %>%
  summarise(
    Policies = n(),
    Claims = sum(ClaimNb),
    Exposure = sum(Exposure),
    TotalLoss = sum(TotalLoss),
    AnnualFrequency = Claims / Exposure,
    AverageSeverity = TotalLoss / Claims,
    PurePremium = TotalLoss / Exposure,
    .groups = "drop"
  )

print(bonus_analysis, width = Inf)
# Bonus-malus frequency visualization
train_frequency <- sum(train_data$ClaimNb) /
  sum(train_data$Exposure)

ggplot(bonus_analysis,
       aes(x = BonusGroup, y = AnnualFrequency)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = train_frequency,
             linetype = "dashed",
             color = "red") +
  labs(title = "Annual Claim Frequency by Bonus-Malus Score",
       x = "Bonus-Malus Score",
       y = "Annual Claim Frequency") +
  theme_minimal()
# Reusable actuarial statistics function
risk_summary <- function(data) {
  data %>%
    summarise(
      Policies = n(),
      Claims = sum(ClaimNb),
      Exposure = sum(Exposure),
      TotalLoss = sum(TotalLoss),
      AnnualFrequency = Claims / Exposure,
      AverageSeverity = TotalLoss / Claims,
      PurePremium = TotalLoss / Exposure,
      .groups = "drop"
    )
}
# Vehicle power analysis
power_analysis <- train_data %>%
  group_by(VehPower) %>%
  risk_summary()

print(power_analysis, width = Inf, n = Inf)

# Vehicle age analysis
vehicle_age_analysis <- train_data %>%
  mutate(VehicleAgeGroup = cut(
    VehAge,
    breaks = c(0, 3, 6, 11, 21, Inf),
    right = FALSE,
    labels = c("0-2", "3-5", "6-10", "11-20", "21+")
  )) %>%
  group_by(VehicleAgeGroup) %>%
  risk_summary()

print(vehicle_age_analysis, width = Inf)

# Population density analysis
density_analysis <- train_data %>%
  mutate(DensityGroup = cut(
    Density,
    breaks = c(0, 100, 500, 2000, Inf),
    include.lowest = TRUE,
    labels = c("0-100", "101-500",
               "501-2000", "2001+")
  )) %>%
  group_by(DensityGroup) %>%
  risk_summary()

print(density_analysis, width = Inf)
# Vehicle age visualization
ggplot(vehicle_age_analysis,
       aes(x = VehicleAgeGroup, y = AnnualFrequency)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = train_frequency,
             color = "red", linetype = "dashed") +
  labs(title = "Annual Claim Frequency by Vehicle Age",
       x = "Vehicle Age", y = "Annual Claim Frequency") +
  theme_minimal()

# Population density visualization
ggplot(density_analysis,
       aes(x = DensityGroup, y = AnnualFrequency)) +
  geom_col(fill = "steelblue") +
  geom_hline(yintercept = train_frequency,
             color = "red", linetype = "dashed") +
  labs(title = "Annual Claim Frequency by Population Density",
       x = "People per Square Kilometer",
       y = "Annual Claim Frequency") +
  theme_minimal()
# Baseline Poisson model
poisson_baseline <- glm(
  ClaimNb ~ 1 + offset(log(Exposure)),
  family = poisson(link = "log"),
  data = train_data
)

summary(poisson_baseline)

# Estimated annual claim frequency
exp(coef(poisson_baseline))

# Poisson model with driver age
poisson_age <- glm(
  ClaimNb ~ AgeGroup + offset(log(Exposure)),
  family = poisson(link = "log"),
  data = train_data
)

summary(poisson_age)

# Relative risk multipliers
exp(coef(poisson_age))

# Compare model fit
AIC(poisson_baseline, poisson_age)

# Check for overdispersion
sum(residuals(poisson_age, type = "pearson")^2) /
  df.residual(poisson_age)
# Prepare categorical risk variables
train_data <- train_data %>%
  mutate(
    VehicleAgeGroup = cut(
      VehAge,
      breaks = c(0, 3, 6, 11, 21, Inf),
      right = FALSE,
      labels = c("0-2", "3-5", "6-10", "11-20", "21+")
    ),
    DensityGroup = cut(
      Density,
      breaks = c(0, 100, 500, 2000, Inf),
      include.lowest = TRUE,
      labels = c("0-100", "101-500", "501-2000", "2001+")
    )
  )

# Multivariate Poisson regression
poisson_multi <- glm(
  ClaimNb ~ AgeGroup + VehicleAgeGroup +
    factor(VehPower) + DensityGroup +
    offset(log(Exposure)),
  family = poisson(link = "log"),
  data = train_data
)

summary(poisson_multi)

# Relative risk multipliers
exp(coef(poisson_multi))

# Compare all three models
AIC(poisson_baseline, poisson_age, poisson_multi)

# Measure remaining overdispersion
sum(residuals(poisson_multi, type = "pearson")^2) /
  df.residual(poisson_multi)
# Negative binomial regression
nb_multi <- MASS::glm.nb(
  ClaimNb ~ AgeGroup + VehicleAgeGroup +
    factor(VehPower) + DensityGroup +
    offset(log(Exposure)),
  data = train_data,
  link = "log",
  control = glm.control(maxit = 100)
)

summary(nb_multi)

# Relative risk multipliers
exp(coef(nb_multi))

# Estimated dispersion parameter
nb_multi$theta

# Standard error of theta
nb_multi$SE.theta

# Check model convergence
nb_multi$converged

# Compare all frequency models
AIC(poisson_baseline,
    poisson_age,
    poisson_multi,
    nb_multi)

# Negative binomial Pearson dispersion
sum(residuals(nb_multi, type = "pearson")^2) /
  df.residual(nb_multi)
# Prepare training claim severity data
severity_train <- severity %>%
  inner_join(
    train_data %>%
      dplyr::select(
        IDpol, AgeGroup, VehicleAgeGroup,
        VehPower, DensityGroup
      ),
    by = "IDpol"
  )

dim(severity_train)
summary(severity_train$ClaimAmount)

# Scale claim amounts to thousands of euros
claim_costs <- severity_train$ClaimAmount / 1000

# Gamma distribution
gamma_fit <- MASS::fitdistr(
  claim_costs,
  "gamma",
  lower = c(0.000001, 0.000001)
)

print(gamma_fit)

# Lognormal distribution
lognormal_fit <- MASS::fitdistr(
  claim_costs,
  "lognormal"
)

print(lognormal_fit)

# Compare distribution fit
AIC(gamma_fit, lognormal_fit)

# Calculate expected severity in euros
gamma_mean <- 1000 *
  gamma_fit$estimate["shape"] /
  gamma_fit$estimate["rate"]

lognormal_mean <- 1000 * exp(
  lognormal_fit$estimate["meanlog"] +
    lognormal_fit$estimate["sdlog"]^2 / 2
)

mean(severity_train$ClaimAmount)
gamma_mean
lognormal_mean
# Gamma severity regression
gamma_reg <- glm(
  ClaimAmount ~ AgeGroup + VehicleAgeGroup +
    factor(VehPower) + DensityGroup,
  family = Gamma(link = "log"),
  data = severity_train,
  control = glm.control(maxit = 100)
)

summary(gamma_reg)

# Lognormal severity regression
lognormal_reg <- lm(
  log(ClaimAmount) ~ AgeGroup + VehicleAgeGroup +
    factor(VehPower) + DensityGroup,
  data = severity_train
)

summary(lognormal_reg)

# Gamma expected claim costs
gamma_predictions <- fitted(gamma_reg)

# Lognormal expected claim costs
lognormal_sigma <- sqrt(
  mean(residuals(lognormal_reg)^2)
)

lognormal_predictions <- exp(
  fitted(lognormal_reg) + lognormal_sigma^2 / 2
)

# Compare average predicted severity
severity_comparison <- data.frame(
  Model = c("Actual", "Gamma", "Lognormal"),
  MeanSeverity = c(
    mean(severity_train$ClaimAmount),
    mean(gamma_predictions),
    mean(lognormal_predictions)
  )
)

print(severity_comparison)

# Relative severity multipliers
exp(coef(gamma_reg))
exp(coef(lognormal_reg))

# Compare observed and fitted distribution percentiles
probs <- c(0.5, 0.9, 0.95, 0.99, 0.999)

severity_quantiles <- data.frame(
  Percentile = probs,
  Actual = quantile(claim_costs, probs) * 1000,
  Gamma = qgamma(
    probs,
    shape = gamma_fit$estimate["shape"],
    rate = gamma_fit$estimate["rate"]
  ) * 1000,
  Lognormal = qlnorm(
    probs,
    meanlog = lognormal_fit$estimate["meanlog"],
    sdlog = lognormal_fit$estimate["sdlog"]
  ) * 1000
)

print(severity_quantiles)
# Compare severity model likelihoods on the same scale
gamma_shape <- MASS::gamma.shape(gamma_reg)$alpha

gamma_ll <- sum(dgamma(
  severity_train$ClaimAmount,
  shape = gamma_shape,
  rate = gamma_shape / gamma_predictions,
  log = TRUE
))

lognormal_ll <- sum(dlnorm(
  severity_train$ClaimAmount,
  meanlog = fitted(lognormal_reg),
  sdlog = lognormal_sigma,
  log = TRUE
))

severity_aic <- data.frame(
  Model = c("Gamma regression", "Lognormal regression"),
  AIC = c(
    -2 * gamma_ll + 2 * (gamma_reg$rank + 1),
    -2 * lognormal_ll + 2 * (lognormal_reg$rank + 1)
  )
)

print(severity_aic)

# Separate limited and excess losses
severity_train <- severity_train %>%
  mutate(
    LimitedLoss = pmin(ClaimAmount, 100000),
    ExcessLoss = pmax(ClaimAmount - 100000, 0)
  )

tail_summary <- severity_train %>%
  summarise(
    ExtremeClaims = sum(ClaimAmount > 100000),
    TotalExcessLoss = sum(ExcessLoss),
    ExcessLossShare = sum(ExcessLoss) / sum(ClaimAmount),
    MeanExcessLoss = mean(ExcessLoss)
  )

print(tail_summary)

# Limited-loss severity model
limited_reg <- glm(
  LimitedLoss ~ AgeGroup + VehicleAgeGroup +
    factor(VehPower) + DensityGroup,
  family = Gamma(link = "log"),
  data = severity_train,
  control = glm.control(maxit = 100)
)

# Pooled excess-loss allowance per claim
excess_loading <- mean(severity_train$ExcessLoss)

# Combined severity estimate
mean(fitted(limited_reg) + excess_loading)
# Three hypothetical customers
example_drivers <- data.frame(
  AgeGroup = c("18-24", "35-44", "65-74"),
  VehicleAgeGroup = "3-5",
  VehPower = 7,
  DensityGroup = "501-2000",
  Exposure = 1
)

# Predicted annual claim frequency
example_drivers$Frequency <- predict(
  nb_multi,
  newdata = example_drivers,
  type = "response"
)

# Predicted Gamma severity
example_drivers$GammaSeverity <- predict(
  gamma_reg,
  newdata = example_drivers,
  type = "response"
)

# Predicted lognormal severity
example_drivers$LognormalSeverity <- exp(
  predict(lognormal_reg, newdata = example_drivers) +
    lognormal_sigma^2 / 2
)

# Predicted limited severity plus excess allowance
example_drivers$CombinedSeverity <- predict(
  limited_reg,
  newdata = example_drivers,
  type = "response"
) + excess_loading

# Calculate pure premiums
example_drivers <- example_drivers %>%
  mutate(
    GammaPremium = Frequency * GammaSeverity,
    LognormalPremium = Frequency * LognormalSeverity,
    CombinedPremium = Frequency * CombinedSeverity
  )

print(example_drivers, digits = 5)
# Prepare testing dataset
test_data <- test_data %>%
  mutate(
    VehicleAgeGroup = cut(
      VehAge,
      breaks = c(0, 3, 6, 11, 21, Inf),
      right = FALSE,
      labels = c("0-2", "3-5", "6-10", "11-20", "21+")
    ),
    DensityGroup = cut(
      Density,
      breaks = c(0, 100, 500, 2000, Inf),
      include.lowest = TRUE,
      labels = c("0-100", "101-500", "501-2000", "2001+")
    )
  )

# Predict claim counts during actual policy exposure
test_data$BaselineCount <- predict(
  poisson_baseline, newdata = test_data,
  type = "response"
)

test_data$AgeCount <- predict(
  poisson_age, newdata = test_data,
  type = "response"
)

test_data$PoissonCount <- predict(
  poisson_multi, newdata = test_data,
  type = "response"
)

test_data$NBCount <- predict(
  nb_multi, newdata = test_data,
  type = "response"
)

# Frequency model evaluation function
frequency_metrics <- function(model, predicted, log_prob) {
  data.frame(
    Model = model,
    ActualClaims = sum(test_data$ClaimNb),
    PredictedClaims = sum(predicted),
    MAE = mean(abs(test_data$ClaimNb - predicted)),
    RMSE = sqrt(mean((test_data$ClaimNb - predicted)^2)),
    NegLogLikelihood = -sum(log_prob)
  )
}

# Compare frequency models
frequency_validation <- rbind(
  frequency_metrics(
    "Baseline", test_data$BaselineCount,
    dpois(test_data$ClaimNb,
          test_data$BaselineCount, log = TRUE)
  ),
  frequency_metrics(
    "Age Poisson", test_data$AgeCount,
    dpois(test_data$ClaimNb,
          test_data$AgeCount, log = TRUE)
  ),
  frequency_metrics(
    "Multivariate Poisson", test_data$PoissonCount,
    dpois(test_data$ClaimNb,
          test_data$PoissonCount, log = TRUE)
  ),
  frequency_metrics(
    "Negative Binomial", test_data$NBCount,
    dnbinom(test_data$ClaimNb,
            size = nb_multi$theta,
            mu = test_data$NBCount,
            log = TRUE)
  )
)

print(frequency_validation)
# Predict aggregate policy losses
test_data$BaselineLoss <- test_data$BaselineCount *
  mean(severity_train$ClaimAmount)

test_data$GammaLoss <- test_data$NBCount *
  predict(gamma_reg, newdata = test_data,
          type = "response")

test_data$LognormalLoss <- test_data$NBCount *
  exp(predict(lognormal_reg, newdata = test_data) +
        lognormal_sigma^2 / 2)

test_data$CombinedLoss <- test_data$NBCount *
  (predict(limited_reg, newdata = test_data,
           type = "response") + excess_loading)

# Evaluate pricing models
pricing_metrics <- function(model, predicted) {
  data.frame(
    Model = model,
    ActualLoss = sum(test_data$TotalLoss),
    PredictedLoss = sum(predicted),
    BiasPercent = 100 *
      (sum(predicted) / sum(test_data$TotalLoss) - 1),
    MAE = mean(abs(test_data$TotalLoss - predicted)),
    RMSE = sqrt(mean((test_data$TotalLoss - predicted)^2))
  )
}

pricing_validation <- rbind(
  pricing_metrics("Baseline", test_data$BaselineLoss),
  pricing_metrics("Gamma", test_data$GammaLoss),
  pricing_metrics("Lognormal", test_data$LognormalLoss),
  pricing_metrics("Combined", test_data$CombinedLoss)
)

print(pricing_validation)
# Out-of-sample calibration by driver age
age_validation <- test_data %>%
  group_by(AgeGroup) %>%
  summarise(
    Policies = n(),
    Exposure = sum(Exposure),
    ActualPremium = sum(TotalLoss) / Exposure,
    BaselinePremium = sum(BaselineLoss) / Exposure,
    GammaPremium = sum(GammaLoss) / Exposure,
    CombinedPremium = sum(CombinedLoss) / Exposure,
    .groups = "drop"
  )

print(age_validation)

# Divide policies into ten predicted risk groups
risk_validation <- test_data %>%
  mutate(
    RiskDecile = ntile(CombinedLoss / Exposure, 10)
  ) %>%
  group_by(RiskDecile) %>%
  summarise(
    Policies = n(),
    Exposure = sum(Exposure),
    ActualPremium = sum(TotalLoss) / Exposure,
    PredictedPremium = sum(CombinedLoss) / Exposure,
    BaselinePremium = sum(BaselineLoss) / Exposure,
    .groups = "drop"
  )

print(risk_validation)

# Risk calibration graph
ggplot(risk_validation, aes(x = RiskDecile)) +
  geom_line(aes(y = ActualPremium,
                color = "Actual"), linewidth = 1) +
  geom_point(aes(y = ActualPremium,
                 color = "Actual")) +
  geom_line(aes(y = PredictedPremium,
                color = "Combined model"),
            linewidth = 1) +
  geom_line(aes(y = BaselinePremium,
                color = "Baseline"),
            linetype = "dashed") +
  scale_x_continuous(breaks = 1:10) +
  scale_color_manual(values = c(
    "Actual" = "black",
    "Combined model" = "steelblue",
    "Baseline" = "red"
  )) +
  labs(
    title = "Out-of-Sample Insurance Risk Calibration",
    x = "Predicted Risk Decile",
    y = "Annual Pure Premium (EUR)",
    color = "Model"
  ) +
  theme_minimal()
# Create hypothetical annual insurance portfolio
set.seed(2026)

sim_portfolio <- train_data[
  sample.int(nrow(train_data), 10000),
]

sim_portfolio$Exposure <- 1

# Expected annual claim counts
sim_frequency <- predict(
  nb_multi,
  newdata = sim_portfolio,
  type = "response"
)

# Expected claim severity
sim_severity <- predict(
  limited_reg,
  newdata = sim_portfolio,
  type = "response"
) + excess_loading

# Theoretical expected portfolio losses
expected_portfolio_loss <- sum(
  sim_frequency * sim_severity
)

expected_portfolio_loss

# Monte Carlo simulation
n_sim <- 5000
historical_costs <- severity_train$ClaimAmount
historical_mean <- mean(historical_costs)

sim_results <- data.frame(
  GrossLoss = numeric(n_sim),
  RetainedLoss = numeric(n_sim)
)

for (i in seq_len(n_sim)) {
  
  counts <- rnbinom(
    nrow(sim_portfolio),
    size = nb_multi$theta,
    mu = sim_frequency
  )
  
  claim_ids <- rep(
    seq_len(nrow(sim_portfolio)),
    times = counts
  )
  
  claim_losses <- sample(
    historical_costs,
    size = length(claim_ids),
    replace = TRUE
  ) * sim_severity[claim_ids] / historical_mean
  
  sim_results$GrossLoss[i] <- sum(claim_losses)
  
  sim_results$RetainedLoss[i] <- sum(
    pmin(claim_losses, 100000)
  )
}

summary(sim_results)
# Portfolio risk measures
risk_metrics <- function(model, losses) {
  
  n_tail <- ceiling(0.01 * length(losses))
  
  data.frame(
    Model = model,
    MeanLoss = mean(losses),
    StandardDeviation = sd(losses),
    VaR95 = unname(quantile(losses, 0.95)),
    VaR99 = unname(quantile(losses, 0.99)),
    ES99 = mean(
      sort(losses, decreasing = TRUE)[
        seq_len(n_tail)
      ]
    )
  )
}

simulation_risk <- rbind(
  risk_metrics(
    "Without reinsurance",
    sim_results$GrossLoss
  ),
  risk_metrics(
    "With reinsurance",
    sim_results$RetainedLoss
  )
)

print(simulation_risk)
# Hypothetical insurance company financial assumptions
expense_ratio <- 0.20
target_margin <- 0.10

gross_premium <- expected_portfolio_loss /
  (1 - expense_ratio - target_margin)

operating_expenses <- gross_premium * expense_ratio

# Estimated reinsurance cost
reinsurance_cost <- mean(
  sim_results$GrossLoss -
    sim_results$RetainedLoss
) * 1.20

# Simulated underwriting profits
profit_without <- gross_premium -
  operating_expenses -
  sim_results$GrossLoss

profit_with <- gross_premium -
  operating_expenses -
  reinsurance_cost -
  sim_results$RetainedLoss

profit_summary <- data.frame(
  Model = c("Without reinsurance",
            "With reinsurance"),
  ExpectedProfit = c(
    mean(profit_without),
    mean(profit_with)
  ),
  ProfitSD = c(
    sd(profit_without),
    sd(profit_with)
  ),
  ProbabilityOfLoss = c(
    mean(profit_without < 0),
    mean(profit_with < 0)
  )
)

print(profit_summary)
ggplot(sim_results, aes(x = GrossLoss)) +
  geom_histogram(
    bins = 60,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = mean(sim_results$GrossLoss),
    color = "black",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = quantile(
      sim_results$GrossLoss, 0.99
    ),
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Simulated Annual Insurance Portfolio Losses",
    subtitle = "5,000 simulations of 10,000 insured drivers",
    x = "Total Annual Losses (EUR)",
    y = "Simulation Count"
  ) +
  theme_minimal()
# Save actuarial models and research results
saveRDS(
  list(
    frequency = nb_multi,
    gamma = gamma_reg,
    lognormal = lognormal_reg,
    limited = limited_reg,
    sigma = lognormal_sigma,
    excess = excess_loading,
    frequency_validation = frequency_validation,
    pricing_validation = pricing_validation,
    age_validation = age_validation,
    risk_validation = risk_validation,
    simulation = sim_results,
    simulation_risk = simulation_risk,
    profit_summary = profit_summary
  ),
  file = "actuarial_models.rds"
)

file.exists("actuarial_models.rds")
saveRDS(
  list(
    frequency = as.numeric(sim_frequency),
    severity = list(
      Combined = as.numeric(sim_severity),
      Gamma = as.numeric(predict(
        gamma_reg,
        newdata = sim_portfolio,
        type = "response"
      )),
      Lognormal = as.numeric(exp(
        predict(lognormal_reg,
                newdata = sim_portfolio) +
          lognormal_sigma^2 / 2
      ))
    ),
    claim_costs = severity_train$ClaimAmount,
    theta = nb_multi$theta
  ),
  file = "simulation_inputs.rds"
)

file.exists("simulation_inputs.rds")