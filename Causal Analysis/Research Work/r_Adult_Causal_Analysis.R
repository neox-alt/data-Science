library(faircause)
library(grf)
library(dplyr)
library(ggplot2)

packageVersion("faircause")
packageVersion("grf")


adult <- read.csv(
  "C:/Users/Welcome/Research Work/adult_causal_analysis.csv"
)

dim(adult)

head(adult)

str(adult)

# Identify categorical variables
categorical_variables <- c(
  "sex",
  "marital_status",
  "education",
  "workclass",
  "occupation"
)

# Convert character columns into factors
adult[categorical_variables] <- lapply(
  adult[categorical_variables],
  factor
)
str(adult)

# Sensitive attribute
X_sensitive <- "S"

# Outcome
Y <- "Y"

# Confounders
Z <- c(
  "age",
  "sex",
  "marital_status"
)

# Mediators
W <- c(
  "education",
  "workclass",
  "occupation",
  "capital_gain",
  "capital_loss",
  "hours_per_week"
)

# Sensitive group definitions
x0 <- 0  # Non-White
x1 <- 1  # White

library(faircause)
library(grf)
library(dplyr)
library(ggplot2)

packageVersion("faircause")
packageVersion("grf")

# Check the function arguments
args(fairness_cookbook)


# Open the function documentation
?fairness_cookbook

# Inspect the function implementation
getAnywhere(fairness_cookbook)

# Sensitive attribute
X_sensitive <- "S"

# Outcome
Y_outcome <- "Y"

# Confounders
Z <- c(
  "age",
  "sex",
  "marital_status"
)

# Mediators
W <- c(
  "education",
  "workclass",
  "occupation",
  "capital_gain",
  "capital_loss",
  "hours_per_week"
)

# Sensitive groups
x0 <- 0  # Non-White
x1 <- 1  # White

# Categorical confounders
categorical_Z <- c(
  "sex",
  "marital_status"
)

# One-hot encoding
Z_encoded <- model.matrix(
  ~ . - 1,
  data = adult[categorical_Z]
)

head(Z_encoded)


# Categorical mediators
categorical_W <- c(
  "education",
  "workclass",
  "occupation"
)

# One-hot encoding
W_encoded <- model.matrix(
  ~ . - 1,
  data = adult[categorical_W]
)

head(W_encoded)

adult_cf <- data.frame(
  S = adult$S,
  Y = adult$Y,
  
  # Numerical confounder
  age = adult$age,
  
  # Numerical mediators
  capital_gain = adult$capital_gain,
  capital_loss = adult$capital_loss,
  hours_per_week = adult$hours_per_week
)


adult_cf <- cbind(
  adult_cf,
  Z_encoded,
  W_encoded
)

# Confounders
Z_cf <- c(
  "age",
  colnames(Z_encoded)
)

# Mediators
W_cf <- c(
  "capital_gain",
  "capital_loss",
  "hours_per_week",
  colnames(W_encoded)
)

length(Z_cf)
length(W_cf)


str(adult_cf)

sapply(adult_cf, class)


#running the faircause again

set.seed(2024)

fc_adult <- fairness_cookbook(
  data = adult_cf,
  X = "S",
  Z = Z_cf,
  W = W_cf,
  Y = "Y",
  x0 = 0,
  x1 = 1,
  method = "causal_forest",
  nboot1 = 1,
  nboot2 = 100,
  tune_params = FALSE
)


fc_adult$method

fc_adult$measures

unique(fc_adult$measures$measure)

table(fc_adult$measures$measure)

library(dplyr)

results_summary <- fc_adult$measures %>%
  group_by(measure) %>%
  summarise(
    Mean = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    Median = median(value, na.rm = TRUE),
    Valid_Estimates = sum(!is.na(value)),
    Missing_Estimates = sum(is.na(value))
  )

print(results_summary)

fc_adult$measures %>%
  group_by(measure) %>%
  summarise(
    Total = n(),
    Missing = sum(is.na(value))
  )


library(dplyr)
library(tidyr)

final_results <- fc_adult$measures %>%
  filter(measure %in% c("tv", "ctfde", "ctfie", "ctfse")) %>%
  group_by(measure) %>%
  summarise(
    Estimate = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    .groups = "drop"
  )

print(final_results)


DE <- final_results$Estimate[final_results$measure == "ctfde"]

IE <- final_results$Estimate[final_results$measure == "ctfie"]

SE <- final_results$Estimate[final_results$measure == "ctfse"]

TV_reconstructed <- DE - IE - SE

print(TV_reconstructed)


write.csv(
  final_results,
  "adult_causal_decomposition_results.csv",
  row.names = FALSE
)


saveRDS(
  fc_adult,
  "adult_faircause_model.rds"
)










