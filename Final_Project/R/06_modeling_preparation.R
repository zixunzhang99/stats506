# ==================================================
# STATS 506 Final Project
# 06 - Modeling Preparation
# ==================================================

library(dplyr)
library(caret)

prepare_predictors <- function(data) {
  data %>%
    mutate(
      IDpol = as.character(IDpol),
      across(
        c(VehPower, VehBrand, VehGas, Region),
        as.factor
      ),
      LogDensity = log(Density)
    )
}

policy_model <- prepare_predictors(policy_data)
claim_model <- prepare_predictors(claim_data)

# Verify that each policy has a unique identifier
stopifnot(
  !anyNA(policy_model$IDpol),
  !anyDuplicated(policy_model$IDpol)
)

# Create stratification variable
claim_status <- factor(
  ifelse(
    policy_model$ClaimNb > 0,
    "HasClaim",
    "NoClaim"
  )
)

# Stratified train/test split
set.seed(506)

train_index <- createDataPartition(
  y = claim_status,
  p = 0.8,
  list = FALSE
)

# Retrieve training policy IDs
train_ids <- policy_model$IDpol[train_index]

# Frequency train/test sets
freq_train <- policy_model %>%
  filter(IDpol %in% train_ids)

freq_test <- policy_model %>%
  filter(!IDpol %in% train_ids)

# Severity train/test sets
sev_train <- claim_model %>%
  filter(IDpol %in% train_ids)

sev_test <- claim_model %>%
  filter(!IDpol %in% train_ids)

#
claim_status_summary <- function(data) {
  data %>%
    summarise(
      n_policies = n(),
      n_no_claim = sum(ClaimNb == 0),
      n_has_claim = sum(ClaimNb > 0),
      prop_no_claim = mean(ClaimNb == 0),
      prop_has_claim = mean(ClaimNb > 0)
    )
}

stratification_comparison <- bind_rows(
  Overall = claim_status_summary(policy_model),
  Training = claim_status_summary(freq_train),
  Testing = claim_status_summary(freq_test),
  .id = "Partition"
)

stratification_comparison %>%
  as_tibble() %>%
  print(width = Inf)

#
partition_summary <- function(freq_data, sev_data) {
  tibble(
    n_policies = nrow(freq_data),
    total_exposure = sum(freq_data$Exposure),
    n_reported_claims = sum(freq_data$ClaimNb),
    n_severity_records = nrow(sev_data),
    total_loss = sum(sev_data$ClaimAmount),
    frequency = n_reported_claims / total_exposure,
    severity = total_loss / n_severity_records,
    pure_premium = total_loss / total_exposure
  )
}

partition_comparison <- bind_rows(
  Overall = partition_summary(
    policy_model, claim_model
  ),
  Training = partition_summary(
    freq_train, sev_train
  ),
  Testing = partition_summary(
    freq_test, sev_test
  ),
  .id = "Partition"
)

partition_comparison %>%
  as_tibble() %>%
  print(width = Inf)


#
large_loss_summary <- function(data) {
  data %>%
    summarise(
      n_claims = n(),
      max_claim = max(ClaimAmount),
      n_million_claims = sum(ClaimAmount >= 1e6),
      million_claim_loss = sum(
        ClaimAmount[ClaimAmount >= 1e6]
      ),
      million_claim_share =
        million_claim_loss / sum(ClaimAmount)
    )
}

large_loss_comparison <- bind_rows(
  Overall = large_loss_summary(claim_model),
  Training = large_loss_summary(sev_train),
  Testing = large_loss_summary(sev_test),
  .id = "Partition"
)

large_loss_comparison %>%
  as_tibble() %>%
  print(width = Inf)

#
categorical_vars <- c(
  "VehPower",
  "VehBrand",
  "VehGas",
  "Region"
)

check_levels <- function(train, test, variables) {
  setNames(
    lapply(variables, function(var) {
      setdiff(
        unique(as.character(test[[var]])),
        unique(as.character(train[[var]]))
      )
    }),
    variables
  )
}

check_levels(
  freq_train,
  freq_test,
  categorical_vars
)

check_levels(
  sev_train,
  sev_test,
  categorical_vars
)

#
modeling_data <- list(
  freq_train = freq_train,
  freq_test = freq_test,
  sev_train = sev_train,
  sev_test = sev_test
)

saveRDS(
  modeling_data,
  "Final_Project/data/modeling_data.rds"
)

modeling_data <- readRDS(
  "Final_Project/data/modeling_data.rds"
)

freq_train <- modeling_data$freq_train
freq_test <- modeling_data$freq_test

sev_train <- modeling_data$sev_train
sev_test <- modeling_data$sev_test