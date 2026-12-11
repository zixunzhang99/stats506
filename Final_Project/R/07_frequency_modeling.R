# ==================================================
# STATS 506 Final Project
# 07 - Frequency Modeling
# ==================================================

library(dplyr)
library(ggplot2)
library(splines)
library(MASS)

modeling_data <- readRDS(
  "Final_Project/data/modeling_data.rds"
)

freq_train <- modeling_data$freq_train
freq_test <- modeling_data$freq_test

freq_null <- glm(
  ClaimNb ~ 1 + offset(log(Exposure)),
  family = poisson(link = "log"),
  data = freq_train
)

summary(freq_null)

freq_full <- glm(
  ClaimNb ~
    ns(DrivAge, df = 4) +
    ns(VehAge, df = 4) +
    BonusMalus +
    VehPower +
    VehBrand +
    VehGas +
    log(Density) +
    Region +
    offset(log(Exposure)),
  family = poisson(link = "log"),
  data = freq_train
)

summary(freq_full)

AIC(freq_null, freq_full)

BIC(freq_null, freq_full)

dispersion_ratio <- function(model) {
  sum(residuals(model, type = "pearson")^2) /
    df.residual(model)
}

data.frame(
  Model = c("Null Poisson", "Full Poisson"),
  Pearson_Dispersion = c(
    dispersion_ratio(freq_null),
    dispersion_ratio(freq_full)
  )
)

#
mu_poisson <- fitted(freq_full)

count_comparison <- data.frame(
  Claim_Count = c("0", "1", "2", "3", "4+"),
  Observed = c(
    sapply(0:3, function(k) {
      sum(freq_train$ClaimNb == k)
    }),
    sum(freq_train$ClaimNb >= 4)
  ),
  Expected = c(
    sapply(0:3, function(k) {
      sum(dpois(k, lambda = mu_poisson))
    }),
    sum(ppois(
      3,
      lambda = mu_poisson,
      lower.tail = FALSE
    ))
  )
) %>%
  mutate(
    Observed_Proportion = Observed / nrow(freq_train),
    Expected_Proportion = Expected / nrow(freq_train),
    Observed_Expected_Ratio = Observed / Expected
  )

count_comparison

#
freq_diagnostics <- freq_train %>%
  mutate(
    Predicted_Claims = fitted(freq_full),
    Predicted_Frequency = Predicted_Claims / Exposure,
    Pearson_Residual = residuals(
      freq_full,
      type = "pearson"
    ),
    Pearson_Contribution = Pearson_Residual^2
  )

freq_diagnostics %>%
  slice_max(
    Pearson_Contribution,
    n = 20,
    with_ties = FALSE
  ) %>%
  dplyr::select(
    IDpol,
    Exposure,
    ClaimNb,
    Predicted_Claims,
    Predicted_Frequency,
    Pearson_Residual,
    Pearson_Contribution,
    DrivAge,
    VehAge,
    BonusMalus
  ) %>%
  as_tibble() %>%
  print(n = 20, width = Inf)

dispersion_by_exposure <- freq_diagnostics %>%
  mutate(
    ExposureGroup = cut(
      Exposure,
      breaks = c(0, 0.05, 0.1, 0.25, 0.5, 1, Inf),
      labels = c(
        "0-0.05",
        "0.05-0.1",
        "0.1-0.25",
        "0.25-0.5",
        "0.5-1",
        ">1"
      ),
      include.lowest = TRUE
    )
  ) %>%
  group_by(ExposureGroup) %>%
  summarise(
    n_policies = n(),
    total_exposure = sum(Exposure),
    observed_claims = sum(ClaimNb),
    predicted_claims = sum(Predicted_Claims),
    observed_frequency = observed_claims / total_exposure,
    predicted_frequency = predicted_claims / total_exposure,
    pearson_sum = sum(Pearson_Contribution),
    mean_pearson_sq = mean(Pearson_Contribution),
    .groups = "drop"
  ) %>%
  mutate(
    pearson_share = pearson_sum / sum(pearson_sum),
    policy_share = n_policies / sum(n_policies),
    observed_expected_ratio =
      observed_claims / predicted_claims
  )

dispersion_by_exposure %>%
  as_tibble() %>%
  print(width = Inf)

freq_diagnostics %>%
  arrange(desc(Pearson_Contribution)) %>%
  summarise(
    top_10_share =
      sum(head(Pearson_Contribution, 10)) /
      sum(Pearson_Contribution),
    
    top_100_share =
      sum(head(Pearson_Contribution, 100)) /
      sum(Pearson_Contribution),
    
    top_1000_share =
      sum(head(Pearson_Contribution, 1000)) /
      sum(Pearson_Contribution)
  )

#
freq_nb <- glm.nb(
  formula(freq_full),
  data = freq_train,
  link = log
)

summary(freq_nb)

freq_distribution_comparison <- data.frame(
  Model = c("Poisson", "Negative Binomial"),
  
  AIC = c(
    AIC(freq_full),
    AIC(freq_nb)
  ),
  
  BIC = c(
    BIC(freq_full),
    BIC(freq_nb)
  ),
  
  Pearson_Dispersion = c(
    dispersion_ratio(freq_full),
    dispersion_ratio(freq_nb)
  ),
  
  Converged = c(
    freq_full$converged,
    freq_nb$converged
  )
)

freq_distribution_comparison

#
freq_selected <- stepAIC(
  freq_nb,
  direction = "backward",
  k = log(nobs(freq_nb)),
  trace = TRUE
)

summary(freq_selected)

formula(freq_selected)

freq_selected$anova

#
freq_predictions <- freq_test %>%
  mutate(
    Pred_Null = predict(
      freq_null,
      newdata = freq_test,
      type = "response"
    ),
    Pred_Poisson = predict(
      freq_full,
      newdata = freq_test,
      type = "response"
    ),
    Pred_NB = predict(
      freq_nb,
      newdata = freq_test,
      type = "response"
    ),
    Pred_Selected = predict(
      freq_selected,
      newdata = freq_test,
      type = "response"
    ),
    Predicted_Frequency = Pred_Selected / Exposure
  )

#
frequency_metrics <- function(observed, predicted) {
  
  deviance <- poisson()$dev.resids(
    observed,
    predicted,
    rep(1, length(observed))
  )
  
  data.frame(
    MAE = mean(abs(observed - predicted)),
    RMSE = sqrt(mean((observed - predicted)^2)),
    Mean_Poisson_Deviance = mean(deviance),
    Observed_Claims = sum(observed),
    Predicted_Claims = sum(predicted),
    OE_Ratio = sum(observed) / sum(predicted)
  )
}

#
freq_test_comparison <- bind_rows(
  frequency_metrics(
    freq_predictions$ClaimNb,
    freq_predictions$Pred_Null
  ),
  frequency_metrics(
    freq_predictions$ClaimNb,
    freq_predictions$Pred_Poisson
  ),
  frequency_metrics(
    freq_predictions$ClaimNb,
    freq_predictions$Pred_NB
  ),
  frequency_metrics(
    freq_predictions$ClaimNb,
    freq_predictions$Pred_Selected
  )
) %>%
  mutate(
    Model = c(
      "Null Poisson",
      "Full Poisson",
      "Full Negative Binomial",
      "Selected Negative Binomial"
    ),
    .before = 1
  )

freq_test_comparison

freq_final <- freq_selected

dir.create(
  "Final_Project/models",
  showWarnings = FALSE,
  recursive = TRUE
)

saveRDS(
  freq_final,
  "Final_Project/models/frequency_model.rds"
)