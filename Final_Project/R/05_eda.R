# ==================================================
# STATS 506 Final Project
# 05 - Exploratory Data Analysis
# ==================================================

library(DBI)
library(RSQLite)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# Preparation
## Connect to the database
con <- dbConnect(
  SQLite(),
  dbname = "Final_Project/database/insurance.sqlite",
  flags = RSQLite::SQLITE_RO
)

## Import analytical tables
policy_data <- dbReadTable(con, "policy_data")
claim_data <- dbReadTable(con, "claim_data")

## Close the database connection
dbDisconnect(con)

## Restore categorical variables
categorical_vars <- c(
  "VehBrand",
  "VehGas",
  "Area",
  "Region"
)

policy_data <- policy_data %>%
  mutate(across(all_of(categorical_vars), as.factor))

claim_data <- claim_data %>%
  mutate(across(all_of(categorical_vars), as.factor))

## Define a consistent plotting theme
theme_actuarial <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

# Exposure distribution
p_exposure <- ggplot(
  policy_data,
  aes(x = Exposure)
) +
  geom_histogram(
    binwidth = 0.05,
    boundary = 0,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribution of Policy Exposure",
    x = "Exposure (policy-years)",
    y = "Number of policies"
  ) +
  scale_y_continuous(labels = comma) +
  theme_actuarial

# Claim number analysis
## Claim number frequency table
claim_count_dist <- policy_data %>%
  count(ClaimNb, name = "n_policies") %>%
  mutate(
    proportion = n_policies / sum(n_policies)
  )

## Claim number counts distribution (log-scaled)
p_claim_count <- ggplot(
  claim_count_dist,
  aes(x = ClaimNb, y = n_policies)
) +
  geom_point(
    color = "steelblue",
    size = 3
  ) +
  scale_x_continuous(breaks = 0:16) +
  scale_y_log10(
    breaks = 10^(0:6),
    labels = comma
  ) +
  labs(
    title = "Distribution of Reported Claim Counts",
    subtitle = "Logarithmic scale for policy counts",
    x = "Number of claims",
    y = "Number of policies (log scale)"
  ) +
  theme_actuarial

# Severity analysis
## Original-scale severity distribution
p_severity_raw <- ggplot(
  claim_data,
  aes(x = ClaimAmount)
) +
  geom_histogram(
    bins = 100,
    fill = "steelblue",
    color = "white"
  ) +
  scale_x_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Claim Severity",
    x = "Claim amount (EUR)",
    y = "Number of claims"
  ) +
  theme_actuarial


## Log-scale severity distribution
p_severity_log <- ggplot(
  claim_data,
  aes(x = ClaimAmount)
) +
  geom_histogram(
    bins = 80,
    fill = "steelblue",
    color = "white"
  ) +
  scale_x_log10(labels = label_comma()) +
  labs(
    title = "Distribution of Claim Severity",
    subtitle = "Logarithmic claim amount scale",
    x = "Claim amount (EUR, log scale)",
    y = "Number of claims"
  ) +
  theme_actuarial

## Claim severity descriptive statistics
severity_summary <- claim_data %>%
  summarise(
    n_claims = n(),
    min = min(ClaimAmount),
    mean = mean(ClaimAmount),
    sd = sd(ClaimAmount),
    cv = sd / mean,
    median = median(ClaimAmount),
    p75 = quantile(ClaimAmount, 0.75),
    p90 = quantile(ClaimAmount, 0.90),
    p95 = quantile(ClaimAmount, 0.95),
    p99 = quantile(ClaimAmount, 0.99),
    p999 = quantile(ClaimAmount, 0.999),
    max = max(ClaimAmount)
  )

# Large loss analysis
## Cumulative loss concentration
loss_concentration <- claim_data %>%
  arrange(desc(ClaimAmount)) %>%
  mutate(
    claim_rank = row_number(),
    cumulative_claim_share = claim_rank / n(),
    cumulative_loss_share =
      cumsum(ClaimAmount) / sum(ClaimAmount)
  ) %>%
  select(
    IDpol, 
    ClaimAmount, 
    claim_rank, 
    cumulative_claim_share, 
    cumulative_loss_share
    )

## Cumulative loss concentration visualization
loss_concentration_plot <- bind_rows(
  tibble(
    cumulative_claim_share = 0,
    cumulative_loss_share = 0
  ),
  loss_concentration %>%
    select(
      cumulative_claim_share,
      cumulative_loss_share
    )
)

p_loss_concentration <- ggplot(
  loss_concentration_plot,
  aes(
    x = cumulative_claim_share,
    y = cumulative_loss_share
  )
) +
  geom_line(
    color = "steelblue",
    linewidth = 1
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  scale_x_continuous(
    labels = percent,
    limits = c(0, 1)
  ) +
  scale_y_continuous(
    labels = percent,
    limits = c(0, 1)
  ) +
  coord_fixed() +
  labs(
    title = "Concentration of Insurance Losses",
    subtitle = "Claims ranked from largest to smallest",
    x = "Cumulative proportion of largest claims",
    y = "Cumulative proportion of total losses"
  ) +
  theme_actuarial

## Quantify the contribution of large claims
top_claim_shares <- c(
  0.001,
  0.005,
  0.01,
  0.05,
  0.10
)

large_loss_summary <- bind_rows(
  lapply(top_claim_shares, function(p) {
    
    n_top <- ceiling(p * nrow(loss_concentration))
    
    top_claims <- head(
      loss_concentration,
      n_top
    )
    
    data.frame(
      target_top_proportion = p,
      actual_top_proportion =
        n_top / nrow(loss_concentration),
      n_claims = n_top,
      minimum_claim_amount =
        min(top_claims$ClaimAmount),
      total_loss =
        sum(top_claims$ClaimAmount),
      loss_share =
        sum(top_claims$ClaimAmount) /
        sum(loss_concentration$ClaimAmount)
    )
  })
)

large_loss_summary <- large_loss_summary %>%
  mutate(
    pure_premium_contribution =
      total_loss / sum(policy_data$Exposure)
  )

# Risk factor analysis

## Actuarial summary function
summarise_risk <- function(data, risk_factor) {
  
  data %>%
    group_by({{ risk_factor }}) %>%
    summarise(
      n_policies = n(),
      total_exposure = sum(Exposure),
      total_claims = sum(ClaimNb),
      total_loss = sum(TotalClaimAmount),
      .groups = "drop"
    ) %>%
    mutate(
      exposure_share =
        total_exposure / sum(total_exposure),
      
      frequency =
        total_claims / total_exposure,
      
      severity = if_else(
        total_claims > 0,
        total_loss / total_claims,
        NA_real_
      ),
      
      pure_premium =
        total_loss / total_exposure
    )
}

## Analyze categorical risk factors
risk_veh_gas <- summarise_risk(
  policy_data, VehGas
)

risk_veh_brand <- summarise_risk(
  policy_data, VehBrand
)

risk_area <- summarise_risk(
  policy_data, Area
)

risk_region <- summarise_risk(
  policy_data, Region
)

risk_veh_power <- summarise_risk(
  policy_data, VehPower
)

## Analyze continuous and ordinal risk factors
policy_data <- policy_data %>%
  mutate(
    DrivAgeGroup = cut(
      DrivAge,
      breaks = c(0, 25, 35, 45, 55, 65, 75, Inf),
      right = FALSE,
      labels = c(
        "<25", "25-34", "35-44",
        "45-54", "55-64", "65-74", "75+"
      )
    ),
    
    VehAgeGroup = cut(
      VehAge,
      breaks = c(0, 1, 5, 10, 15, 20, Inf),
      right = FALSE,
      labels = c(
        "0", "1-4", "5-9",
        "10-14", "15-19", "20+"
      )
    ),
    
    BonusMalusGroup = factor(
      case_when(
        BonusMalus == 50  ~ "50",
        BonusMalus < 80   ~ "51-79",
        BonusMalus < 100  ~ "80-99",
        BonusMalus == 100 ~ "100",
        BonusMalus < 120  ~ "101-119",
        BonusMalus < 150  ~ "120-149",
        BonusMalus >= 150 ~ "150+"
      ),
      levels = c(
        "50",
        "51-79",
        "80-99",
        "100",
        "101-119",
        "120-149",
        "150+"
      )
    ),
    
    DensityGroup = cut(
      Density,
      breaks = c(0, 50, 200, 500, 2000, Inf),
      right = FALSE,
      labels = c(
        "<50", "50-199", "200-499",
        "500-1999", "2000+"
      )
    )
  )

risk_driv_age <- summarise_risk(
  policy_data, DrivAgeGroup
)

risk_veh_age <- summarise_risk(
  policy_data, VehAgeGroup
)

risk_bonus_malus <- summarise_risk(
  policy_data, BonusMalusGroup
)

risk_density <- summarise_risk(
  policy_data, DensityGroup
)

# Risk factor visualization
## Reusable visualization function
plot_risk <- function(data, risk_factor, risk_name) {
  
  data %>%
    mutate(
      risk_group = factor(
        {{ risk_factor }},
        levels = unique({{ risk_factor }})
      )
    ) %>%
    pivot_longer(
      cols = c(
        frequency,
        severity,
        pure_premium
      ),
      names_to = "metric",
      values_to = "value"
    ) %>%
    mutate(
      metric = factor(
        metric,
        levels = c(
          "frequency",
          "severity",
          "pure_premium"
        ),
        labels = c(
          "Claim Frequency",
          "Claim Severity (EUR)",
          "Pure Premium (EUR)"
        )
      )
    ) %>%
    ggplot(aes(x = risk_group, y = value)) +
    geom_col(fill = "steelblue") +
    facet_wrap(
      ~ metric,
      scales = "free_y",
      ncol = 1
    ) +
    scale_y_continuous(labels = label_comma()) +
    labs(
      title = paste(
        "Insurance Claim Experience by",
        risk_name
      ),
      x = risk_name,
      y = NULL
    ) +
    theme_actuarial +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      )
    )
}

## Generate plots
p_driv_age <- plot_risk(
  risk_driv_age,
  DrivAgeGroup,
  "Driver Age"
)

p_veh_age <- plot_risk(
  risk_veh_age,
  VehAgeGroup,
  "Vehicle Age"
)

p_bonus_malus <- plot_risk(
  risk_bonus_malus,
  BonusMalusGroup,
  "Bonus-Malus"
)

p_veh_power <- plot_risk(
  risk_veh_power,
  VehPower,
  "Vehicle Power"
)

p_veh_gas <- plot_risk(
  risk_veh_gas,
  VehGas,
  "Fuel Type"
)

p_veh_brand <- plot_risk(
  risk_veh_brand,
  VehBrand,
  "Vehicle Brand"
)

p_area <- plot_risk(
  risk_area,
  Area,
  "Area"
)

p_density <- plot_risk(
  risk_density,
  DensityGroup,
  "Population Density"
)

p_region <- plot_risk(
  risk_region,
  Region,
  "Region"
)

severity_diagnostic <- function(data, variable) {
  data %>%
    group_by({{ variable }}) %>%
    summarise(
      n_claims = n(),
      total_loss = sum(ClaimAmount),
      mean_severity = mean(ClaimAmount),
      median_severity = median(ClaimAmount),
      max_claim = max(ClaimAmount),
      
      largest_claim_share =
        max_claim / total_loss,
      
      mean_excl_largest = if_else(
        n_claims > 1,
        (total_loss - max_claim) / (n_claims - 1),
        NA_real_
      ),
      
      n_million_claims =
        sum(ClaimAmount > 1000000),
      
      million_claim_share =
        sum(ClaimAmount[ClaimAmount > 1000000]) /
        total_loss,
      
      mean_excl_million = if (
        any(ClaimAmount <= 1000000)
      ) {
        mean(ClaimAmount[ClaimAmount <= 1000000])
      } else {
        NA_real_
      },
      
      .groups = "drop"
    )
}

claim_data <- claim_data %>%
  mutate(
    DrivAgeGroup = cut(
      DrivAge,
      breaks = c(0, 25, 35, 45, 55, 65, 75, Inf),
      right = FALSE,
      labels = c(
        "<25", "25-34", "35-44",
        "45-54", "55-64", "65-74", "75+"
      )
    ),
    
    VehAgeGroup = cut(
      VehAge,
      breaks = c(0, 1, 5, 10, 15, 20, Inf),
      right = FALSE,
      labels = c(
        "0", "1-4", "5-9",
        "10-14", "15-19", "20+"
      )
    ),
    
    BonusMalusGroup = factor(
      case_when(
        BonusMalus == 50  ~ "50",
        BonusMalus < 80   ~ "51-79",
        BonusMalus < 100  ~ "80-99",
        BonusMalus == 100 ~ "100",
        BonusMalus < 120  ~ "101-119",
        BonusMalus < 150  ~ "120-149",
        BonusMalus >= 150 ~ "150+"
      ),
      levels = c(
        "50",
        "51-79",
        "80-99",
        "100",
        "101-119",
        "120-149",
        "150+"
      )
    )
  )


# Distribution of Bonus-Malus by driver age
policy_data %>%
  group_by(DrivAgeGroup) %>%
  summarise(
    n_policies = n(),
    mean_bm = mean(BonusMalus),
    median_bm = median(BonusMalus),
    prop_bonus = mean(BonusMalus < 100),
    prop_neutral = mean(BonusMalus == 100),
    prop_malus = mean(BonusMalus > 100),
    .groups = "drop"
  ) %>%
  as_tibble() %>%
  print(width = Inf)

policy_data %>%
  count(DrivAgeGroup, BonusMalusGroup) %>%
  group_by(DrivAgeGroup) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup() %>%
  ggplot(
    aes(
      x = DrivAgeGroup,
      y = proportion,
      fill = BonusMalusGroup
    )
  ) +
  geom_col() +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Bonus-Malus Distribution by Driver Age",
    x = "Driver Age",
    y = "Proportion of Policies",
    fill = "Bonus-Malus"
  ) +
  theme_minimal()