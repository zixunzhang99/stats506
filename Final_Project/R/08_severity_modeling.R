# ==================================================
# STATS 506 Final Project
# 08 - Severity Modeling
# ==================================================

library(dplyr)
library(splines)
library(MASS)

#
sev_null <- glm(
  ClaimAmount ~ 1,
  family = Gamma(link = "log"),
  data = sev_train
)

summary(sev_null)

#
start_coef <- c(
  unname(coef(sev_null)[1]),
  rep(0, ncol(X) - 1)
)

sev_full <- glm(
  formula = sev_formula,
  family = Gamma(link = "log"),
  data = sev_train,
  start = start_coef,
  control = glm.control(maxit = 100)
)

summary(sev_full)