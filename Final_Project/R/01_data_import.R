# ==================================================
# STATS 506 Final Project
# 01 - Data Import
# ==================================================

library(dplyr)

# Load raw datasets
load("Final_Project/data/freMTPL2freq.rda")
load("Final_Project/data/freMTPL2sev.rda")

# Assign consistent dataset names
freq_raw <- freMTPL2freq
sev_raw <- freMTPL2sev

# Prepare data types for SQL import
freq_raw <- freq_raw %>%
  mutate(across(where(is.factor), as.character))

sev_raw <- sev_raw %>%
  mutate(across(where(is.factor), as.character))
