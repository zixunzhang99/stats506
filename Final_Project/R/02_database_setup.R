# ==================================================
# STATS 506 Final Project
# 02 - Database Setup
# ==================================================

library(DBI)
library(RSQLite)

# Load raw datasets
source("Final_Project/R/01_data_import.R")

# Create database directory
dir.create(
  "Final_Project/database",
  showWarnings = FALSE
)

# Connect to SQLite database
con <- dbConnect(
  SQLite(),
  dbname = "Final_Project/database/insurance.sqlite"
)

# Import frequency dataset
dbWriteTable(
  con,
  name = "frequency_raw",
  value = freq_raw,
  overwrite = TRUE
)

# Import severity dataset
dbWriteTable(
  con,
  name = "severity_raw",
  value = sev_raw,
  overwrite = TRUE
)

# Validate imported record counts
stopifnot(
  dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM frequency_raw;
  ")$n == nrow(freq_raw),
  
  dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM severity_raw;
  ")$n == nrow(sev_raw)
)

# Close database connection
dbDisconnect(con)
