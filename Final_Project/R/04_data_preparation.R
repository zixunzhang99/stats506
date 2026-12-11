# ==================================================
# STATS 506 Final Project
# 04 - SQL Data Preparation
# ==================================================

library(DBI)
library(RSQLite)

con <- dbConnect(
  SQLite(),
  dbname = "Final_Project/database/insurance.sqlite",
  flags = RSQLite::SQLITE_RW
)

tryCatch({
  
  dbWithTransaction(con, {
    
    # ==================================================
    # 1. Create Indexes
    # ==================================================
    
    dbExecute(con, "
        CREATE UNIQUE INDEX IF NOT EXISTS idx_frequency_id
        ON frequency_raw(IDpol);
    ")
    
    dbExecute(con, "
        CREATE INDEX IF NOT EXISTS idx_severity_id
        ON severity_raw(IDpol);
    ")
    
    
    # ==================================================
    # 2. Aggregate Severity Data
    # ==================================================
    
    dbExecute(con, "
        DROP TABLE IF EXISTS severity_agg;
    ")
    
    dbExecute(con, "
        CREATE TABLE severity_agg AS
        SELECT
            IDpol,
            COUNT(*) AS RecordedClaimNb,
            SUM(ClaimAmount) AS TotalClaimAmount
        FROM severity_raw
        GROUP BY IDpol;
    ")
    
    
    # ==================================================
    # 3. Construct Policy-Level Analytical Data
    # ==================================================
    
    dbExecute(con, "
        DROP TABLE IF EXISTS policy_data;
    ")
    
    dbExecute(con, "
        CREATE TABLE policy_data AS
        SELECT
            f.*,
            COALESCE(s.RecordedClaimNb, 0)
                AS RecordedClaimNb,
            COALESCE(s.TotalClaimAmount, 0)
                AS TotalClaimAmount
        FROM frequency_raw AS f
        LEFT JOIN severity_agg AS s
            ON f.IDpol = s.IDpol;
    ")
    
    
    # ==================================================
    # 4. Construct Claim-Level Analytical Data
    # ==================================================
    
    dbExecute(con, "
        DROP TABLE IF EXISTS claim_data;
    ")
    
    dbExecute(con, "
        CREATE TABLE claim_data AS
        SELECT
            s.IDpol,
            s.ClaimAmount,
            f.VehPower,
            f.VehAge,
            f.DrivAge,
            f.BonusMalus,
            f.VehBrand,
            f.VehGas,
            f.Area,
            f.Density,
            f.Region
        FROM severity_raw AS s
        INNER JOIN frequency_raw AS f
            ON s.IDpol = f.IDpol;
    ")
    
    
    # ==================================================
    # 5. Integration Validation
    # ==================================================
    
    integration_validation <- dbGetQuery(con, "
        SELECT
            'frequency_raw' AS table_name,
            COUNT(*) AS n_records,
            COUNT(DISTINCT IDpol) AS n_policies,
            SUM(ClaimNb) AS n_claims,
            SUM(Exposure) AS total_exposure,
            NULL AS total_loss
        FROM frequency_raw

        UNION ALL

        SELECT
            'severity_raw',
            COUNT(*),
            COUNT(DISTINCT IDpol),
            COUNT(*),
            NULL,
            SUM(ClaimAmount)
        FROM severity_raw

        UNION ALL

        SELECT
            'severity_agg',
            COUNT(*),
            COUNT(DISTINCT IDpol),
            SUM(RecordedClaimNb),
            NULL,
            SUM(TotalClaimAmount)
        FROM severity_agg

        UNION ALL

        SELECT
            'policy_data',
            COUNT(*),
            COUNT(DISTINCT IDpol),
            SUM(ClaimNb),
            SUM(Exposure),
            SUM(TotalClaimAmount)
        FROM policy_data

        UNION ALL

        SELECT
            'claim_data',
            COUNT(*),
            COUNT(DISTINCT IDpol),
            COUNT(*),
            NULL,
            SUM(ClaimAmount)
        FROM claim_data;
    ")
    
    raw_freq <- subset(
      integration_validation,
      table_name == "frequency_raw"
    )
    
    raw_sev <- subset(
      integration_validation,
      table_name == "severity_raw"
    )
    
    agg_sev <- subset(
      integration_validation,
      table_name == "severity_agg"
    )
    
    policy <- subset(
      integration_validation,
      table_name == "policy_data"
    )
    
    claim <- subset(
      integration_validation,
      table_name == "claim_data"
    )
    
    # Validate record counts and financial totals
    stopifnot(
      policy$n_records == raw_freq$n_records,
      policy$n_records == policy$n_policies,
      claim$n_records == raw_sev$n_records,
      claim$n_policies == raw_sev$n_policies,
      agg_sev$n_records == raw_sev$n_policies,
      agg_sev$n_claims == raw_sev$n_claims,
      policy$n_claims == raw_freq$n_claims,
      policy$n_claims == claim$n_claims,
      isTRUE(all.equal(
        policy$total_exposure,
        raw_freq$total_exposure
      )),
      isTRUE(all.equal(
        agg_sev$total_loss,
        raw_sev$total_loss
      )),
      isTRUE(all.equal(
        policy$total_loss,
        raw_sev$total_loss
      )),
      isTRUE(all.equal(
        claim$total_loss,
        raw_sev$total_loss
      ))
    )
    
    # Validate policy-level claim reconciliation
    stopifnot(
      dbGetQuery(con, "
          SELECT COUNT(*) AS n_mismatches
          FROM policy_data
          WHERE ClaimNb != RecordedClaimNb
             OR ClaimNb IS NULL
             OR RecordedClaimNb IS NULL;
      ")$n_mismatches == 0
    )
    
  })
  
}, finally = {
  dbDisconnect(con)
})
