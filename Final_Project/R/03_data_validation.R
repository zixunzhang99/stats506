# ==================================================
# STATS 506 Final Project
# 03 - SQL Data Validation
# ==================================================

library(DBI)
library(RSQLite)

# Connect to the existing database in read-only mode
con <- dbConnect(
  SQLite(),
  dbname = "Final_Project/database/insurance.sqlite",
  flags = RSQLite::SQLITE_RO
)


# ==================================================
# 1. Missing Value Assessment
# ==================================================

missing_values <- dbGetQuery(con, "
    SELECT
        'frequency_raw' AS table_name,
        COUNT(*) AS total_records,
        COUNT(*) - COUNT(IDpol) AS missing_IDpol,
        COUNT(*) - COUNT(ClaimNb) AS missing_ClaimNb,
        COUNT(*) - COUNT(Exposure) AS missing_Exposure,
        COUNT(*) - COUNT(VehPower) AS missing_VehPower,
        COUNT(*) - COUNT(VehAge) AS missing_VehAge,
        COUNT(*) - COUNT(DrivAge) AS missing_DrivAge,
        COUNT(*) - COUNT(BonusMalus) AS missing_BonusMalus,
        COUNT(*) - COUNT(VehBrand) AS missing_VehBrand,
        COUNT(*) - COUNT(VehGas) AS missing_VehGas,
        COUNT(*) - COUNT(Area) AS missing_Area,
        COUNT(*) - COUNT(Density) AS missing_Density,
        COUNT(*) - COUNT(Region) AS missing_Region,
        NULL AS missing_ClaimAmount
    FROM frequency_raw

    UNION ALL

    SELECT
        'severity_raw',
        COUNT(*),
        COUNT(*) - COUNT(IDpol),
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        NULL,
        COUNT(*) - COUNT(ClaimAmount)
    FROM severity_raw;
")


# ==================================================
# 2. Policy Identifier Uniqueness
# ==================================================

policy_uniqueness <- dbGetQuery(con, "
    SELECT
        COUNT(*) AS total_records,
        COUNT(IDpol) AS nonmissing_ids,
        COUNT(DISTINCT IDpol) AS unique_policies,
        COUNT(IDpol) - COUNT(DISTINCT IDpol)
            AS duplicate_id_records
    FROM frequency_raw;
")


# ==================================================
# 3. Referential Integrity
# ==================================================

referential_integrity <- dbGetQuery(con, "
    SELECT
        COUNT(*) AS unmatched_claim_records,
        COUNT(DISTINCT s.IDpol) AS unmatched_policy_ids,
        COALESCE(SUM(s.ClaimAmount), 0) AS unmatched_loss
    FROM severity_raw AS s
    WHERE NOT EXISTS (
        SELECT 1
        FROM frequency_raw AS f
        WHERE f.IDpol = s.IDpol
    );
")


# ==================================================
# 4. Frequency Data Validation
# ==================================================

frequency_validation <- dbGetQuery(con, "
    SELECT
        COUNT(*) AS total_policies,

        SUM(CASE
            WHEN Exposure <= 0 THEN 1 ELSE 0
        END) AS nonpositive_exposure,

        SUM(CASE
            WHEN Exposure > 1 THEN 1 ELSE 0
        END) AS exposure_above_one,

        SUM(CASE
            WHEN ClaimNb < 0 THEN 1 ELSE 0
        END) AS negative_claim_counts,

        SUM(CASE
            WHEN ClaimNb != CAST(ClaimNb AS INTEGER)
            THEN 1 ELSE 0
        END) AS noninteger_claim_counts,

        SUM(CASE
            WHEN ClaimNb = 0 THEN 1 ELSE 0
        END) AS zero_claim_policies,

        SUM(CASE
            WHEN ClaimNb > 0 THEN 1 ELSE 0
        END) AS positive_claim_policies,

        MIN(Exposure) AS min_exposure,
        MAX(Exposure) AS max_exposure,
        MAX(ClaimNb) AS max_claim_count

    FROM frequency_raw;
")


# ==================================================
# 5. Severity Data Validation
# ==================================================

severity_validation <- dbGetQuery(con, "
    SELECT
        COUNT(*) AS total_claim_records,

        SUM(CASE
            WHEN ClaimAmount < 0 THEN 1 ELSE 0
        END) AS negative_claim_amounts,

        SUM(CASE
            WHEN ClaimAmount = 0 THEN 1 ELSE 0
        END) AS zero_claim_amounts,

        SUM(CASE
            WHEN ClaimAmount > 0 THEN 1 ELSE 0
        END) AS positive_claim_amounts,

        MIN(ClaimAmount) AS min_claim_amount,
        AVG(ClaimAmount) AS mean_claim_amount,
        MAX(ClaimAmount) AS max_claim_amount,
        SUM(ClaimAmount) AS total_claim_amount

    FROM severity_raw;
")


# ==================================================
# 6. Claim Count Reconciliation
# ==================================================

claim_reconciliation <- dbGetQuery(con, "
    WITH severity_counts AS (
        SELECT
            IDpol,
            COUNT(*) AS severity_count,
            SUM(ClaimAmount) AS total_loss
        FROM severity_raw
        GROUP BY IDpol
    ),

    reconciliation AS (
        SELECT
            f.IDpol,
            f.ClaimNb,
            COALESCE(s.severity_count, 0) AS severity_count,
            COALESCE(s.total_loss, 0) AS total_loss
        FROM frequency_raw AS f
        LEFT JOIN severity_counts AS s
            ON f.IDpol = s.IDpol
    )

    SELECT
        CASE
            WHEN ClaimNb IS NULL
                THEN 'Missing reported count'
            WHEN ClaimNb = severity_count
                THEN 'Matched'
            WHEN ClaimNb > severity_count
                THEN 'Reported count higher'
            WHEN ClaimNb < severity_count
                THEN 'Severity count higher'
        END AS reconciliation_status,

        COUNT(*) AS n_policies,
        SUM(ClaimNb) AS reported_claims,
        SUM(severity_count) AS recorded_claims,
        SUM(ClaimNb - severity_count) AS claim_difference,
        SUM(total_loss) AS total_loss

    FROM reconciliation
    GROUP BY reconciliation_status;
")


# ==================================================
# 7. Baseline Portfolio Summary
# ==================================================

portfolio_summary <- dbGetQuery(con, "
    WITH frequency_summary AS (
        SELECT
            COUNT(*) AS total_policies,
            SUM(Exposure) AS total_exposure,
            SUM(ClaimNb) AS reported_claims
        FROM frequency_raw
    ),

    severity_summary AS (
        SELECT
            COUNT(*) AS recorded_claims,
            SUM(ClaimAmount) AS total_loss
        FROM severity_raw
    )

    SELECT
        f.total_policies,
        f.total_exposure,
        f.reported_claims,
        s.recorded_claims,
        s.total_loss,

        1.0 * f.reported_claims
            / NULLIF(f.total_exposure, 0)
            AS reported_frequency,

        1.0 * s.recorded_claims
            / NULLIF(f.total_exposure, 0)
            AS recorded_frequency,

        1.0 * s.total_loss
            / NULLIF(s.recorded_claims, 0)
            AS observed_severity,

        1.0 * s.total_loss
            / NULLIF(f.total_exposure, 0)
            AS observed_pure_premium

    FROM frequency_summary AS f
    CROSS JOIN severity_summary AS s;
")


# Close database connection
dbDisconnect(con)