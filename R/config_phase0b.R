# =============================================================================
# PGH · Phase 0B frozen release boundaries (S0)
# -----------------------------------------------------------------------------
# PGH is a reproducible research snapshot. These boundaries are frozen for the
# whole 0B execution; months released later are "not yet released", not missing.
# Change only through a dated record in decisions/.
# =============================================================================

PHASE0B_FROZEN_ON    <- "2026-12-11"

DB1B_FIRST_QUARTER   <- "2010Q1"
DB1B_LAST_QUARTER    <- "2025Q2"   # final legacy quarter (TranStats DB1BMarket, Q2/2025)
DB1C_FIRST_MONTH     <- "2025-07"
DB1C_EXPECTED_LATEST <- "2026-08"  # BTS DB1C Market page lists Jul 2025 – Aug 2026 (checked 2026-12-11)
T100_FIRST_MONTH     <- "2010-01"
T100_EXPECTED_LATEST <- "2026-09"  # TranStats verified 2026-12-10; Sep 2026 present in the 0A download (G5)
CPI_START            <- "2010-01"  # one BLS pull at 0B start (B0)

# T-100 2025 and 2026 are re-downloaded (owner decision 2026-12-11) because BTS
# revised Oct 2025 – Jul 2026 on 2026-11-12. Phase 0A files are archived, not
# overwritten, and compared by checksum, schema, monthly rows and totals.
T100_REDOWNLOAD_YEARS <- c(2025, 2026)
