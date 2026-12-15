# =============================================================================
# PGH · Phase 0B S1 provenance regression tests
# Run from the project root:   Rscript tests/phase0b/run_provenance_tests.R
#
# Synthetic files in a temp folder; a temp register; no network (downloads use
# a local fetch stub). Nothing touches data/, outputs/ or the real register.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble) })
source("R/functions/provenance.R")

tmp <- path(tempdir(), paste0("pgh_prov_", format(Sys.time(), "%H%M%S")))
dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (isTRUE(ok)) "PASS" else "FAIL",
                                           detail = as.character(detail))
}
new_reg  <- function(id) path(tmp, paste0("register_", id, ".csv"))
mk_file  <- function(name, text) { p <- path(tmp, name); writeLines(text, p); p }
mk_zip   <- function(name) {
  src <- mk_file(paste0(name, ".txt"), paste("payload", name))
  z <- path(tmp, paste0(name, ".zip"))
  old <- setwd(tmp); on.exit(setwd(old))
  utils::zip(path_file(z), path_file(src), flags = "-q")
  z
}
zip_ok <- function(z) isTRUE(tryCatch(nrow(utils::unzip(z, list = TRUE)) >= 1,
                                      error = function(e) FALSE, warning = function(w) FALSE))
copy_fetch <- function(src) function(url, destfile, ...) { file_copy(src, destfile, overwrite = TRUE); 0L }

# P01 Registered manual file accepted; retrieved_at = registered_at, basis = proxy
reg <- new_reg("P01"); f <- mk_file("T100_2011.csv", "a,b\n1,2")
r <- register_manual(f, "T100", "2011", reg = reg)
v <- verify_registered(f, reg)
check("P01", "Registered manual file accepted (registration time as proxy)",
      v$ok && v$row$retrieved_at_basis == "registered_proxy" &&
        v$row$retrieved_at == v$row$registered_at, v$status)

# P02 Unregistered manual file rejected
reg <- new_reg("P02"); f <- mk_file("T100_2012.csv", "x")
v <- verify_registered(f, reg)
check("P02", "Unregistered manual file rejected (G1 FAIL)", !v$ok && v$status == "unregistered", v$status)

# P03 Checksum changed after registration rejected
reg <- new_reg("P03"); f <- mk_file("T100_2013.csv", "original")
register_manual(f, "T100", "2013", reg = reg)
writeLines("edited after registration", f)
v <- verify_registered(f, reg)
check("P03", "Content changed after registration rejected",
      !v$ok && v$status == "checksum changed since registration", v$status)

# P04 Reused file keeps its original retrieved_at
reg <- new_reg("P04"); src <- mk_zip("srcP04"); dest <- path(tmp, "DB1B_P04.zip")
a <- acquire_by_script("file://x", dest, "DB1B", "2011Q1", validate = zip_ok,
                       fetch = copy_fetch(src), wait = 0, reg = reg)
Sys.sleep(1.1)
b <- acquire_by_script("file://x", dest, "DB1B", "2011Q1", validate = zip_ok,
                       fetch = copy_fetch(src), wait = 0, reg = reg)
check("P04", "Reused file keeps original retrieved_at",
      a$ok && b$ok && b$action == "reused (registered)" &&
        b$row$retrieved_at == a$row$retrieved_at && nrow(read_register(reg)) == 1,
      paste(a$row$retrieved_at, "|", b$row$retrieved_at))

# P05 file_mtime never copied into retrieved_at
reg <- new_reg("P05"); f <- mk_file("DB1C.MARKET.202510.05NOV2026.csv.zip", "z")
Sys.setFileTime(f, as.POSIXct("2026-09-18 16:30:28", tz = "America/New_York"))
r <- register_manual(f, "DB1C", "202510", reg = reg)
check("P05", "file_mtime (server date) not used as retrieved_at",
      startsWith(r$row$file_mtime, "2026-09-18") && !startsWith(r$row$retrieved_at, "2026-09-18"),
      paste("mtime", r$row$file_mtime, "| retrieved", r$row$retrieved_at))

# P06 Failed / interrupted download creates no file and no register row
reg <- new_reg("P06"); dest <- path(tmp, "DB1B_P06.zip")
trunc_src <- mk_file("truncated.zip", "PK not really a zip")
failing <- function(url, destfile, ...) { file_copy(trunc_src, destfile, overwrite = TRUE)
                                          warning("downloaded length != reported length") }
a <- acquire_by_script("file://x", dest, "DB1B", "2011Q2", validate = zip_ok,
                       fetch = failing, attempts = 2, wait = 0, reg = reg)
b <- acquire_by_script("file://x", path(tmp, "DB1B_P06b.zip"), "DB1B", "2011Q3", validate = zip_ok,
                       fetch = copy_fetch(trunc_src), attempts = 2, wait = 0, reg = reg)
check("P06", "Failed or interrupted download leaves no retrieval record",
      !a$ok && !b$ok && !file_exists(dest) && !file_exists(paste0(dest, ".part")) &&
        nrow(read_register(reg)) == 0, paste(a$action, "|", b$action))

# P07 Reprocessing does not change acquisition metadata
reg <- new_reg("P07"); f <- mk_file("T100_2014.csv", "rows")
register_manual(f, "T100", "2014", reg = reg)
before <- readLines(reg)
for (i in 1:3) { verify_registered(f, reg); provenance_fields(verify_registered(f, reg)$row) }
check("P07", "Reprocessing leaves register byte-identical", identical(readLines(reg), before))

# P08 Re-registration never silently overwrites provenance
reg <- new_reg("P08"); f <- mk_file("T100_2025.csv", "v1")
r1 <- register_manual(f, "T100", "2025", reg = reg)
r2 <- register_manual(f, "T100", "2025", reg = reg)                 # identical content
writeLines("v2 (BTS revision)", f)
r3 <- register_manual(f, "T100", "2025", reg = reg)                 # changed, no supersede
r4 <- register_manual(f, "T100", "2025", supersede = TRUE, reg = reg)
rg <- read_register(reg)
check("P08", "Re-registration: no-op, refusal, explicit supersede keeps old row",
      r2$action == "already registered (no change)" && startsWith(r3$action, "REFUSED") &&
        nrow(rg) == 2 && rg$supersedes[2] == rg$register_id[1] &&
        rg$md5[1] == r1$row$md5 && verify_registered(f, reg)$ok,
      paste(r2$action, "|", r3$action, "|", r4$action))

# P09 Attested backfill: date only, no time invented
reg <- new_reg("P09"); f <- mk_file("T100_2010.csv", "0A")
r <- register_manual(f, "T100", "2010", basis = "attested_date", attested_date = "2026-12-10", reg = reg)
check("P09", "Attested date recorded without a time",
      r$row$retrieved_at == "2026-12-10" && r$row$retrieved_at_basis == "attested_date" &&
        r$row$registered_at != r$row$retrieved_at, r$row$retrieved_at)

# P10 DB1C publisher release stamp parsed from the file name
check("P10", "DB1C source_release parsed from file name",
      source_release_from_name("data/raw/db1c/DB1C.MARKET.202507.18SEP2026.csv.zip") == "18SEP2026" &&
        source_release_from_name("data/raw/t100/T100_2011.csv") == "")

# P11 Unregistered valid file already at the destination is not adopted silently
reg <- new_reg("P11"); dest <- mk_zip("DB1B_P11")
a <- acquire_by_script("file://x", dest, "DB1B", "2011Q4", validate = zip_ok,
                       fetch = copy_fetch(dest), wait = 0, reg = reg)
check("P11", "Unregistered file at destination refused, not adopted",
      !a$ok && startsWith(a$action, "REFUSED") && nrow(read_register(reg)) == 0, a$action)

# P12 Deliberate replacement (R1): identical and changed content both recorded, old rows kept
reg <- new_reg("P12"); f <- mk_file("T100_2026.csv", "0A version")
r0 <- register_manual(f, "T100", "2026", basis = "attested_date", attested_date = "2026-12-10", reg = reg)
r1 <- register_manual(f, "T100", "2026", supersede = TRUE, allow_identical = TRUE, reg = reg)
writeLines("revised by BTS", f)
r2 <- register_manual(f, "T100", "2026", supersede = TRUE, allow_identical = TRUE, reg = reg)
rg <- read_register(reg)
check("P12", "Replacement re-acquisition recorded (identical and changed), history kept",
      nrow(rg) == 3 && rg$supersedes[2] == rg$register_id[1] && rg$supersedes[3] == rg$register_id[2] &&
        rg$md5[1] == rg$md5[2] && rg$md5[3] != rg$md5[2] && rg$retrieved_at[1] == "2026-12-10" &&
        verify_registered(f, reg)$ok && grepl("identical", r1$action) && grepl("changed", r2$action),
      paste(r1$action, "|", r2$action))

out <- bind_rows(results)
print(as.data.frame(out), right = FALSE)
dir_create("tests/phase0b")
write_csv(out, "tests/phase0b/last_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
