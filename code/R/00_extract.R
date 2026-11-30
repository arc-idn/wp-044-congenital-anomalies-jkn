# NCD-P-05 STEP 0: copy the raw hospital (FKRTL) claim rows of the congenital cohort into data/hospital_claims.rds.
# Run only to create or refresh that file. SELECT only, one read-only snapshot. No cleaning, flags, counts or aggregation
# in SQL: the case rule, the comorbidity logic and the cost tables are in R/02_corrections.R, which runs from the file.
#
# Who: the patients of the frozen bundle (pt$pid) who have at least one hospital claim in the analytic universe
# (n_rjtl + n_ritl > 0; 16,596 patients, the same patients as the engine's "conpid" table and the rows of the comorbidity count
# table). What: every FKRTL claim 2015-2024 of those patients, whatever its diagnosis, exactly as the engine's "conrtl"
# table did (R/engine_congenital.R), with the raw columns the report needs and their BPJS names:
#   PSTV01 patient, year, PSTV15 weight of the claim row, FKL03 admission date, FKL10 outpatient (1) / inpatient (2),
#   FKL15A FKL16 FKL17A FKL18 SDX diagnosis fields, FKL19A INA-CBG text, FKL47 claimed amount, FKL48 verified amount.
# Both cost columns are kept so that the old claimed-amount tables can be reproduced (parity check) and the verified amount
# (FKL48, the amount every ARC cost figure uses) can be tabulated beside them.
#
# Credentials: libpq reads PGPASSWORD or ~/.pgpass; nothing is stored here. Optional: BPJS_DB_HOST, BPJS_DB_PORT,
# BPJS_DB_NAME, BPJS_DB_USER. Run from the project folder: Rscript analysis/R/00_extract.R
# Expected: 16,596 patients; at least 80,049 claim rows (the rows that pass the case rule); every patient has >= 1 row.
required <- c("DBI", "RPostgres", "bit64")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing, FALSE), collapse = ", "), "))")
suppressPackageStartupMessages(library(bit64))
ROOT <- if (dir.exists("analysis")) "analysis" else "."
DATA <- file.path(ROOT, "data")
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
B <- readRDS(file.path(ROOT, "congenital_anomalies_jkn_aggregates.rds"))
hosp <- as.numeric(B$pt$n_rjtl) + as.numeric(B$pt$n_ritl) > 0
pids <- unique(as.character(B$pt$pid[hosp]))
n_expected <- sum(as.numeric(B$comorbid_count$n_pts)) # the rows of the published count table are the patients with a hospital claim
if (length(pids) != n_expected) stop("Patients with a hospital claim in the bundle: ", length(pids), ", expected ", n_expected)
n_rows_min <- sum(as.numeric(B$util_year$raw_visits[B$util_year$lvl != "fktp"]))
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("BPJS_DB_USER"))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
rows <- list()
n_sql <- 0L
for (ch in split(pids, ceiling(seq_along(pids) / 2000))) {
  where <- paste0(
    "year BETWEEN 2015 AND 2024 AND (\"PSTV01\"::bigint)::text IN (",
    paste(DBI::dbQuoteLiteral(con, ch), collapse = ","), ")"
  )
  rows[[length(rows) + 1]] <- q(paste0(
    "SELECT (\"PSTV01\"::bigint)::text AS \"PSTV01\", year::int AS year, \"PSTV15\"::numeric AS \"PSTV15\", \"FKL03\"::date AS \"FKL03\", ",
    "\"FKL10\"::int AS \"FKL10\", \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\", \"FKL19A\", ",
    "\"FKL47\"::numeric AS \"FKL47\", \"FKL48\"::numeric AS \"FKL48\" FROM reguler.fkrtl WHERE ", where
  ))
  n_sql <- n_sql + q(paste0("SELECT count(*)::int AS n FROM reguler.fkrtl WHERE ", where))$n
}
x <- do.call(rbind, rows)
if (nrow(x) != n_sql) stop("Row count mismatch: ", nrow(x), " read, ", n_sql, " in the source.")
n_pts <- length(unique(x$PSTV01))
if (n_pts != length(pids)) stop("Patients with a hospital claim: ", n_pts, " read, ", length(pids), " expected from the bundle.")
if (nrow(x) < n_rows_min) stop("Fewer claim rows (", nrow(x), ") than the ", n_rows_min, " rows the bundle counts as hospital claims.")
saveRDS(x, file.path(DATA, "hospital_claims.rds"), compress = "xz")
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
message("hospital_claims.rds: ", nrow(x), " claim rows, ", n_pts, " patients (expected ", n_expected, " patients, at least ", n_rows_min, " rows)")
f <- file.path(DATA, "hospital_claims.rds")
write.csv(data.frame(
  file = "hospital_claims.rds", rows = nrow(x), source_rows = n_sql, patients = n_pts, expected_patients = n_expected,
  md5 = unname(tools::md5sum(f)), bytes = file.size(f), extracted = format(Sys.time())
), file.path(DATA, "hospital_claims_manifest.csv"), row.names = FALSE)
