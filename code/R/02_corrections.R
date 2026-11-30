# NCD-P-05: corrections to the frozen bundle for edition 3. Needs A and pt from R/01_bundle.R. The bundle itself is not changed.
#
# Fault 1, Table G.1 (comorbidity shares). The conditions are read from HOSPITAL (FKRTL) diagnosis fields, FKL15A and SDX
# (engine "conrtl": every FKRTL claim of the patients with a hospital claim), but edition 2 divided the patient counts by
# all 25,912 patients of the analytic cohort, which also holds 9,316 patients seen in primary care only, who have no hospital
# diagnosis field. The denominator is now the 16,596 patients with at least one hospital claim, the patients whose fields were read.
# Fault 2, Table G.2 (number of comorbidities). In the engine SQL a patient whose claims leave a diagnosis field empty gets a
# NULL in the sum of conditions, and a NULL fell into the ELSE branch, "3+". Edition 2 printed 3+ = 898 patients (5.4%), more
# than the recorded conditions can hold. The table is rebuilt in R from the raw hospital rows (data/hospital_claims.rds, made by
# R/00_extract.R), where a missing field is "no diagnosis here" and every flag is TRUE or FALSE. Until that file is in data/
# the table is withheld (A$comorbid_count is NULL); the edition-2 table is kept as A$ed2_comorbid_count.
# Fault 3, cost. The engine summed FKL47, the CLAIMED amount. Every ARC cost figure uses FKL48, the VERIFIED amount (PI, 7 Nov
# 2026). The cost tables are rebuilt from the same raw rows with FKL48 (A$cost_year, A$surg_cost_year, A$cost_setting,
# A$cbg_top, A$surg_cost_per_ep, A$pareto and the two totals). Before they are replaced, the same code run on FKL47 must give
# the bundle's tables back (parity check below); until the file is in data/ the bundle's claimed-amount tables stay and are
# labelled as such (COST_LABEL).
stopifnot(nrow(pt) == A$cohort_flow$analytic_cohort, A$n_eye_pts == nrow(pt))

# ---- Fault 1: patients with at least one hospital claim -----------------------------------------------------------
# Every patient with a hospital claim falls in exactly one row of the edition-2 count table (a NULL term sent a patient to
# "3+", it never dropped one), so its rows sum to the number of patients whose hospital diagnosis fields were read.
HOSP_PTS <- sum(A$comorbid_count$n_pts)
stopifnot(HOSP_PTS == sum(pt$n_rjtl + pt$n_ritl > 0), HOSP_PTS == A$meta$case_pids, HOSP_PTS <= nrow(pt))
A$n_hosp_pts <- HOSP_PTS
A$n_no_hosp_pts <- nrow(pt) - HOSP_PTS
A$ed2_comorbid <- A$comorbid
A$comorbid$pct <- round(100 * A$comorbid$n_pts / HOSP_PTS, 1)

# ---- Raw hospital rows (R/00_extract.R); absent until the extract has been run ---------------------------------------
# Conditions of Table G.1 (eight, regular expressions exactly as the engine wrote them, incl. its precedence for anaemia) and
# the five of them the engine counted for Table G.2.
COM_RX <- c(premie = "P07", pneum = "J1[2-8]", hf = "I50", sepsis = "A4[01]", malnut = "E4[0-6]",
            anemia = "D5[0-9]|D6[0-4]", epilepsy = "G40", multi = "Q89")
COM_FIVE <- c("premie", "pneum", "hf", "malnut", "multi")
COM_KEY <- c("Prematuritas/BBLR (P07)" = "premie", "Pneumonia/ISPA bawah (J12-18)" = "pneum", "Gagal Jantung (I50)" = "hf",
             "Sepsis (A40-41)" = "sepsis", "Malnutrisi (E40-46)" = "malnut", "Anemia (D50-64)" = "anemia",
             "Epilepsi/Kejang (G40)" = "epilepsy", "Anomali multipel (Q89)" = "multi")
up <- function(x) toupper(as.character(x))
# SQL three-valued logic: NULL ~ pattern is NULL (here NA), NULL OR TRUE is TRUE, NULL OR FALSE is NULL.
rxm <- function(rx, x) { r <- grepl(rx, x, perl = TRUE); r[is.na(x)] <- NA; r }
or3 <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE))
# SQL round() on numeric rounds halves away from zero; R round() rounds halves to even.
rnd <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-7) / 10^d
claims_file <- "data/hospital_claims.rds"
A$ed2_comorbid_count <- A$comorbid_count
A$comorbid_count <- NULL # no corrected Table G.2 until the raw hospital rows are in data/
A$comorbid_recomputed <- FALSE
A$cost_recomputed <- FALSE
A$cost_field <- "FKL47"
if (file.exists(claims_file)) {
  cl <- readRDS(claims_file)
  cl$PSTV01 <- as.character(cl$PSTV01)
  stopifnot(length(unique(cl$PSTV01)) == HOSP_PTS, all(unique(cl$PSTV01) %in% as.character(pt$pid)))

  # ---- Fault 2: comorbidity flags per patient (a missing field is "no diagnosis here") ------------------------------
  dxu <- up(cl$FKL15A)
  sdu <- up(cl$SDX)
  has <- function(rx) (!is.na(dxu) & grepl(paste0("^", rx), dxu, perl = TRUE)) |
    (!is.na(sdu) & grepl(paste0("(^|[^A-Z])", rx), sdu, perl = TRUE))
  flags <- rowsum(sapply(COM_RX, function(rx) as.integer(has(rx))), cl$PSTV01, reorder = TRUE) > 0
  stopifnot(nrow(flags) == HOSP_PTS)
  # the counts of Table G.1 must come back exactly from the raw rows
  old <- setNames(A$ed2_comorbid$n_pts, COM_KEY[A$ed2_comorbid$komorbid])
  if (!all(colSums(flags)[names(old)] == old)) stop("Table G.1 counts from the raw hospital rows differ from the bundle.")
  ncc <- rowSums(flags[, COM_FIVE, drop = FALSE])
  lab <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cc <- data.frame(n_komorbid = c("0", "1", "2", "3+"))
  cc$n_pts <- as.numeric(vapply(cc$n_komorbid, function(k) sum(lab == k), numeric(1)))
  cc$pct <- round(100 * cc$n_pts / sum(cc$n_pts), 1)
  stopifnot(sum(cc$n_pts) == HOSP_PTS)
  # edition-2 rule on the same rows: a term is NULL when every claim of the patient is NULL for it, and a NULL sum fell into "3+"
  term3 <- function(rx) {
    a <- or3(rxm(paste0("^", rx), cl$FKL15A), rxm(paste0("(^|[^A-Z])", rx), cl$SDX))
    pid_any <- tapply(a %in% TRUE, cl$PSTV01, any)
    pid_na <- tapply(!is.na(a), cl$PSTV01, any) # TRUE when the patient has at least one non-NULL claim for the term
    ifelse(pid_any, 1L, ifelse(pid_na, 0L, NA_integer_))
  }
  t3 <- sapply(c(P07 = "P07", J = "J1[2-8]", I50 = "I50", E4 = "E4[0-6]", Q89 = "Q89"), term3)
  s3 <- rowSums(t3)
  lab_old <- ifelse(is.na(s3), "3+", ifelse(s3 >= 3, "3+", as.character(s3)))
  old_tab <- vapply(cc$n_komorbid, function(k) sum(lab_old == k), numeric(1))
  if (!all(old_tab == A$ed2_comorbid_count$n_pts[match(cc$n_komorbid, A$ed2_comorbid_count$n_komorbid)])) {
    stop("The edition-2 count table (NULL rule) does not come back from the raw hospital rows.")
  }
  A$n_null_misfiled <- sum(is.na(s3)) # patients with a missing term, filed under 3+ by the NULL rule
  A$comorbid_count <- cc
  A$comorbid_recomputed <- TRUE

  # ---- Fault 3: cost tables from the raw rows, claimed (FKL47, parity check) and verified (FKL48) ---------------------
  cl$yr <- as.integer(cl$year)
  cl$d <- as.Date(cl$FKL03)
  cl$w <- as.numeric(cl$PSTV15)
  dx_re <- "^Q[0-9][0-9]"
  cong <- Reduce(or3, list(rxm(dx_re, up(cl$FKL15A)), rxm(dx_re, up(cl$FKL16)), rxm(dx_re, up(cl$FKL17A)),
                           rxm(dx_re, up(cl$FKL18)), rxm("(^|[^A-Z])Q[0-9][0-9]", up(cl$SDX))))
  fk19 <- up(cl$FKL19A)
  chd <- rxm("KARDIOTORASIK|KATETERISASI JANTUNG|BEDAH JANTUNG|OPERASI.*JANTUNG|JANTUNG ANOMALI", fk19)
  cleft <- rxm("BIBIR SUMBING|LANGIT-LANGIT|LABIOPLASTI|PALATOPLASTI", fk19)
  corr <- or3(chd, cleft)
  cl$keep <- (cong %in% TRUE) | (corr %in% TRUE) # the engine's mh universe among FKRTL claims
  cl$surg <- corr %in% TRUE
  cl$day <- cl$surg & (cl$FKL10 %in% 1)
  cl$inp <- cl$FKL10 %in% 2
  cl$cbg <- trimws(fk19)
  mh <- cl[cl$keep, ]
  # the rows of the case universe must be the rows the bundle counts (year x level)
  got <- table(mh$yr, ifelse(mh$inp, "fkrtl_inp", "fkrtl_out"))
  u <- A$util_year[A$util_year$lvl != "fktp", ]
  want <- tapply(u$raw_visits, list(u$yr, u$lvl), sum)
  if (!setequal(rownames(got), rownames(want)) || !all(as.matrix(got) == want[rownames(got), colnames(got), drop = FALSE])) {
    stop("The hospital rows that pass the case rule do not match the bundle's visits by year and level (A$util_year).")
  }
  stopifnot(length(unique(mh$PSTV01)) == HOSP_PTS)

  cost_tables <- function(m, col) {
    m$cost <- ifelse(m[[col]] > 0, m[[col]], NA_real_)
    pos <- m[!is.na(m$cost), ]
    out <- list()
    out$cost_year <- do.call(rbind, lapply(split(pos, pos$yr), function(g) data.frame(
      yr = g$yr[1], n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * g$w) / 1e9, 1),
      mean_cost = rnd(mean(g$cost)), median_cost = unname(quantile(g$cost, 0.5, type = 7)))))
    out$surg_cost_year <- do.call(rbind, lapply(split(pos, pos$yr), function(g) data.frame(
      yr = g$yr[1], surg_bil = if (any(g$surg)) rnd(sum(g$cost[g$surg] * g$w[g$surg]) / 1e9, 1) else NA_real_,
      all_eye_bil = rnd(sum(g$cost * g$w) / 1e9, 1), n_surg_claims = sum(g$surg))))
    kat <- ifelse(pos$surg & pos$day, "Koreksi bedah (day-case/RJ)", ifelse(pos$surg, "Koreksi bedah (rawat inap)",
            ifelse(pos$inp, "Rawat inap anomali (non-koreksi)", "Rawat jalan anomali (non-koreksi)")))
    cs <- do.call(rbind, lapply(split(pos, kat), function(g) data.frame(
      n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * g$w) / 1e9, 2), mean_cost = rnd(mean(g$cost)))))
    cs <- data.frame(kategori = rownames(cs), cs, row.names = NULL)
    out$cost_setting <- cs[order(-cs$total_bil_idr), ]
    cb <- m[!is.na(m$cbg) & m$cbg != "", ]
    cbt <- do.call(rbind, lapply(split(cb, cb$cbg), function(g) data.frame(
      n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * g$w, na.rm = TRUE) / 1e9, 2),
      mean_cost = if (all(is.na(g$cost))) NA_real_ else rnd(mean(g$cost, na.rm = TRUE)))))
    cbt <- data.frame(cbg = rownames(cbt), cbt, row.names = NULL)
    out$cbg_top <- head(cbt[order(-cbt$total_bil_idr, cbt$cbg), ], 15)
    sg <- pos[pos$surg & !is.na(pos$d), ]
    ep <- aggregate(cost ~ PSTV01 + d, sg, sum)
    ep$yr <- as.integer(format(ep$d, "%Y"))
    out$surg_cost_per_ep <- do.call(rbind, lapply(split(ep, ep$yr), function(g) data.frame(
      yr = g$yr[1], n_episodes = nrow(g), mean_cost_per_ep = rnd(mean(g$cost)),
      median_cost_per_ep = unname(quantile(g$cost, 0.5, type = 7)))))
    # patient level: total cost and correction cost over the patient's hospital rows (NA when a patient has none)
    tc <- tapply(pos$cost, pos$PSTV01, sum)
    sc <- tapply(pos$cost[pos$surg], pos$PSTV01[pos$surg], sum)
    ptc <- data.frame(pid = as.character(pt$pid), w = pt$w)
    ptc$total_cost <- unname(tc[ptc$pid])
    ptc$surg_cost <- unname(sc[ptc$pid])
    pc <- ptc[!is.na(ptc$total_cost) & ptc$total_cost > 0, ]
    pc <- pc[order(-pc$total_cost), ]
    pc$cum <- cumsum(pc$total_cost * pc$w) / sum(pc$total_cost * pc$w)
    pc$cump <- cumsum(pc$w) / sum(pc$w)
    out$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
      spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
    out$cost_total_bil <- round(sum(ptc$total_cost * ptc$w, na.rm = TRUE) / 1e9, 1)
    out$surg_cost_total_bil <- round(sum(ptc$surg_cost * ptc$w, na.rm = TRUE) / 1e9, 1)
    out$pt_cost <- ptc
    out
  }
  # Parity: the same code on FKL47 must give back the cost tables of the bundle (units in the last printed digit allowed).
  claimed <- cost_tables(mh, "FKL47")
  same <- function(new, old, cols, tol) {
    n <- merge(new, old, by = cols$key, suffixes = c(".n", ".o"))
    if (nrow(n) != nrow(old) || nrow(new) != nrow(old)) return(FALSE)
    all(vapply(cols$val, function(v) isTRUE(all(abs(n[[paste0(v, ".n")]] - n[[paste0(v, ".o")]]) <= tol[[v]] | (is.na(n[[paste0(v, ".n")]]) & is.na(n[[paste0(v, ".o")]])))), logical(1)))
  }
  chk <- c(
    cost_year = same(claimed$cost_year, A$cost_year, list(key = "yr", val = c("n_claims", "total_bil_idr", "mean_cost", "median_cost")),
                     list(n_claims = 0, total_bil_idr = 0.1001, mean_cost = 1.001, median_cost = 0.5)),
    surg_cost_year = same(claimed$surg_cost_year, A$surg_cost_year, list(key = "yr", val = c("surg_bil", "all_eye_bil", "n_surg_claims")),
                          list(surg_bil = 0.1001, all_eye_bil = 0.1001, n_surg_claims = 0)),
    cost_setting = same(claimed$cost_setting, A$cost_setting, list(key = "kategori", val = c("n_claims", "total_bil_idr", "mean_cost")),
                        list(n_claims = 0, total_bil_idr = 0.01001, mean_cost = 1.001)),
    cbg_top = same(claimed$cbg_top, A$cbg_top, list(key = "cbg", val = c("n_claims", "total_bil_idr", "mean_cost")),
                   list(n_claims = 0, total_bil_idr = 0.01001, mean_cost = 1.001)),
    surg_cost_per_ep = same(claimed$surg_cost_per_ep, A$surg_cost_per_ep, list(key = "yr", val = c("n_episodes", "mean_cost_per_ep", "median_cost_per_ep")),
                            list(n_episodes = 0, mean_cost_per_ep = 1.001, median_cost_per_ep = 0.5)),
    pareto = isTRUE(all(abs(claimed$pareto$spend_share - A$pareto$spend_share) <= 0.2)),
    totals = abs(claimed$cost_total_bil - A$cost_total_bil) <= 0.1001 && abs(claimed$surg_cost_total_bil - A$surg_cost_total_bil) <= 0.1001
  )
  A$cost_parity <- chk
  # ARC_PARITY=warn only lets a test run on made-up rows continue; leave it unset for the real run.
  if (!all(chk) && Sys.getenv("ARC_PARITY") != "warn") {
    stop("Cost tables rebuilt on FKL47 do not match the bundle: ", paste(names(chk)[!chk], collapse = ", "))
  }
  verified <- cost_tables(mh, "FKL48")
  A$ed2_cost <- A[c("cost_year", "surg_cost_year", "cost_setting", "cbg_top", "surg_cost_per_ep", "pareto", "cost_total_bil", "surg_cost_total_bil")]
  for (nm in names(A$ed2_cost)) A[[nm]] <- verified[[nm]]
  A$cost_recomputed <- TRUE
  A$cost_field <- "FKL48"
  # patient-level cost columns follow the verified amount
  pt$total_cost <- verified$pt_cost$total_cost
  pt$surg_cost <- verified$pt_cost$surg_cost
}
COST_LABEL <- if (A$cost_recomputed) "verified amount (FKL48)" else "claimed amount (FKL47)"
A$pt <- pt # the patient table with the verified cost columns, labelled next by R/03_labels_en.R
