# Step 9. Checks of the data and sizes of the choices of the analysis (Appendix A.1). Reads the list A, the patient table pt and the hospital rows
# of the case universe `mh` (made by R/02_corrections.R from data/hospital_claims.rds); writes the list CK that the appendix and the number register
# read, and nothing to disk. A check that fails stops the render.

CK <- list()
stopifnot(exists("mh"), is.data.frame(mh), isTRUE(A$cost_recomputed), isTRUE(A$comorbid_recomputed))

# ---- size of the cohort rule: corrections of patients without a code from Q00 to Q99 (primary_rank 9 of the patient table) ----------------------
rank_of <- pt$primary_rank[match(mh$PSTV01, as.character(pt$pid))]
ms <- mh[mh$surg & !is.na(mh$d), ]
ms$noq <- rank_of[mh$surg & !is.na(mh$d)] == 9
# one correction episode = one date for one patient, carrying the weight of the patient (as the engine counted it)
ep <- stats::aggregate(w ~ PSTV01 + d + noq, ms, max)
ep$yr <- as.integer(format(ep$d, "%Y"))
epy <- do.call(rbind, lapply(split(ep, ep$yr), function(g) data.frame(
  yr = g$yr[1], ep_all = sum(g$w), ep_noq = sum(g$w[g$noq]))))
epy$share <- 100 * epy$ep_noq / epy$ep_all
stopifnot(all(abs(round(epy$ep_all) - A$surg_vol_year$wt_episodes[match(epy$yr, A$surg_vol_year$yr)]) <= 1))   # the raw rows give the episodes of the bundle
pos <- mh[mh$surg & !is.na(mh$FKL48) & mh$FKL48 > 0, ]      # spending by the year of the claim, as the cost table counts it
pos$noq <- rank_of[mh$surg & !is.na(mh$FKL48) & mh$FKL48 > 0] == 9
cst <- do.call(rbind, lapply(split(pos, pos$yr), function(g) data.frame(
  yr = g$yr[1], cost_all = sum(g$FKL48 * g$w) / 1e9, cost_noq = sum(g$FKL48[g$noq] * g$w[g$noq]) / 1e9)))
cst$share_cost <- 100 * cst$cost_noq / cst$cost_all
CK$noq_year <- merge(epy, cst, by = "yr")
stopifnot(all(abs(CK$noq_year$cost_all - A$surg_cost_year$surg_bil[match(CK$noq_year$yr, A$surg_cost_year$yr)]) <= 0.2))   # same verified amount as the cost table

# patients: with a correction package, with and without a code from Q00 to Q99
CK$pt_noq <- list(
  n_surg = sum(pt$any_surg), n_surg_noq = sum(pt$any_surg & pt$primary_rank == 9),
  w_surg = sum(pt$w[pt$any_surg]), w_surg_noq = sum(pt$w[pt$any_surg & pt$primary_rank == 9]),
  n_noq = sum(pt$primary_rank == 9), w_noq = sum(pt$w[pt$primary_rank == 9]),
  n_noq_cardiac = sum(pt$any_surg & pt$primary_rank == 9 & pt$any_chd_proc),
  n_noq_cleft = sum(pt$any_surg & pt$primary_rank == 9 & pt$any_cleft_proc))

# raw patients with a correction by province (the lowest provinces of the correction rate rest on few patients)
CK$surg_by_prov <- table(pt$prov[pt$any_surg])

# ---- claimed (FKL47, edition 2) and verified (FKL48, edition 3) amount of the hospital claims by year ------------------------------------------------
cv <- merge(A$ed2_cost$cost_year[, c("yr", "total_bil_idr")], A$cost_year[, c("yr", "total_bil_idr")], by = "yr", suffixes = c("_claimed", "_verified"))
cv$diff <- cv$total_bil_idr_verified - cv$total_bil_idr_claimed
CK$claimed_verified <- cv

# ---- arithmetic checks: each must hold, or the render stops -----------------------------------------------------------------------------------------
chk <- c(
  "The patients seen at hospital only, at primary care only and at both levels add up to the cohort" = sum(A$coverage$raw) == nrow(pt),
  "The diagnostic groups add up to the cohort" = sum(A$strata_patient$raw) == nrow(pt),
  "The rows of the table of the number of other diseases add up to the patients with a hospital claim" = sum(A$comorbid_count$n_pts) == A$n_hosp_pts,
  "The hospital claims that pass the case rule are the claims of the bundle by year and level" = nrow(mh) == sum(A$util_year$raw_visits[A$util_year$lvl != "fktp"]),
  "The inpatient episodes of the case fatality equal the inpatient claims of the cost table" = A$cfr_inp$n_inp == sum(A$cost_setting$n_claims[grepl("inpatient", A$cost_setting$kategori, ignore.case = TRUE)]),
  "The cost code on the claimed amount returns the cost tables of the first engine" = all(A$cost_parity),
  "The weighted patients of the groups equal the weighted patients of Table 1" = abs(sum(A$strata_patient$weighted) - A$table1_n$wt[A$table1_n$kolom == "Overall"]) < 1,
  "The correction patients by segment add up to the correction patients of the patient table" = abs(sum(A$ses_gradient_surg$surg_wt) - sum(pt$w[pt$any_surg])) < 1)
stopifnot(all(chk))
CK$checks <- chk
