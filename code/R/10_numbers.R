# Step 10. The register of numbers: every number quoted in the text of the paper is registered here once, computed from the list A, the patient table pt and
# the checks CK, or taken from a source outside the data with the source on the same line. The text reads the numbers as N$key$text; a key that is not
# registered stops the render, and a comparison stated in the text is checked here. Reads the objects of R/05 to R/09; writes nothing (R/07 writes
# outputs/_numbers.csv at the end of the render).

# ---- helpers ---------------------------------------------------------------------------------------------------------------------------------
yr_of <- function(df, y, col) df[[col]][df$yr == y]
grp_pct <- function(pat) { s <- A$strata_patient; s$pct_w[grepl(pat, s$grp, fixed = TRUE)] }
t1v <- function(ch, lv, col = "Overall") { d <- A$table1; d[[col]][d$char == ch & d$level == lv] }
need <- function(cond, msg) if (!isTRUE(cond)) stop("comparison stated in the text does not hold: ", msg, call. = FALSE)

# ---- figures from outside the data, each with its source ------------------------------------------------------------------------------------
num("who_neo", 240000, f(240000, 0))        # WHO fact sheet, Birth defects, 27 February 2023: newborn deaths within 28 days a year
num("who_u5", 170000, f(170000, 0))         # WHO fact sheet: further deaths of children aged 1 month to 5 years a year
num("chd_prev", 9.410, f(9.410, 1))         # Liu 2019: birth prevalence of congenital heart defects 2010-2017, per 1,000 live births
num("cleft_prev", 1.7, f(1.7, 1))           # Mossey 2009: clefts of the lip and palate, per 1,000 live births
num("rahmat_chd", 50000, f(50000, 0))       # Rahmat 2025: newborns with congenital heart disease in Indonesia a year
num("wil_age", 28, f(28, 0))                # Wilamarta 2011: mean age of adult congenital cardiac surgery patients, years
num("dinarti_n", 1012, f(1012, 0))          # Dinarti 2020: patients of the adult congenital heart disease registry
num("dinarti_ph", 77.1, pct(77.1))          # Dinarti 2020: patients with signs of pulmonary hypertension on echocardiography
num("kwon_ratio", 105.6, f(105.6, 1))       # Kwon 2026: claims-based registration ratio of five aneuploidies per 100,000 live births
num("kwon_chd_lo", 60.7, pct(60.7))         # Kwon 2026: lowest share with congenital heart disease among Down, Edwards and Patau syndromes
num("kwon_chd_hi", 70.3, pct(70.3))         # Kwon 2026: highest share
num("djsn24", denom$jkn[denom$yr == 2024] / 1e6, f(denom$jkn[denom$yr == 2024] / 1e6, 1))   # members of JKN in 2024, million (national social security council)
num("n_fig", 21, "21")                      # figures of edition 3 (count of the chart chunks of the archived source)
num("n_tab", 29, "29")                      # tables of edition 3 (count of the table captions of the archived source)
num("n_corr", 13, "13")                     # rows of the table of corrections of Appendix A.1 (checked in the chunk of the table)
num("n_refs", length(grep("^@", readLines("references.bib"))), as.character(length(grep("^@", readLines("references.bib")))))   # sources of references.bib
num("n_exh", nrow(utils::read.csv("data/exhibit_map.csv")), as.character(nrow(utils::read.csv("data/exhibit_map.csv"))))   # entries of the exhibit map

# ---- cohort and data ------------------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
num("n_members", cf$member_cohort, f(cf$member_cohort, 0)); num("n_any_fkrtl", cf$any_fkrtl_claim, f(cf$any_fkrtl_claim, 0))
num("n_q_hosp", cf$cong_dx_pts, f(cf$cong_dx_pts, 0)); num("n_fktp_pts", cf$fktp_cong_pts, f(cf$fktp_cong_pts, 0))
num("n_surg_pts", cf$surg_pts, f(cf$surg_pts, 0)); num("n_pat", cf$analytic_cohort, f(cf$analytic_cohort, 0))
num("wt_pat", sum(A$strata_patient$weighted), f(sum(A$strata_patient$weighted), 0))
num("n_hosp_pts", A$n_hosp_pts, f(A$n_hosp_pts, 0)); num("n_no_hosp", A$n_no_hosp_pts, f(A$n_no_hosp_pts, 0))
num("n_both", A$coverage$raw[A$coverage$grpc == "FKTP + FKRTL"], f(A$coverage$raw[A$coverage$grpc == "FKTP + FKRTL"], 0))
num("n_rows", nrow(mh), f(nrow(mh), 0))
w_mem <- A$table1_n$wt[A$table1_n$kolom == "GeneralPop"] / 1e6
num("w_members", w_mem, f(w_mem, 1)); num("mem_excess", 100 * (w_mem / N$djsn24$value - 1), pct(100 * (w_mem / N$djsn24$value - 1)))
num("n_age_na", sum(is.na(pt$age)), f(sum(is.na(pt$age)), 0)); num("age_na_pct", 100 * mean(is.na(pt$age)), pct(100 * mean(is.na(pt$age))))
unk <- sum(A$geo_prov$pct[A$geo_prov$prov_name %in% c("Unknown", "Tidak diketahui")])   # the rows of an unknown province (a missing code and the code 99)
num("prov_unk_pct", unk, pct(unk))
num("cc3_old", A$ed2_comorbid_count$n_pts[A$ed2_comorbid_count$n_komorbid == "3+"], f(A$ed2_comorbid_count$n_pts[A$ed2_comorbid_count$n_komorbid == "3+"], 0))
num("cc3_new", A$comorbid_count$n_pts[A$comorbid_count$n_komorbid == "3+"], f(A$comorbid_count$n_pts[A$comorbid_count$n_komorbid == "3+"], 0))
# the patients without a code from Q00 to Q99 (they enter the cohort through a correction package alone)
pn <- CK$pt_noq
num("noq_pts", pn$n_noq, f(pn$n_noq, 0)); num("noq_surg_n", pn$n_surg_noq, f(pn$n_surg_noq, 0)); num("n_surg", pn$n_surg, f(pn$n_surg, 0))
num("noq_surg_share", 100 * pn$n_surg_noq / pn$n_surg, pct(100 * pn$n_surg_noq / pn$n_surg))
num("noq_surg_share_w", 100 * pn$w_surg_noq / pn$w_surg, pct(100 * pn$w_surg_noq / pn$w_surg))
num("noq_surg_cardiac", pn$n_noq_cardiac, f(pn$n_noq_cardiac, 0)); num("noq_surg_cleft", pn$n_noq_cleft, f(pn$n_noq_cleft, 0))
num("noq_pct_cohort", 100 * pn$n_noq / nrow(pt), pct(100 * pn$n_noq / nrow(pt))); num("noq_pct_w", 100 * pn$w_noq / sum(pt$w), pct(100 * pn$w_noq / sum(pt$w)))
nq <- CK$noq_year
num("noq_ep24", nq$share[nq$yr == 2024], pct(nq$share[nq$yr == 2024]))
num("noq_ep_lo", min(nq$share), pct(min(nq$share))); num("noq_ep_hi", max(nq$share), pct(max(nq$share)))
num("noq_cost_lo", min(nq$share_cost), pct(min(nq$share_cost))); num("noq_cost_hi", max(nq$share_cost), pct(max(nq$share_cost)))

# ---- RQ1: patients served ---------------------------------------------------------------------------------------------------------------------
pv <- A$prev_year_total
for (y in c(15, 17, 20, 22, 23, 24)) num(paste0("y", y), yr_of(pv, 2000 + y, "wt_pts"), f(yr_of(pv, 2000 + y, "wt_pts"), 0))
num("raw15", yr_of(pv, 2015, "raw_pts"), f(yr_of(pv, 2015, "raw_pts"), 0)); num("raw24", yr_of(pv, 2024, "raw_pts"), f(yr_of(pv, 2024, "raw_pts"), 0))
rt <- pv$wt_pts / denom$jkn[match(pv$yr, denom$yr)] * 1e5
for (y in c(15, 20, 21, 24)) num(paste0("rate", y), rt[pv$yr == 2000 + y], f(rt[pv$yr == 2000 + y], 1))
num("rate_lo", min(rt[pv$yr >= 2022]), f(min(rt[pv$yr >= 2022]), 1)); num("rate_hi", max(rt[pv$yr >= 2022]), f(max(rt[pv$yr >= 2022]), 1))
num("mem15", denom$jkn[1] / 1e6, f(denom$jkn[1] / 1e6, 1)); num("mem24", denom$jkn[10] / 1e6, f(denom$jkn[10] / 1e6, 1))
num("fold", N$y24$value / N$y15$value, f(N$y24$value / N$y15$value, 2)); num("memfold", denom$jkn[10] / denom$jkn[1], f(denom$jkn[10] / denom$jkn[1], 2))
num("ratefold", 100 * N$rate24$value / N$rate15$value, pct(100 * N$rate24$value / N$rate15$value, 0))
need(N$fold$value < N$memfold$value && N$rate24$value < N$rate15$value, "the rate falls because membership grew faster than the patients")
sb <- A$stable_prev
num("stable_n", A$stable_n, f(A$stable_n, 0)); num("stab15", yr_of(sb, 2015, "wt_pts"), f(yr_of(sb, 2015, "wt_pts"), 0)); num("stab24", yr_of(sb, 2024, "wt_pts"), f(yr_of(sb, 2024, "wt_pts"), 0))
num("stab_rise", 100 * (N$stab24$value / N$stab15$value - 1), pct(100 * (N$stab24$value / N$stab15$value - 1), 0))
num("all_rise", 100 * (N$fold$value - 1), pct(100 * (N$fold$value - 1), 0))
num("stab_rate15", N$stab15$value / denom$jkn[1] * 1e5, f(N$stab15$value / denom$jkn[1] * 1e5, 1)); num("stab_rate24", N$stab24$value / denom$jkn[10] * 1e5, f(N$stab24$value / denom$jkn[10] * 1e5, 1))

# ---- RQ2: who the patients are ------------------------------------------------------------------------------------------------------------------
num("grp_other", grp_pct("Other"), pct(grp_pct("Other"))); num("grp_chd", grp_pct("Congenital Heart"), pct(grp_pct("Congenital Heart")))
num("grp_dig", grp_pct("Digestive"), pct(grp_pct("Digestive"))); num("grp_ntd", grp_pct("Neural"), pct(grp_pct("Neural")))
num("grp_chrom", grp_pct("Chromosomal"), pct(grp_pct("Chromosomal"))); num("grp_cleft", grp_pct("Cleft"), pct(grp_pct("Cleft")))
u15 <- function(col) sum(vapply(c("<1", "1-4", "5-14"), function(l) t1v("Age Group", l, col), 0))
num("u15_pat", u15("Overall"), pct(u15("Overall"))); num("u15_mem", u15("GeneralPop"), pct(u15("GeneralPop")))
num("u1_pat", t1v("Age Group", "<1"), pct(t1v("Age Group", "<1"))); num("u1_mem", t1v("Age Group", "<1", "GeneralPop"), pct(t1v("Age Group", "<1", "GeneralPop")))
pbi <- function(col) t1v("Membership Segment", "PBI APBN", col) + t1v("Membership Segment", "PBI APBD", col)
num("pbi_pat", pbi("Overall"), pct(pbi("Overall"))); num("pbi_mem", pbi("GeneralPop"), pct(pbi("GeneralPop")))
num("pbpu_pat", t1v("Membership Segment", "PBPU (Self-paying)"), pct(t1v("Membership Segment", "PBPU (Self-paying)")))
num("pbpu_mem", t1v("Membership Segment", "PBPU (Self-paying)", "GeneralPop"), pct(t1v("Membership Segment", "PBPU (Self-paying)", "GeneralPop")))
num("java_pat", t1v("Island", "Java"), pct(t1v("Island", "Java"))); num("java_mem", t1v("Island", "Java", "GeneralPop"), pct(t1v("Island", "Java", "GeneralPop")))
need(N$u15_pat$value > N$u15_mem$value && N$pbi_pat$value < N$pbi_mem$value, "patients younger and less often subsidised than members")
tn <- A$table1_n
num("t1_fktp", tn$wt[tn$kolom == "FKTP"], f(tn$wt[tn$kolom == "FKTP"], 0)); num("t1_fkrtl", tn$wt[tn$kolom == "FKRTL"], f(tn$wt[tn$kolom == "FKRTL"], 0))
num("t1_all", tn$wt[tn$kolom == "Overall"], f(tn$wt[tn$kolom == "Overall"], 0)); num("t1_gen", tn$wt[tn$kolom == "GeneralPop"], f(tn$wt[tn$kolom == "GeneralPop"], 0))
sx <- table(pt$sex_lab)
num("n_male", sx[["Male"]], f(sx[["Male"]], 0)); num("n_female", sx[["Female"]], f(sx[["Female"]], 0))
pa <- 100 * sum(pt$w[pt$paed & !is.na(pt$age)]) / sum(pt$w[!is.na(pt$age)])
num("paed_pct", pa, pct(pa))
ns <- A$neonatal_share
num("neonatal", ns$pct_neonatal, pct(ns$pct_neonatal)); num("neo_inf", ns$pct_neonatal_infant, pct(ns$pct_neonatal_infant)); num("late", ns$pct_late, pct(ns$pct_late))
num("med_age", A$age_presentation_median$median_years, f(A$age_presentation_median$median_years, 1))
ag <- A$age_presentation_grp
agp <- function(g, b) ag$pct[grepl(g, ag$grp, fixed = TRUE) & ag$pres_band %in% b]
num("cleft_neo", sum(agp("Cleft", c("Neonatal (0-27 d)", "Infant (28 d-<1 y)"))), pct(sum(agp("Cleft", c("Neonatal (0-27 d)", "Infant (28 d-<1 y)")))))
num("chd_neo", sum(agp("Congenital Heart", c("Neonatal (0-27 d)", "Infant (28 d-<1 y)"))), pct(sum(agp("Congenital Heart", c("Neonatal (0-27 d)", "Infant (28 d-<1 y)")))))
need(N$cleft_neo$value > N$chd_neo$value && agp("Congenital Heart", "Adolescent/Adult 16+ y") > agp("Cleft", "Adolescent/Adult 16+ y"), "cleft group earlier, heart group later")

# ---- RQ3: geography -----------------------------------------------------------------------------------------------------------------------------
gi <- A$geo_island
isl <- function(n) gi$pct[gi$island == n]
num("isl_java", isl("Java"), pct(isl("Java"))); num("isl_sum", isl("Sumatra"), pct(isl("Sumatra"))); num("isl_two", isl("Java") + isl("Sumatra"), pct(isl("Java") + isl("Sumatra")))
gpk <- A$geo_prov[!A$geo_prov$prov_name %in% c("Unknown", "Tidak diketahui"), ]
for (i in 1:4) num(paste0("prov", i), gpk$pct[i], pct(gpk$pct[i]))
need(identical(gpk$prov_name[1:4], c("Jawa Barat", "Jawa Tengah", "Jawa Timur", "DKI Jakarta")), "the four provinces with the most patients named in the text")
mf <- A$mf_geo
num("mf_tot", mf$tot, f(mf$tot, 0)); num("mf_prov", mf$same_prov, pct(mf$same_prov)); num("mf_kab", mf$same_kab, pct(mf$same_kab))
num("mf_jkt", A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31], pct(A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31]))
srp <- A$served_rate_prov[!A$served_rate_prov$prov_name %in% c("Unknown", "Tidak diketahui") & !A$served_rate_prov$suppressed, ]
srp <- srp[order(-srp$rate_per100k), ]
rp <- function(n) srp$rate_per100k[srp$prov_name == n]
num("srp_top1", rp("DKI Jakarta"), f(rp("DKI Jakarta"), 0)); num("srp_top2", rp("Aceh"), f(rp("Aceh"), 0))
num("srp_low", rp("Kalimantan Barat"), f(rp("Kalimantan Barat"), 0)); num("srp_low2", rp("Papua"), f(rp("Papua"), 0))
num("srp_low3", rp("Maluku"), f(rp("Maluku"), 0)); num("srp_low4", rp("Kalimantan Tengah"), f(rp("Kalimantan Tengah"), 0))
need(identical(srp$prov_name[1:2], c("DKI Jakarta", "Aceh")) && setequal(tail(srp$prov_name, 4), c("Kalimantan Tengah", "Maluku", "Papua", "Kalimantan Barat")),
     "the provinces with the highest and lowest cumulative rate named in the text")

# ---- RQ4: correction -----------------------------------------------------------------------------------------------------------------------------
sv <- A$surg_vol_year
for (y in c(17, 24)) num(paste0("corr", y), yr_of(sv, 2000 + y, "wt_episodes"), f(yr_of(sv, 2000 + y, "wt_episodes"), 0))
for (y in c(17, 20, 23, 24)) num(paste0("corr_rate", y), permil(yr_of(sv, 2000 + y, "wt_episodes"), 2000 + y), f(permil(yr_of(sv, 2000 + y, "wt_episodes"), 2000 + y), 0))
ptp <- A$proc_type_year
cl24 <- ptp$wt_episodes[ptp$yr == 2024 & ptp$proc_type == "Cleft lip/palate repair"]
num("chd_ep24", 100 * (1 - cl24 / N$corr24$value), pct(100 * (1 - cl24 / N$corr24$value)))
num("cleft_ep24", 100 * cl24 / N$corr24$value, pct(100 * cl24 / N$corr24$value))
num("cleft_ep18", ptp$wt_episodes[ptp$yr == 2018 & ptp$proc_type == "Cleft lip/palate repair"], f(ptp$wt_episodes[ptp$yr == 2018 & ptp$proc_type == "Cleft lip/palate repair"], 0))
num("cleft_ep24_n", cl24, f(cl24, 0))
cc <- A$corr_coverage
num("chd_n", cc$n_pts[1], f(cc$n_pts[1], 0)); num("cleft_n", cc$n_pts[2], f(cc$n_pts[2], 0))
num("cov_chd", cc$pct_operated[1], pct(cc$pct_operated[1])); num("cov_cleft", cc$pct_operated[2], pct(cc$pct_operated[2]))
ds <- A$dx_to_surgery
num("dx_op", ds$pct_operated, paste0(f(ds$n_operated, 0), " of ", f(ds$n_cataract, 0), " (", pct(ds$pct_operated), ")")); num("dx_days", ds$median_days_dx_to_surg, f(ds$median_days_dx_to_surg, 0))
se <- A$second_eye_summary
num("staged_pct", se$pct_bilateral, pct(se$pct_bilateral)); num("staged_n", se$n_bilateral, f(se$n_bilateral, 0))
dc <- A$daycase_year[A$daycase_year$raw_surg_claims > 0, ]
num("day_lo", min(dc$pct_daycase), pct(min(dc$pct_daycase))); num("day_hi", max(dc$pct_daycase), pct(max(dc$pct_daycase))); num("day24", yr_of(dc, 2024, "pct_daycase"), pct(yr_of(dc, 2024, "pct_daycase")))

# ---- RQ5: where the care is delivered ---------------------------------------------------------------------------------------------------------
cv <- A$coverage
num("cov_fkrtl_only", cv$pct[cv$grpc == "FKRTL only"], pct(cv$pct[cv$grpc == "FKRTL only"])); num("cov_fktp_only", cv$pct[cv$grpc == "FKTP only"], pct(cv$pct[cv$grpc == "FKTP only"]))
num("cov_both", cv$pct[cv$grpc == "FKTP + FKRTL"], pct(cv$pct[cv$grpc == "FKTP + FKRTL"]))
num("cov_hosp_any", cv$pct[cv$grpc == "FKRTL only"] + cv$pct[cv$grpc == "FKTP + FKRTL"], pct(cv$pct[cv$grpc == "FKRTL only"] + cv$pct[cv$grpc == "FKTP + FKRTL"]))
fd <- A$fktp_dx[!is.na(A$fktp_dx$grp), ]
fsh <- function(p) 100 * fd$wt[grepl(p, fd$grp, fixed = TRUE)] / sum(fd$wt)
num("fktp_other", fsh("Other"), pct(fsh("Other"))); num("fktp_chd", fsh("Congenital Heart"), pct(fsh("Congenital Heart")))
ss <- A$setting_split; os <- 100 * ss$wt[grepl("Outpatient", ss$setting)] / sum(ss$wt)
num("set_out", os, pct(os)); num("set_inp", 100 - os, pct(100 - os))
ow <- A$ownership; pu <- 100 * ow$wt[ow$owner == "Public"] / sum(ow$wt)
num("own_pub", pu, pct(pu)); num("own_priv", 100 - pu, pct(100 - pu))
rr <- A$referral_rate_year
for (y in c(18, 19, 24)) num(paste0("ref", y), yr_of(setNames(rr, c("yr", "p")), 2000 + y, "p"), pct(yr_of(setNames(rr, c("yr", "p")), 2000 + y, "p")))
rf <- A$referrer_type
rfp <- function(n) rf$pct[rf$perujuk == n]
num("refr_hosp", rfp("Hospital"), pct(rfp("Hospital"))); num("refr_clinic", rfp("Primary Clinic"), pct(rfp("Primary Clinic")))
num("refr_pusk", rfp("Puskesmas"), pct(rfp("Puskesmas"))); num("refr_gp", rfp("General Practitioner"), pct(rfp("General Practitioner")))
rg <- A$referral_geo
num("refgeo_same", 100 * rg$same_kab / rg$tot, pct(100 * rg$same_kab / rg$tot)); num("refgeo_cross", 100 * rg$cross_kab / rg$tot, pct(100 * rg$cross_kab / rg$tot))
num("refgeo_prov", 100 * rg$cross_prov / rg$tot, pct(100 * rg$cross_prov / rg$tot))
num("refgeo_cross_any", 100 * (rg$cross_kab + rg$cross_prov) / rg$tot, pct(100 * (rg$cross_kab + rg$cross_prov) / rg$tot))

# ---- RQ6: stay, deaths, continuity, other diseases ----------------------------------------------------------------------------------------------
sl <- A$surg_los
num("los_mean", sl$mean_los, f(sl$mean_los, 1)); num("los_med", sl$median_los, f(sl$median_los, 0)); num("los_p90", sl$p90_los, f(sl$p90_los, 0))
lc <- A$los_class
num("los_a", lc$mean_los[lc$kelas_rs == "Hospital Class A"], f(lc$mean_los[lc$kelas_rs == "Hospital Class A"], 1))
num("los_d", lc$mean_los[lc$kelas_rs == "Hospital Class D"], f(lc$mean_los[lc$kelas_rs == "Hospital Class D"], 1))
num("cfr_all", A$cfr_inp$cfr_pct, paste0(sprintf("%.2f", A$cfr_inp$cfr_pct), "%")); num("cfr_paed", A$cfr_paed$cfr_pct, paste0(sprintf("%.2f", A$cfr_paed$cfr_pct), "%"))
cs <- A$cfr_subgroup[A$cfr_subgroup$grank <= 6, ]
cfr_of <- function(p) cs$cfr_pct[grepl(p, cs$grp, fixed = TRUE)]
for (k in list(c("cfr_chrom", "Chromosomal"), c("cfr_ntd", "Neural"), c("cfr_chd", "Congenital Heart"), c("cfr_dig", "Digestive"), c("cfr_cleft", "Cleft")))
  num(k[1], cfr_of(k[2]), paste0(sprintf("%.2f", cfr_of(k[2])), "%"))
need(N$cfr_chrom$value == max(cs$cfr_pct) && N$cfr_cleft$value == min(cs$cfr_pct), "the case fatality is highest in the chromosomal group and lowest in the cleft group")
mo <- A$mort_overall
num("deaths_pstv18", mo$deaths_pstv18, f(mo$deaths_pstv18, 0)); num("deaths_crude", mo$crude_pct, pct(mo$crude_pct, 2))
num("gap_med", A$visit_gap$median_gap, f(A$visit_gap$median_gap, 0)); num("gap_365", A$visit_gap$pct_gap_gt365, pct(A$visit_gap$pct_gap_gt365))
cm <- A$comorbid
cmp <- function(p) cm$pct[grepl(p, cm$komorbid, fixed = TRUE)]
for (k in list(c("hf", "Heart Failure"), c("pneum", "Pneumonia"), c("anaemia", "Anaemia"), c("malnut", "Malnutrition"), c("premie", "Prematurity"),
               c("epil", "Epilepsy"), c("sepsis", "Sepsis"), c("multi", "Multiple"))) num(k[1], cmp(k[2]), pct(cmp(k[2])))
ccn <- A$comorbid_count
for (k in c("0", "1", "2")) num(paste0("cc", k), ccn$pct[ccn$n_komorbid == k], pct(ccn$pct[ccn$n_komorbid == k]))
num("cc2plus", 100 * (ccn$n_pts[ccn$n_komorbid == "2"] + ccn$n_pts[ccn$n_komorbid == "3+"]) / A$n_hosp_pts,
    pct(100 * (ccn$n_pts[ccn$n_komorbid == "2"] + ccn$n_pts[ccn$n_komorbid == "3+"]) / A$n_hosp_pts))

# ---- RQ7: spending ---------------------------------------------------------------------------------------------------------------------------------
sc <- A$surg_cost_year
num("cost24", yr_of(sc, 2024, "all_eye_bil"), f(yr_of(sc, 2024, "all_eye_bil"), 1)); num("corr_cost24", yr_of(sc, 2024, "surg_bil"), f(yr_of(sc, 2024, "surg_bil"), 1))
num("cost_all", A$cost_total_bil, f(A$cost_total_bil, 1)); num("corr_cost_all", A$surg_cost_total_bil, f(A$surg_cost_total_bil, 1))
num("corr_cost_share", 100 * A$surg_cost_total_bil / A$cost_total_bil, pct(100 * A$surg_cost_total_bil / A$cost_total_bil))
num("cost_fold", yr_of(sc, 2024, "all_eye_bil") / yr_of(sc, 2015, "all_eye_bil"), f(yr_of(sc, 2024, "all_eye_bil") / yr_of(sc, 2015, "all_eye_bil"), 1))
num("cost_claimed", A$ed2_cost$cost_total_bil, f(A$ed2_cost$cost_total_bil, 1))
num("cost_diff_pct", 100 * (A$ed2_cost$cost_total_bil - A$cost_total_bil) / A$cost_total_bil, pct(100 * (A$ed2_cost$cost_total_bil - A$cost_total_bil) / A$cost_total_bil, 3))
pe <- A$surg_cost_per_ep
num("ep_mean24", yr_of(pe, 2024, "mean_cost_per_ep") / 1e6, f(yr_of(pe, 2024, "mean_cost_per_ep") / 1e6, 1))
num("ep_med24", yr_of(pe, 2024, "median_cost_per_ep") / 1e6, f(yr_of(pe, 2024, "median_cost_per_ep") / 1e6, 1))
num("ep_ratio", N$ep_mean24$value / N$ep_med24$value, f(N$ep_mean24$value / N$ep_med24$value, 1))
cs2 <- A$cost_setting; sh <- 100 * cs2$total_bil_idr / sum(cs2$total_bil_idr)
shk <- function(p) sh[grepl(p, cs2$kategori, fixed = TRUE)]
num("cat_inp", shk("Anomaly inpatient"), pct(shk("Anomaly inpatient"))); num("cat_corr_inp", shk("Surgical correction (inpatient)"), pct(shk("Surgical correction (inpatient)")))
num("cat_out", shk("Anomaly outpatient"), pct(shk("Anomaly outpatient"))); num("cat_day", shk("day-case"), pct(shk("day-case")))
num("adm_share", N$cat_inp$value + N$cat_corr_inp$value, pct(N$cat_inp$value + N$cat_corr_inp$value))
pr <- A$pareto
for (k in c(1, 5, 10, 20)) num(paste0("par", k), pr$spend_share[pr$top_pct == k], pct(pr$spend_share[pr$top_pct == k]))
num("cbg1", A$cbg_top$total_bil_idr[1], f(A$cbg_top$total_bil_idr[1], 1))
need(N$adm_share$value > 50 && N$par10$value > 50, "admissions carry most of the amount and the top tenth carries most of the amount")

# ---- RQ8: equity -----------------------------------------------------------------------------------------------------------------------------------
ri <- A$repr_index
rpr <- function(l) ri$repr[ri$char == "Membership Segment" & ri$level == l]
num("repr_pbpu", rpr("PBPU (Self-paying)"), f(rpr("PBPU (Self-paying)"), 2)); num("repr_ppu", rpr("PPU"), f(rpr("PPU"), 2))
num("repr_apbn", rpr("PBI APBN"), f(rpr("PBI APBN"), 2)); num("repr_apbd", rpr("PBI APBD"), f(rpr("PBI APBD"), 2))
sg <- A$ses_gradient; sgv <- function(s) sg$rate_per1000[sg$segmen == s]
num("seg_pbpu", sgv("PBPU (Self-paying)"), f(sgv("PBPU (Self-paying)"), 2)); num("seg_ppu", sgv("PPU"), f(sgv("PPU"), 2)); num("seg_nonw", sgv("Non-worker"), f(sgv("Non-worker"), 2))
num("seg_apbd", sgv("PBI APBD"), f(sgv("PBI APBD"), 2)); num("seg_apbn", sgv("PBI APBN"), f(sgv("PBI APBN"), 2))
sgs <- A$ses_gradient_surg; sgsv <- function(s) sgs$rate_per100k[sgs$segmen == s]
num("cseg_nonw", sgsv("Non-worker"), f(sgsv("Non-worker"), 1)); num("cseg_pbpu", sgsv("PBPU (Self-paying)"), f(sgsv("PBPU (Self-paying)"), 1))
num("cseg_ppu", sgsv("PPU"), f(sgsv("PPU"), 1)); num("cseg_apbd", sgsv("PBI APBD"), f(sgsv("PBI APBD"), 1)); num("cseg_apbn", sgsv("PBI APBN"), f(sgsv("PBI APBN"), 1))
source("R/arc_equity.R")
seg_map_id <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
sgs2 <- A$ses_gradient_surg |> dplyr::mutate(seg_canon = seg_map_id[as.character(seg)], rate_prop = surg_wt / genpop_wt)
ci_ <- arc_ci(sgs2$seg_canon, sgs2$genpop_wt, sgs2$rate_prop, index = "kakwani"); icl_ <- arc_icl(sgs2$seg_canon, sgs2$genpop_wt, sgs2$rate_per100k)
num("ci", ci_$CI, sprintf("%+.3f", ci_$CI)); num("icl_agg", icl_$icl_aggregate, f(icl_$icl_aggregate, 2)); num("icl_pbpu", icl_$icl_pbpu, f(icl_$icl_pbpu, 2))
num("icl_pbi", icl_$r_pbi, f(icl_$r_pbi, 0)); num("icl_nonpbi", icl_$r_nonpbi, f(icl_$r_nonpbi, 0))
need(N$ci$value > 0 && N$icl_agg$value > 1, "the correction rate is concentrated in the segments that are not subsidised")
sdp <- A$surg_rate_prov[!A$surg_rate_prov$prov_name %in% c("Unknown", "Tidak diketahui") & A$surg_rate_prov$surg_wt > 0, ]
dr <- function(n) sdp$rate_per100k[sdp$prov_name == n]
num("des_top1", dr("DKI Jakarta"), f(dr("DKI Jakarta"), 0)); num("des_top2", dr("Kalimantan Timur"), f(dr("Kalimantan Timur"), 0)); num("des_top3", dr("Bali"), f(dr("Bali"), 0))
num("des_low1", dr("Maluku Utara"), f(dr("Maluku Utara"), 0)); num("des_low2", dr("Papua"), f(dr("Papua"), 0)); num("des_low3", dr("Nusa Tenggara Timur"), f(dr("Nusa Tenggara Timur"), 0))
num("gap_ratio", round(sdp$rate_per100k[1] / pmax(tail(sdp$rate_per100k, 1), 1), 1), f(round(sdp$rate_per100k[1] / pmax(tail(sdp$rate_per100k, 1), 1), 1), 1))
need(identical(sdp$prov_name[1:3], c("DKI Jakarta", "Kalimantan Timur", "Bali")) && identical(tail(sdp$prov_name, 1), "Maluku Utara"), "the provinces with the highest and lowest correction rate named in the text")
low5 <- as.character(tail(sdp$prov, 5)); nlow <- as.integer(CK$surg_by_prov[low5])
num("des_n_lo", min(nlow), f(min(nlow), 0)); num("des_n_hi", max(nlow), f(max(nlow), 0))

# ---- discussion: ratios ------------------------------------------------------------------------------------------------------------------------------
num("chd_cleft_ratio", cc$n_pts[1] / cc$n_pts[2], f(cc$n_pts[1] / cc$n_pts[2], 1))
num("birth_ratio", N$chd_prev$value / N$cleft_prev$value, f(N$chd_prev$value / N$cleft_prev$value, 1))
