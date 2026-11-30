## ==========================================================================
## NCD-P-05  Congenital Anomalies in Indonesia's National Health Insurance (JKN)
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = any congenital-malformation dx Q00-Q99
## (any dx field + SDX), 2015-2024. Subgroups: congenital heart (Q20-Q28), cleft
## lip/palate (Q35-Q37), neural-tube/CNS (Q00-Q07), digestive/abdominal wall
## (Q38-Q45/Q79), chromosomal incl Down (Q90-Q99), other Q. Surgical CORRECTION
## identified via INA-CBG string (cardiac/cardiothoracic + cleft repair), 2017+.
## Weighted by PSTV15. Codebook-correct PSTV/FKL. Cloned from the Cataract-Eye
## engine (cataract surgery -> congenital corrective procedure analogue).
## Read references/bpjs_codebook.md for field gotchas (FKL15A NULL 2015-16 -> use
##   FKL16; INA-CBG numeric pre-2017 -> string 2017+; comorbidity=FKL15A+SDX;
##   integer64+bit64; na.rm; save A$pt last).
## ==========================================================================
## NOTE (edition 3, 8 Nov 2026). Three corrections were made to this engine; the frozen bundle
## (congenital_anomalies_jkn_aggregates.rds) was written by the earlier version and is overlaid, not replaced, by
## R/02_corrections.R until this engine is run again:
##  1. COST: the engine summed FKL47 (CLAIMED amount). It now sums FKL48 (VERIFIED amount, the ARC cost standard), in the
##     "cost" column of the mh table, so every cost table (cost_year, surg_cost_year, cost_setting, cbg_top,
##     surg_cost_per_ep, pareto, totals) is on the verified amount.
##  2. COMORBIDITY COUNT (Pillar G): max((FKL15A ~ x OR SDX ~ y)::int) is NULL for a patient whose fields are NULL on every
##     claim, a NULL sum fell into the ELSE branch "3+". Each term is now wrapped in COALESCE(..., false), and the codes are
##     matched on upper(); a missing field is "no diagnosis here".
##  3. SHARES: the comorbidity shares were divided by all patients (nrow(pt)); the diagnosis fields are read only for the
##     patients with a hospital claim, so the denominator is now those patients (table conpid, N_HOSP).
##  Also: the output paths are relative (run from the project folder, open NCD-P-05.Rproj) and the log prints integer64 counts.
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## Run from the project folder (open NCD-P-05.Rproj): the bundle is written to analysis/, the log to analysis/data/.
OUT <- if (dir.exists("analysis")) "analysis" else "."
LOG <- file.path(OUT,"data","engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## Congenital active set = ICD-10 chapter Q00-Q99 (regex ^Q[0-9][0-9]).
## GOTCHA: FKL15A is ENTIRELY NULL in 2015-2016 -> the dx lives in FKL16; the
## COALESCE/scan across FKL15A/17A/16/18/SDX recovers those two years.
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^Q[0-9][0-9]' THEN upper(left(trim(%s),3)) END", col, col)
CONG_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'Q[0-9][0-9]'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
CONG_DX_BOOL  <- "(upper(\"FKL15A\") ~ '^Q[0-9][0-9]' OR upper(\"FKL16\") ~ '^Q[0-9][0-9]' OR upper(\"FKL17A\") ~ '^Q[0-9][0-9]' OR upper(\"FKL18\") ~ '^Q[0-9][0-9]' OR upper(\"SDX\") ~ '(^|[^A-Z])Q[0-9][0-9]')"
## Surgical CORRECTION universe (INA-CBG centric; the operation is coded via CBG,
## not a dx). GOTCHA: INA-CBG is numeric pre-2017, descriptive strings 2017+ ->
## any string-identified procedure is blank 2015-2016 (series starts 2017).
## Two families: (1) CHD cardiac/cardiothoracic surgery/catheterisation,
## (2) cleft lip/palate repair. Together = "surgical correction".
CHD_PROC   <- "upper(\"FKL19A\") ~ 'KARDIOTORASIK|KATETERISASI JANTUNG|BEDAH JANTUNG|OPERASI.*JANTUNG|JANTUNG ANOMALI'"
CLEFT_PROC <- "upper(\"FKL19A\") ~ 'BIBIR SUMBING|LANGIT-LANGIT|LABIOPLASTI|PALATOPLASTI'"
CORR_CBG   <- sprintf("(%s OR %s)", CHD_PROC, CLEFT_PROC)
PROC_TYPE  <- sprintf("CASE WHEN %s THEN 'Bedah jantung/kateterisasi (PJB)' WHEN %s THEN 'Bedah bibir/langit sumbing' ELSE NULL END", CHD_PROC, CLEFT_PROC)
## day-case (FKL10=1) vs inpatient (FKL10=2)
DAYCASE_SQL  <- "(\"FKL10\"=1)"
## procedure complexity tier from CBG string (INA-CBG severity of the package)
SURGTIER <- "CASE
   WHEN upper(\"FKL19A\") ~ 'BERAT|KOMPLEKS' THEN 'Berat (kompleks)'
   WHEN upper(\"FKL19A\") ~ 'SEDANG' THEN 'Sedang'
   WHEN upper(\"FKL19A\") ~ 'RINGAN' THEN 'Ringan/standar'
   ELSE NULL END"
## diagnostic subgroup (clinical rank). CHD first (largest & most severe), then
## cleft, neural-tube/CNS, digestive/abdominal-wall, chromosomal, other Q.
grank <- function(code) sprintf("CASE
   WHEN %1$s ~ '^Q2[0-8]' THEN 1
   WHEN %1$s ~ '^Q3[567]' THEN 2
   WHEN %1$s ~ '^Q0[0-7]' THEN 3
   WHEN %1$s ~ '^Q3[89]' OR %1$s ~ '^Q4[0-5]' OR %1$s='Q79' THEN 4
   WHEN %1$s ~ '^Q9[0-9]' THEN 5
   WHEN %1$s ~ '^Q[0-9][0-9]' THEN 6 ELSE 9 END", code)
RANK_LAB <- c("Jantung Bawaan (Q20-Q28)","Bibir/Langit Sumbing (Q35-Q37)","Cacat Tabung Saraf/SSP (Q00-Q07)",
              "Cerna/Dinding Perut (Q38-Q45,Q79)","Kromosom incl Down (Q90-Q99)","Anomali Bawaan Lain (Q lain)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=6, RANK_LAB[r], "Anomali Bawaan Lain (Q lain)")

## visit typology
VTYPE <- sprintf("CASE
   WHEN %s THEN 'Koreksi bedah (episode operasi)'
   WHEN %s THEN 'Rawat anomali bawaan (diagnosis)'
   ELSE 'Lainnya (kontak peserta)' END", CORR_CBG, CONG_DX_BOOL)
## "strict" congenital encounter (seen FOR a congenital anomaly or a correction) for LOS/quality
CONG_STRICT <- sprintf("(%s OR %s)", CONG_DX_BOOL, CORR_CBG)

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize the congenital /
## correction visit universe into a TEMP table `mh` (restricted to case pids).
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS conpid")
ex(sprintf("CREATE TEMP TABLE conpid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND (%s OR %s)", CONG_DX_BOOL, CORR_CBG))
ex("CREATE INDEX ON conpid(pid)"); ex("ANALYZE conpid")
ncase <- as.numeric(q("SELECT count(*) n FROM conpid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids (fast per-patient pillars)
lg("materialize conrtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS conrtl")
ex("CREATE TEMP TABLE conrtl AS SELECT f.* FROM reguler.fkrtl f JOIN conpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON conrtl((\"PSTV01\"::bigint))"); ex("ANALYZE conrtl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP congenital case rows (FKP15 dx Q00-Q99) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, true cong_strict, false surg,
    false daycase, NULL::text surgtier, NULL::text proc_type
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '^Q[0-9][0-9]'", fktp_tabs), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s cong_strict, %s surg, (%s AND %s) daycase, %s surgtier, %s proc_type
  FROM conrtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  CONG_DX_FKRTL, VTYPE, CONG_STRICT, CORR_CBG, CORR_CBG, DAYCASE_SQL, SURGTIER, PROC_TYPE,
  sprintf("(%s OR %s)", CONG_DX_BOOL, CORR_CBG), fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", as.numeric(nmh$n), " distinct pid:", as.numeric(nmh$p))
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien anomali bawaan = >=1 klaim ICD-10 Q00-Q99 (FKL15A/16/17A/18/SDX), 2015-2024. Subgrup: PJB (Q20-28), sumbing (Q35-37), tabung saraf/SSP (Q00-07), cerna/dinding perut (Q38-45,Q79), kromosom incl Down (Q90-99), lain. FKTP: FKP15 Q00-Q99.",
  surg_def="Koreksi bedah terdeteksi via INA-CBG (FKL19A): bedah/kateterisasi jantung (KARDIOTORASIK/KATETERISASI JANTUNG/JANTUNG ANOMALI) + bedah bibir/langit sumbing (BIBIR SUMBING/LANGIT-LANGIT). BUKAN diagnosis. Rangkaian mulai 2017 (INA-CBG numerik pra-2017).",
  excl_def="Tak ada kode skrining/riwayat yang dikecualikan pada anomali bawaan (Q-codes = kelainan struktural aktif, bukan riwayat).",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) cong_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE surg) surg_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_cong_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "cong_strict AND src='FKRTL' AND code IS NOT NULL"))

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  min(d) first_dt,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE surg) n_surg_claims,
  bool_or(surg) any_surg, bool_or(surg AND daycase) any_daycase,
  bool_or(surg AND lvl='fkrtl_inp') any_inp_surg,
  bool_or(proc_type='Bedah jantung/kateterisasi (PJB)') any_chd_proc,
  bool_or(proc_type='Bedah bibir/langit sumbing') any_cleft_proc,
  sum(cost) total_cost, sum(cost) FILTER (WHERE surg) surg_cost, min(grank) primary_rank,
  bool_or(fkl14=3) any_death_inhosp
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
## bool_or() returns NULL when all rows are NULL -> coalesce flags to FALSE.
pt <- pt |> mutate(across(c(any_surg,any_daycase,any_inp_surg,any_chd_proc,any_cleft_proc,any_death_inhosp), ~coalesce(.x, FALSE)),
  n_surg_claims=coalesce(n_surg_claims,0L))
## age at first presentation (days + years); congenital cohort is paediatric-dominant
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age_days=as.numeric(first_dt - birth),
  age_days=ifelse(age_days< -3 | age_days> 43830, NA, age_days),   # allow tiny neg (record lag), cap ~120y
  age_days=ifelse(age_days<0, 0, age_days),
  age=age_days/365.25,
  age_kat=cut(age,c(-Inf,1,5,15,40,Inf),right=FALSE,labels=c("<1","1-4","5-14","15-39",">=40")),
  pres_band=cut(age_days,c(-Inf,28,365,1826,5844,Inf),right=FALSE,
    labels=c("Neonatal (0-27 hr)","Bayi (28 hr-<1 th)","Anak 1-4 th","Anak 5-15 th","Remaja/Dewasa 16+ th")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  ## correction pathway (analogue to cataract surgery path): operated vs not; setting
  surg_path=case_when(any_daycase & any_inp_surg~"Koreksi (rawat jalan + inap)",
                      any_daycase~"Koreksi rawat jalan (day-case)",
                      any_inp_surg~"Koreksi rawat inap", TRUE~"Tanpa koreksi bedah"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  paed=!is.na(age) & age<18)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## ---- CHD prevalence (largest subgroup): patients with a CHD dx per year -----
A$cat_prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE grank=1 GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM mh m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ===========================================================================
## THEME-SPECIFIC: surgical correction (CHD + cleft), age-at-presentation,
## paediatric in-hospital mortality, neonatal/infant share
## ===========================================================================
lg("Theme: correction / presentation / mortality")
## correction EPISODE = one distinct correction date per patient. Weighted volume.
A$surg_vol_year <- q(sprintf("WITH e AS (SELECT pid, d, max(w) w FROM mh WHERE %s AND d IS NOT NULL GROUP BY pid, d)
  SELECT EXTRACT(YEAR FROM d)::int yr, count(*) raw_episodes, round(sum(w)) wt_episodes,
   count(DISTINCT pid) raw_pts, round(sum(w)) wt_pts
  FROM e GROUP BY 1 ORDER BY 1","surg"))
## correction volume split by procedure family (CHD vs cleft) per year
A$proc_type_year <- q("WITH e AS (SELECT pid, d, proc_type, max(w) w FROM mh WHERE proc_type IS NOT NULL AND d IS NOT NULL GROUP BY pid,d,proc_type)
  SELECT EXTRACT(YEAR FROM d)::int yr, proc_type, count(*) raw_episodes, round(sum(w)) wt_episodes
  FROM e GROUP BY 1,2 ORDER BY 1,2")
## incident correction patients (first correction) per year
A$surg_incidence <- q("WITH fs AS (SELECT pid, max(w) w, min(yr) fy FROM mh WHERE surg GROUP BY pid)
  SELECT fy yr, count(*) raw_new, round(sum(w)) wt_new FROM fs WHERE fy>=2017 GROUP BY fy ORDER BY fy")
## staged / repeat corrections: distribution of #correction episodes per patient
A$second_eye <- q(sprintf("WITH e AS (SELECT pid, d FROM mh WHERE %s AND d IS NOT NULL GROUP BY pid, d),
  c AS (SELECT pid, count(*) n_ep FROM e GROUP BY pid)
  SELECT CASE WHEN n_ep=1 THEN '1 (tunggal)' WHEN n_ep=2 THEN '2 (bertahap)'
    WHEN n_ep=3 THEN '3 episode' ELSE '4+ episode' END n_surgeries, LEAST(n_ep,4) ord,
    count(*) n_patients, round(sum(1)) raw FROM c GROUP BY 1,2 ORDER BY 2","surg"))
A$second_eye <- A$second_eye |> mutate(pct=round(100*n_patients/sum(n_patients),1))
A$second_eye_summary <- q(sprintf("WITH e AS (SELECT pid, max(w) w, count(DISTINCT d) n_ep FROM mh WHERE %s GROUP BY pid)
  SELECT count(*) n_surg_pts, round(sum(w)) wt_surg_pts,
    count(*) FILTER (WHERE n_ep>=2) n_bilateral, round(sum(w) FILTER (WHERE n_ep>=2)) wt_bilateral,
    round(100.0*count(*) FILTER (WHERE n_ep>=2)/count(*),1) pct_bilateral
  FROM e","surg"))
## day-case vs inpatient share for correction, by year (FKL10)
A$daycase_year <- q(sprintf("SELECT yr, count(*) FILTER (WHERE daycase) raw_daycase,
   count(*) FILTER (WHERE %s AND NOT daycase) raw_inpat, count(*) FILTER (WHERE %s) raw_surg_claims,
   round(100.0*count(*) FILTER (WHERE daycase)/NULLIF(count(*) FILTER (WHERE %s),0),1) pct_daycase
   FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr","surg","surg","surg"))
## correction complexity tier mix
A$surg_tier <- q("SELECT surgtier, count(*) raw, round(sum(w)) wt FROM mh WHERE surg AND surgtier IS NOT NULL
   GROUP BY 1 ORDER BY wt DESC") |> mutate(pct=round(100*raw/sum(raw),1))
## LOS for INPATIENT correction
A$surg_los <- q(sprintf("SELECT count(*) n_inp, round(avg(los)::numeric,1) mean_los,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
   percentile_cont(0.9) WITHIN GROUP (ORDER BY los) p90_los
   FROM (SELECT (dis-d) los FROM mh WHERE %s AND lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL
         AND (dis-d) BETWEEN 0 AND 120) z","surg"))
## dx -> first correction time (surgical-coverage & waiting proxy)
A$dx_to_surgery <- q("WITH cx AS (SELECT pid, min(d) cong_first FROM mh WHERE grank IN (1,2,3,4) GROUP BY pid),
   sx AS (SELECT pid, min(d) FILTER (WHERE surg) surg_first FROM mh GROUP BY pid)
   SELECT count(*) n_cataract, count(*) FILTER (WHERE surg_first IS NOT NULL) n_operated,
     round(100.0*count(*) FILTER (WHERE surg_first IS NOT NULL)/count(*),1) pct_operated,
     round(percentile_cont(0.5) WITHIN GROUP (ORDER BY (surg_first-cong_first))
        FILTER (WHERE surg_first IS NOT NULL AND surg_first>=cong_first)) median_days_dx_to_surg
   FROM cx LEFT JOIN sx USING(pid) WHERE cong_first IS NOT NULL")
## surgical-correction RATE among CHD and among cleft patients (coverage proxy)
A$corr_coverage <- data.frame(
  subgroup=c("Jantung Bawaan (Q20-Q28)","Bibir/Langit Sumbing (Q35-Q37)"),
  n_pts=c(sum(pt$primary_rank==1,na.rm=TRUE), sum(pt$primary_rank==2,na.rm=TRUE)),
  n_operated=c(sum(pt$primary_rank==1 & pt$any_chd_proc,na.rm=TRUE),
               sum(pt$primary_rank==2 & pt$any_cleft_proc,na.rm=TRUE)))
A$corr_coverage$pct_operated <- round(100*A$corr_coverage$n_operated/A$corr_coverage$n_pts,1)
## AGE AT FIRST PRESENTATION (early vs late detection) - THEME indicator
A$age_presentation <- pt |> filter(!is.na(pres_band)) |> count(pres_band, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(pres_band)), pres_band, name="raw_pts"), by="pres_band") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
## age at presentation by subgroup (CHD often earlier, cleft early, chromosomal early)
A$age_presentation_grp <- pt |> filter(!is.na(pres_band)) |> count(grp, pres_band, wt=w, name="wt_pts") |>
  group_by(grp) |> mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> ungroup()
A$neonatal_share <- pt |> filter(!is.na(pres_band)) |>
  summarise(n_known=sum(w), neo=sum(w[pres_band=="Neonatal (0-27 hr)"]),
            neo_inf=sum(w[pres_band %in% c("Neonatal (0-27 hr)","Bayi (28 hr-<1 th)")]),
            late=sum(w[pres_band=="Remaja/Dewasa 16+ th"])) |>
  mutate(pct_neonatal=round(100*neo/n_known,1), pct_neonatal_infant=round(100*neo_inf/n_known,1),
         pct_late=round(100*late/n_known,1))
## median age at presentation (days/years) overall
A$age_presentation_median <- pt |> filter(!is.na(age_days)) |>
  summarise(median_days=round(median(age_days,na.rm=TRUE)), median_years=round(median(age,na.rm=TRUE),1),
            p25_days=round(quantile(age_days,.25,na.rm=TRUE)), p75_days=round(quantile(age_days,.75,na.rm=TRUE)))

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND cong_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND cong_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM conrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM conrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM conrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
## in-hospital mortality (FKL14=3) by year
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
## in-hospital CFR (inpatient, strict) overall
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),3) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND cong_strict")
## CFR by SUBGROUP (CHD = severe endpoint) - THEME indicator
A$cfr_subgroup <- q("SELECT grank, count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct
  FROM mh WHERE lvl='fkrtl_inp' AND cong_strict GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
## PAEDIATRIC in-hospital CFR (age<18) overall
A$cfr_paed <- {
  paedpid <- pt$pid[pt$paed]
  if (length(paedpid)>0) {
    q(sprintf("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
      round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct
      FROM mh WHERE lvl='fkrtl_inp' AND cong_strict AND pid IN (SELECT pid FROM (VALUES %s) v(pid))",
      paste(sprintf("('%s')", paedpid), collapse=",")))
  } else data.frame(n_inp=0,n_death=0,cfr_pct=NA)
}
## continuity: median interval between successive FKRTL visits (follow-up proxy)
A$visit_gap <- q("WITH g AS (SELECT pid, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE src='FKRTL' AND d IS NOT NULL)
  SELECT count(*) n_gaps, round(percentile_cont(0.5) WITHIN GROUP (ORDER BY gap)) median_gap,
   round(100.0*count(*) FILTER(WHERE gap>365)/count(*),1) pct_gap_gt365 FROM g WHERE gap IS NOT NULL AND gap>0")

## ---- PILLAR G: comorbidity (FKL15A + SDX) - congenital-relevant -------------
lg("G comorbidity")
N_CONG <- nrow(pt); A$n_eye_pts <- N_CONG
## The diagnosis fields are read only for patients with a hospital claim (conpid), so they are the denominator of the shares.
N_HOSP <- as.numeric(q("SELECT count(*) n FROM conpid")$n); A$n_hosp_pts <- N_HOSP
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s premie, %s pneum, %s hf, %s sepsis, %s malnut, %s anemia, %s epilepsy, %s multi
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM conrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('P07'),cmd('J1[2-8]'),cmd('I50'),cmd('A4[01]'),cmd('E4[0-6]'),cmd('D5[0-9]|D6[0-4]'),cmd('G40'),cmd('Q89'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, premie="Prematuritas/BBLR (P07)", pneum="Pneumonia/ISPA bawah (J12-18)",
    hf="Gagal Jantung (I50)", sepsis="Sepsis (A40-41)", malnut="Malnutrisi (E40-46)",
    anemia="Anemia (D50-64)", epilepsy="Epilepsi/Kejang (G40)", multi="Anomali multipel (Q89)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_HOSP,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   max(COALESCE((upper(f.\"FKL15A\") ~ '^P07' OR upper(f.\"SDX\") ~ '(^|[^A-Z])P07'), false)::int)+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^J1[2-8]' OR upper(f.\"SDX\") ~ '(^|[^A-Z])J1[2-8]'), false)::int)+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^I50' OR upper(f.\"SDX\") ~ '(^|[^A-Z])I50'), false)::int)+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^E4[0-6]' OR upper(f.\"SDX\") ~ '(^|[^A-Z])E4[0-6]'), false)::int)+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^Q89' OR upper(f.\"SDX\") ~ '(^|[^A-Z])Q89'), false)::int) ncc
  FROM conrtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics ----------------------------------------------------
lg("H economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## correction cost trend vs all-congenital cost
A$surg_cost_year <- q("SELECT yr, round(sum(cost*w) FILTER(WHERE surg)/1e9,1) surg_bil,
  round(sum(cost*w)/1e9,1) all_eye_bil, count(*) FILTER(WHERE surg) n_surg_claims
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN surg AND daycase THEN 'Koreksi bedah (day-case/RJ)'
   WHEN surg THEN 'Koreksi bedah (rawat inap)'
   WHEN lvl='fkrtl_inp' THEN 'Rawat inap anomali (non-koreksi)' ELSE 'Rawat jalan anomali (non-koreksi)' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## cost per correction episode per year
A$surg_cost_per_ep <- q(sprintf("WITH e AS (SELECT pid, d, sum(cost) c FROM mh WHERE %s AND cost IS NOT NULL AND d IS NOT NULL GROUP BY pid,d)
   SELECT EXTRACT(YEAR FROM d)::int yr, count(*) n_episodes, round(avg(c)) mean_cost_per_ep,
    percentile_cont(0.5) WITHIN GROUP (ORDER BY c) median_cost_per_ep
   FROM e GROUP BY 1 ORDER BY 1","surg"))
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
A$surg_cost_total_bil <- round(sum(pt$surg_cost*pt$w,na.rm=TRUE)/1e9,1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<1 THEN '<1' WHEN age<5 THEN '1-4' WHEN age<15 THEN '5-14' WHEN age<40 THEN '15-39' ELSE '>=40' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
## province served-rate; SUPPRESS smallest provinces (raw_pts < 20) per brief
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, raw_pts, cong_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(cong_wt/genpop_wt*1e5,0),
         suppressed = raw_pts < 20) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
cong_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="cong_wt")
A$ses_gradient <- cong_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(cong_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
## CORRECTION served-rate by segment (the high-cost, equity-sensitive service)
surg_seg <- pt |> filter(seg %in% 1:5, any_surg) |> count(seg, wt=w, name="surg_wt")
A$ses_gradient_surg <- surg_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(surg_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
## CORRECTION served-rate per province (surgery-access map / deserts)
surg_prov <- pt |> filter(any_surg) |> count(prov, wt=w, name="surg_wt")
A$surg_rate_prov <- surg_prov |> left_join(prov_lu, by="prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(surg_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(cong_wt=sum(cong_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(cong_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"congenital_anomalies_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("correction summary (staged):\n"); print(A$second_eye_summary)
cat("correction volume/yr:\n"); print(A$surg_vol_year)
cat("proc type/yr:\n"); print(A$proc_type_year)
cat("correction coverage (CHD/cleft):\n"); print(A$corr_coverage)
cat("age at presentation:\n"); print(A$age_presentation)
cat("neonatal share:\n"); print(A$neonatal_share)
cat("median age presentation:\n"); print(A$age_presentation_median)
cat("CFR by subgroup:\n"); print(A$cfr_subgroup)
cat("CFR paed:\n"); print(A$cfr_paed)
cat("dx->correction:\n"); print(A$dx_to_surgery)
cat("comorbid:\n"); print(A$comorbid)
cat("surg cost total (miliar):", A$surg_cost_total_bil, " all congenital (miliar):", A$cost_total_bil, "\n")
cat("DONE\n")
