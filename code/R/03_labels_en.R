# NCD-P-05: English display labels. Needs A and pt (R/01_bundle.R, R/02_corrections.R).
# The engine carries Indonesian category labels. Only the displayed text of category columns is recoded; numbers, variable
# names and structure are unchanged (labels only; grouping and weights are not touched). The Concentration Index chunk
# builds its segment labels from the numeric segment code, because it needs the canonical Indonesian names.
EN_LAB <- c(
  "Jantung Bawaan (Q20-Q28)"="Congenital Heart (Q20-Q28)",
  "Bibir/Langit Sumbing (Q35-Q37)"="Cleft Lip/Palate (Q35-Q37)",
  "Cacat Tabung Saraf/SSP (Q00-Q07)"="Neural-Tube/CNS (Q00-Q07)",
  "Cerna/Dinding Perut (Q38-Q45,Q79)"="Digestive/Abdominal-Wall (Q38-Q45,Q79)",
  "Kromosom incl Down (Q90-Q99)"="Chromosomal incl Down (Q90-Q99)",
  "Anomali Bawaan Lain (Q lain)"="Other Congenital (other Q)",
  "Ringan/standar"="Standard","Sedang"="Moderate","Berat (kompleks)"="Complex (major)",
  "1 (tunggal)"="1 (single)","2 (bertahap)"="2 (staged)","3 episode"="3 episodes","4+ episode"="4+ episodes",
  "Bedah jantung/kateterisasi (PJB)"="Cardiac surgery/catheterisation (CHD)",
  "Bedah bibir/langit sumbing"="Cleft lip/palate repair",
  "Koreksi bedah (day-case/RJ)"="Surgical correction (day-case/OP)",
  "Koreksi bedah (rawat inap)"="Surgical correction (inpatient)",
  "Rawat inap anomali (non-koreksi)"="Anomaly inpatient (non-corrective)",
  "Rawat jalan anomali (non-koreksi)"="Anomaly outpatient (non-corrective)",
  "Neonatal (0-27 hr)"="Neonatal (0-27 d)","Bayi (28 hr-<1 th)"="Infant (28 d-<1 y)",
  "Anak 1-4 th"="Child 1-4 y","Anak 5-15 th"="Child 5-15 y","Remaja/Dewasa 16+ th"="Adolescent/Adult 16+ y",
  "Prematuritas/BBLR (P07)"="Prematurity/LBW (P07)","Pneumonia/ISPA bawah (J12-18)"="Pneumonia/LRTI (J12-18)",
  "Gagal Jantung (I50)"="Heart Failure (I50)","Sepsis (A40-41)"="Sepsis (A40-41)",
  "Malnutrisi (E40-46)"="Malnutrition (E40-46)","Anemia (D50-64)"="Anaemia (D50-64)",
  "Epilepsi/Kejang (G40)"="Epilepsy/Seizure (G40)","Anomali multipel (Q89)"="Multiple anomalies (Q89)",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private",
  "Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic","Dokter Umum"="General Practitioner",
  "Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government","Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab",
                 "komorbid","perujuk","island","sex_lab","kelas_lab","char","surgtier","n_surgeries",
                 "kelas_rs","pres_band","proc_type","subgroup")
.relab <- function(x){
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x
  } else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x
  } else x }
.relab_df <- function(d){ if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A <- lapply(A, .relab_df)
A$pt <- .relab_df(A$pt)
pt <- A$pt
