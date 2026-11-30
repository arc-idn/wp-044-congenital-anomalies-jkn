# Step 5. Loads the frozen aggregate bundle, applies the corrections of edition 3 and the English display labels (R/01_bundle.R, R/02_corrections.R,
# R/03_labels_en.R), and defines the palette, the chart theme, the table helper, the denominators of the rates and the helpers that several exhibits
# share. The bundle holds the Indonesian category strings of the engine; only the display strings change here, never a count.
# Reads: congenital_anomalies_jkn_aggregates.rds, data/hospital_claims.rds. Writes: nothing (the exhibits collect their tables in XL, and
# R/11_workbook.R writes outputs/tables/ and the workbook at the end of the render).

# ---- the bundle, the corrections and the labels (list A, patient table pt, COST_LABEL) -----------------------------------------
source("R/01_bundle.R")
source("R/02_corrections.R")
source("R/03_labels_en.R")
CODE <- "NCD-P-05"
XL <- list()

# ---- palette: the colours of the earlier editions, kept (text that names a colour matches these values) ----------------------------
NAVY <- ARC_THEMES$navy[["theme"]]
BLUE <- "#5f8fbf"
RED <- ARC_DEEP
AMBER <- ARC_GOLD
TEAL <- "#1F5E6B"
GREY <- ARC_MUTED
GREEN <- "#7FB6BF"
PURPLE <- "#6E1A34"
ORANGE <- ARC_RUST
COLS7 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREY)
th <- function(b = 12) theme_arc(b)             # ARC chart theme: black x and y axes, no grid
gfmt <- function(g) gt_arc(g)                   # ARC table style

# ---- helpers of the exhibits ---------------------------------------------------------------------------------------------------------
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024 | ICD-10 Q00-Q99 + surgical correction (INA-CBG) | FKTP + FKRTL | weighted PSTV15 (national projection)"   # kept for the chart code; the paper prints the source in each caption
wrapcap <- function(x, n = 100) paste(strwrap(x, n), collapse = "\n")
fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
# DJSN national JKN membership per year (million) is the denominator of the annual rates per 100,000 members.
denom <- tibble::tibble(
  yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6
)
jkn24 <- denom$jkn[denom$yr == 2024]
per100k <- function(wt, yr) {
  d <- denom$jkn[match(yr, denom$yr)]
  round(wt / d * 1e5, 0)
}
permil <- function(wt, yr) {
  d <- denom$jkn[match(yr, denom$yr)]
  round(wt / d * 1e6, 0)
}
# Every table or chart data set an exhibit shows is collected here by addXL() and written by R/11_workbook.R to outputs/tables/<name>.csv.
addXL <- function(name, df) {
  XL[[name]] <<- as.data.frame(df)
  invisible(df)
}
# Column headings in words (the engine's short names are not shown to the reader).
COL_LAB <- c(
  step = "Step", n = "Number", metric = "Measure", value = "Value", kategori = "Category", komorbid = "Comorbidity",
  n_komorbid = "Number of comorbidities", n_pts = "Patients", pct = "%", raw = "Raw sample", wt = "Weighted",
  raw_pts = "Raw patients", wt_pts = "Weighted patients", island = "Island", prov_name = "Province", prov = "Province code",
  grp = "Diagnostic group", grpc = "Where served", setting = "Setting", owner = "Ownership", perujuk = "Referrer",
  subgroup = "Subgroup", n_operated = "Operated", pct_operated = "% operated", yr = "Year", n_claims = "Claims",
  total_bil_idr = "Total (IDR billion)", mean_cost = "Mean cost (IDR)", median_cost = "Median cost (IDR)",
  n_episodes = "Episodes", mean_cost_per_ep = "Mean cost per episode (IDR)", median_cost_per_ep = "Median cost per episode (IDR)",
  cbg = "INA-CBG group", top_pct = "Top % of patients", spend_share = "Share of spend (%)", char = "Characteristic",
  level = "Category", repr = "Representation index", cong_wt = "Weighted patients", genpop_wt = "General-population members (weighted)",
  rate_per100k = "Rate per 100,000", surg_wt = "Weighted correction patients", gap_vs_top = "Gap to the best province (x)",
  n_inp = "Inpatient episodes", mean_los = "Mean stay (days)", median_los = "Median stay (days)", kelas_rs = "Hospital class",
  members = "Members", pct_same_kab = "% same district", GeneralPop = "General population"
)
# A table: the headline of every table is its caption in the text. Counts, weights and rupiah show no decimals; shares, ratios, means
# and billions show the decimals they hold (up to three); years and province codes carry no thousands separator. The title and the source
# line are in the caption of the paper, so the table has no header or source note of its own.
DEC_COLS <- c("pct", "repr", "gap_vs_top", "mean_los", "median_los", "pct_same_kab", "spend_share", "GeneralPop", "total_bil_idr", "pct_operated")
showtab <- function(df, title = NULL, name = NULL) {
  if (!is.null(name)) addXL(name, df)
  d <- as.data.frame(df)
  g <- gt::gt(d)
  for (cn in names(d)[vapply(d, is.numeric, logical(1))]) {
    x <- d[[cn]]
    whole <- cn %in% c("yr", "year", "prov") || (cn %in% names(COL_LAB) && !(cn %in% DEC_COLS))
    dec <- if (whole) 0 else Find(function(k) all(is.na(x) | abs(x - round(x, k)) < 1e-9), 0:3, nomatch = 3)
    g <- g |> gt::fmt_number(columns = tidyselect::all_of(cn), decimals = dec, use_seps = !(cn %in% c("yr", "year", "prov")))
  }
  lab <- COL_LAB[names(COL_LAB) %in% names(d)]
  if (length(lab)) g <- g |> gt::cols_label(.list = as.list(lab))
  g |> gfmt()
}
