# Step 11. Companion tables: every table and every set of chart data collected in the list XL by the exhibits is written to outputs/tables/<name>.csv,
# and all of them to one workbook, outputs/congenital_anomalies_tables.xlsx, with one sheet for each table (the names and the content of edition 3).
# Reads the list XL (filled by addXL() in the exhibits); writes both.
write_workbook <- function() {
  XL2 <- lapply(XL, function(d) {
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
    as.data.frame(d)
  })
  dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
  for (nm in names(XL2)) utils::write.csv(XL2[[nm]], file.path(OUT_DIR, "tables", paste0(nm, ".csv")), row.names = FALSE)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, "congenital_anomalies_tables.xlsx"))
  invisible(length(XL2))
}
