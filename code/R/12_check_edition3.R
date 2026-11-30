# Step 12. Optional check, not run by the render: compares the companion tables of this render (outputs/tables/*.csv) with the tables of edition 3
# kept in data/frozen/edition3/. Run from the analysis folder after a render: Rscript R/12_check_edition3.R. Reads both folders; writes nothing.
new <- list.files("outputs/tables", pattern = "\\.csv$"); old <- list.files("data/frozen/edition3", pattern = "\\.csv$")
same <- vapply(intersect(old, new), function(f) identical(readLines(file.path("outputs/tables", f)), readLines(file.path("data/frozen/edition3", f))), TRUE)
cat("tables of edition 3:", length(old), "; in this render:", length(new), "; identical:", sum(same), "\n")
if (any(!same)) cat("differ:", names(same)[!same], "\n")
cat("only in edition 3:", setdiff(old, new), "\n"); cat("only in this render:", setdiff(new, old), "\n")
