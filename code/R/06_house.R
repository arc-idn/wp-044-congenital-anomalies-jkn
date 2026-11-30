# Step 6. House look of the exhibits: a chart has no title, subtitle or source line of its own (the caption in the text carries all three), and a table
# has no header or source note of its own (the caption and the source line in the text carry both). Reads R/05_load.R (palette, helpers, list A)
# through the setup chunk; writes nothing by itself.

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
# (the x and y labels and the panel titles are set with ggplot2::labs(), which keeps them)
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# ---- one-line labels used by the tables of the paper ---------------------------------------------------------------------------------
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
