# ==================================================
# CHECK ORDER LABELS AGAINST THE RAW QUALTRICS EXPORT
#
# WHY: the paper's Table 2 gives Order 4 n = 31 and Order 5 n = 50, but
# the prepared data has them the other way round. The raw export settles
# it, because each participant answered only one block of questions
# (columns starting "P1 -" to "P6 -").
#
# USE: set RAW_FILE to the raw export (CSV) and run from the project root.
# Keep the raw file OUTSIDE this repository: it holds IP addresses and
# locations. The script prints counts only and saves nothing.
#
# READING THE RESULT: rows are blocks answered, columns are labels in the
# prepared data. All counts on the diagonal = data labels are right and
# Table 2 needs its O4 and O5 columns swapped. P4 under Order5 and P5
# under Order4 = the data labels are wrong: correct them and rerun 1-7.
# ==================================================

library(tidyverse)

if (!exists("RAW_FILE")) RAW_FILE <- "C:/path/to/raw_qualtrics_export.csv"

raw  <- suppressMessages(read_csv(RAW_FILE, col_types = cols(.default = "c")))
prep <- suppressMessages(read_csv("Input_data_wide/Prepped data_Wide_Format.csv")) %>%
  transmute(id = as.character(RESPONDENT_ID), Label = `Randomization Group`)

# The ID column is the raw column that shares most values with the prepared IDs
overlap <- map_int(raw, ~ sum(prep$id %in% .x))
if (max(overlap) == 0) stop("No raw column matches RESPONDENT_ID in the prepared data.")
id_col <- names(which.max(overlap))
cat("Matched on column '", id_col, "': ", max(overlap), " of ", nrow(prep),
    " participants\n", sep = "")

answered <- map_dfc(set_names(paste0("P", 1:6)), function(b) {
  cols <- grep(paste0("^", b, "\\s*-"), names(raw), value = TRUE)
  if (length(cols) == 0) stop("No raw columns start with '", b, " -'.")
  rowSums(!is.na(raw[cols]) & raw[cols] != "")
})

joined <- tibble(id = raw[[id_col]], answered) %>%
  semi_join(prep, by = "id") %>%
  distinct(id, .keep_all = TRUE) %>%
  left_join(prep, by = "id")

m <- as.matrix(joined[paste0("P", 1:6)])
joined$Block <- paste0("P", max.col(m, ties.method = "first"))

if (any(rowSums(m > 0) != 1))
  warning(sum(rowSums(m > 0) != 1), " participants did not answer exactly one block.")

print(table(`Block answered` = joined$Block, `Label in data` = joined$Label))
