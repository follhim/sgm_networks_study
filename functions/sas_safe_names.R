# Make variable names safe for SAS/SPSS/Stata before exporting.
#
# egor creates names that contain a period, which SAS silently rewrites on
# import (".egoID" -> "_egoID", "alt_rei_.1" -> "alt_rei__1"). This keeps the
# R pipeline untouched (egor/igraph need ".egoID" etc.) and only cleans names
# on the way out:
#   ".egoID"      -> "egoID"      (leading period dropped)
#   "alt_rei_.1"  -> "alt_rei_1"  ("_." collapsed to "_")
#   any other "." -> "_"
# It stops if the new names would clash (SAS ignores case) or exceed SAS's
# 32-character limit, so nothing is overwritten silently.
sas_safe_names <- function(data) {
  old <- names(data)
  new <- old |>
    stringr::str_remove("^\\.") |>
    stringr::str_replace_all("_\\.", "_") |>
    stringr::str_replace_all("\\.", "_")

  dupes <- new[duplicated(tolower(new))]
  if (length(dupes) > 0) {
    stop("Renaming would create duplicate names: ", paste(unique(dupes), collapse = ", "))
  }
  too_long <- new[nchar(new) > 32]
  if (length(too_long) > 0) {
    stop("Names longer than 32 characters (SAS limit): ", paste(too_long, collapse = ", "))
  }

  names(data) <- new
  data
}
