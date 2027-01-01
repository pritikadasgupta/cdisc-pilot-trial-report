# Author: Golapri Rose
# File: update_traceability.R
# Description: Rebuild sap/traceability.csv, which links each planned
#   analysis in sap/cdiscpilot01.yml to the script that carries it out.
#   Needs the sapkit package: pak::pak("pritikadasgupta/sapkit")
#   Run from the project root: Rscript scripts/update_traceability.R

sap <- sapkit::sap_read("sap/cdiscpilot01.yml", strict = TRUE)
trace <- sapkit::sap_trace(sap, dir = "R")
trace$script[!is.na(trace$script)] <- vapply(
  strsplit(trace$script[!is.na(trace$script)], ", ", fixed = TRUE),
  function(files) paste(file.path("R", files), collapse = ", "),
  character(1)
)
utils::write.csv(trace, "sap/traceability.csv", row.names = FALSE, na = "")
message("Wrote sap/traceability.csv with ", nrow(trace), " rows.")
