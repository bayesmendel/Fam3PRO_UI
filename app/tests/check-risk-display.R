# Offline checks only: no database, email or model calculation.
library(shiny)
source("R/individual-workflow.R")
carrier <- data.frame(Cancer = c("Breast", "Breast", "Ovarian"),
  ByAge = c(65, 70, 70), estimate = c(.1, .2, NA_real_))
reference <- data.frame(Cancer = c("Breast", "Breast", "Ovarian"),
  ByAge = c(70, 65, 70), estimate = c(.04, .02, .01))
x <- individualComparisonTable(carrier, reference)
stopifnot(x$Noncarrier_estimate[x$Cancer == "Breast" & x$ByAge == 65] == .02,
  x$Noncarrier_estimate[x$Cancer == "Breast" & x$ByAge == 70] == .04,
  is.na(x$Carrier_estimate[x$Cancer == "Ovarian"]),
  x$Noncarrier_estimate[x$Cancer == "Ovarian"] == .01)
y <- individualComparisonTable(carrier, NULL)
stopifnot(all(is.na(y$Noncarrier_estimate)))
axis <- riskAxis(c(.002, .4, NA_real_))
stopifnot(axis$range[1] == 0, axis$range[2] >= .4,
  axis$range[2] <= 1, riskAxis(c(NA_real_))$range[2] > 0)
cat("Comparison alignment, missing-reference, NA and axis checks passed.\n")

# Variant matching must not combine heterozygous and homozygous MUTYH risks.
stopifnot(individualAssociationColumns(c("MUTYH_hetero_anyPV", "MUTYH_homo_anyPV"),
  "MUTYH") == "MUTYH_hetero_anyPV")
stopifnot(individualAssociationColumns("CDKN2A[P16]_hetero_anyPV", "CDKN2A") ==
  "CDKN2A[P16]_hetero_anyPV")
stopifnot(inherits(try(individualAssociationColumns(
  c("BRCA1_hetero_a", "BRCA1_hetero_b"), "BRCA1"), silent = TRUE), "try-error"))
cat("Variant-column matching checks passed.\n")
