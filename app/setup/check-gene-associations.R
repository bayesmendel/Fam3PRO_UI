# Run from the app directory after replacing the module. No database or mail access.
library(shiny)
source("R/individual-workflow.R")
cat("Fam3PRO:", as.character(packageVersion("Fam3PRO")), "\n")
for (gene in c("BRCA1", "ATM", "MUTYH")) {
  cat("\nGene:", gene, "\n")
  x <- individualAssociationMap(gene, use.mult.variants = FALSE)
  print(x[, c("Gene", "Variant", "Cancer", "Associated")], row.names = FALSE)
}
