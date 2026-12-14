# From the app directory: source("setup/preflight.R")
# Read-only checks. Does not connect to a database, send mail or start Shiny.
paths <- c("app.R", list.files("R", pattern = "\\.R$", full.names = TRUE))
for (path in paths) {
  parse(file = path)
  message("Parsed: ", path)
}
packages <- c("Fam3PRO", "shiny", "shinyjs", "shinyBS", "shinybusy",
  "shinyauthr", "DBI", "RMariaDB", "sodium", "gmailr", "gargle", "DT", "plotly", "tidyverse")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "))
stopifnot("token" %in% names(formals(gmailr::gm_auth)))
message("Syntax and selected dependency checks passed. Database, email delivery and model results still require testing.")
