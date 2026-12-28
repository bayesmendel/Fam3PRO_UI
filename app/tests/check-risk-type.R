# Run from the app directory: source("tests/check-risk-type.R")
# Offline check of the crude/net control in both workflows: same option labels,
# same help pop-up, crude preselected, and the values sent to Fam3PRO unchanged.
library(Fam3PRO)
library(shiny)
min.age <- 1
max.age <- 89

# the help pop-up is defined once and shared by both workflows
source("R/f3p-utils.R")
modal.html <- as.character(riskTypeHelpModal())
stopifnot(grepl("Crude and net cancer risk", modal.html, fixed = TRUE),
  grepl("Crude risk (default)", modal.html, fixed = TRUE),
  grepl("Net risk", modal.html, fixed = TRUE))

# carrier (ASK2ME) workflow
source("R/individual-workflow.R")
carrier <- as.character(individualRiskUI("individual"))
stopifnot(grepl("What do crude and net risk mean?", carrier, fixed = TRUE),
  grepl("Crude (accounts for competing mortality)", carrier, fixed = TRUE),
  grepl("Net (assumes no competing mortality)", carrier, fixed = TRUE),
  grepl('value="crude" checked', carrier, fixed = TRUE),
  grepl('value="net"', carrier, fixed = TRUE))

# pedigree workflow: evaluate the crude/net block of the settings panel
src <- readLines("app.R")
from <- grep("^\\s*# net or crude\\s*$", src)
to <- grep("^\\s*# age.by\\s*$", src)
stopifnot(length(from) == 1, length(to) == 1, to > from)
block <- sub(",\\s*$", "", trimws(paste(src[(from + 1):(to - 1)], collapse = "\n")))
pedigree <- as.character(eval(parse(text = paste0("tagList(", block, ")"))))
stopifnot(grepl("What do crude and net risk mean?", pedigree, fixed = TRUE),
  grepl("Risk type ('net'):", pedigree, fixed = TRUE),
  grepl("Crude (accounts for competing mortality)", pedigree, fixed = TRUE),
  grepl("Net (assumes no competing mortality)", pedigree, fixed = TRUE),
  grepl('value="Crude" checked', pedigree, fixed = TRUE),
  grepl('value="Net"', pedigree, fixed = TRUE))

# the help link has a server handler in app.R
stopifnot(any(grepl("observeEvent(input$netOrCrudeHelp", src, fixed = TRUE)))

# crude is the Fam3PRO default, so both workflows must preselect it
stopifnot(isFALSE(formals(Fam3PRO::Fam3PRO)$net))

message("Risk type checks passed.")
