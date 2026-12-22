# Run from the app directory: source("tests/check-demographics.R")
# Offline checks of the race, ethnicity and ancestry inputs shared by the
# pedigree and single-person workflows. Fictional data only; no database.
suppressMessages({
  library(Fam3PRO)
  library(shiny)
  library(dplyr)
})
source("R/vars.R")
source("R/demo-utils.R")
source("R/ped-utils.R")

# Choice values are valid Fam3PRO categories; each list has an unreported
# option whose label ends in "/Unreported"; nonAJ/unreported is the last ancestry.
stopifnot(anc.choices %in% Fam3PRO:::ANCESTRY_TYPES,
  tail(anc.choices, 1) == "nonAJ",
  endsWith(names(anc.choices)[anc.choices == "nonAJ"], "/Unreported"),
  endsWith(names(rc.choices)[rc.choices == "All_Races"], "/Unreported"),
  endsWith(names(et.choices)[et.choices == "Other_Ethnicity"], "/Unreported"))

# Every race x ethnicity combination maps to the expected Fam3PRO race
# (unchanged pedigree-workflow behavior, now also used by the single-person tab).
expected <- c(
  "All_Races.Other_Ethnicity" = "All_Races", "All_Races.Hispanic" = "Hispanic",
  "All_Races.Non-Hispanic" = "All_Races",
  "AIAN.Other_Ethnicity" = "AIAN", "AIAN.Hispanic" = "All_Races", "AIAN.Non-Hispanic" = "AIAN",
  "Asian.Other_Ethnicity" = "Asian", "Asian.Hispanic" = "All_Races", "Asian.Non-Hispanic" = "Asian",
  "Black.Other_Ethnicity" = "Black", "Black.Hispanic" = "All_Races", "Black.Non-Hispanic" = "Black",
  "White.Other_Ethnicity" = "All_Races", "White.Hispanic" = "WH", "White.Non-Hispanic" = "WNH")
for (rc in rc.choices) for (et in et.choices) {
  key <- paste(rc, et, sep = ".")
  got <- getPPRace(rc, et)
  if (!identical(got, expected[[key]]))
    stop("getPPRace(", rc, ", ", et, ") returned ", got, ", expected ", expected[[key]])
  stopifnot(got %in% Fam3PRO:::RACE_TYPES)
}

# Ancestry radio value -> stored flags -> Fam3PRO Ancestry -> radio value again,
# with flags stored as logicals (in the app) and as 0/1 integers (from the database).
for (choice in anc.choices) {
  ped <- initPed(pedigree.id = "test-ped", pb.sex = 0)
  ped <- popPersonData(tmp.ped = ped, id = 1, rc = "All_Races", et = "Other_Ethnicity",
    an.aj = identical(choice, "AJ"), an.it = identical(choice, "Italian"))
  row <- ped[ped$ID == 1, ]
  stopifnot(row$Ancestry == choice,
    ancChoiceFromFlags(row$NPPAJ, row$NPPIt) == choice,
    ancChoiceFromFlags(as.integer(row$NPPAJ), as.integer(row$NPPIt)) == choice)
}

# Older saved pedigrees: both boxes checked was possible and meant AJ; missing means nonAJ.
stopifnot(getPPAncestry(TRUE, TRUE) == "AJ", ancChoiceFromFlags(1, 1) == "AJ",
  ancChoiceFromFlags(NA, NA) == "nonAJ", ancChoiceFromFlags(0, 0) == "nonAJ",
  ancChoiceFromFlags(NULL, NULL) == "nonAJ")

message("Race/ethnicity mapping and ancestry input round-trip checks passed.")
