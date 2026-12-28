# Run from the app directory: source("tests/check-demographics.R")
# Offline checks of the race and ancestry inputs shared by the pedigree and
# single-person workflows. Fictional data only; no database.
suppressMessages({
  library(Fam3PRO)
  library(shiny)
  library(dplyr)
})
source("R/vars.R")
source("R/demo-utils.R")
source("R/ped-utils.R")

# The race dropdown offers exactly the Fam3PRO race categories, in the same
# order, so the selected value is what Fam3PRO receives. All_Races is the
# default and its label names the unreported case.
stopifnot(identical(unname(race.choices), Fam3PRO:::RACE_TYPES),
  race.choices[[1]] == "All_Races",
  Fam3PRO:::UNKNOWN_RACE == "All_Races",
  endsWith(names(race.choices)[race.choices == "All_Races"], "/Unreported"),
  grepl("SEER", race.note, fixed = TRUE))

# Ancestry choice values are valid Fam3PRO categories; nonAJ is the default and
# comes first, as All_Races does for race, and its label does not name a group
# (it covers anyone who is neither Ashkenazi Jewish nor Italian). The note names
# the genes ancestry actually changes: BRCA1 and BRCA2 are the only genes whose
# allele frequencies differ by ancestry.
stopifnot(anc.choices %in% Fam3PRO:::ANCESTRY_TYPES,
  anc.choices[[1]] == "nonAJ",
  Fam3PRO:::UNKNOWN_ANCESTRY == "nonAJ",
  endsWith(names(anc.choices)[anc.choices == "nonAJ"], "/Unreported"),
  !grepl("Jewish|Italian", names(anc.choices)[anc.choices == "nonAJ"]),
  grepl("BRCA1/BRCA2", anc.note, fixed = TRUE))
af <- Fam3PRODatabase$AlleleFrequency
varies <- rownames(af)[apply(af, 1, function(x) diff(range(x)) > 0)]
stopifnot(all(startsWith(varies, "BRCA1") | startsWith(varies, "BRCA2")))

# Saving a person stores the selected race in the `race` column Fam3PRO uses,
# and the legacy NPPrace/NPPeth columns keep values the upload check accepts.
for (f3p.race in race.choices) {
  ped <- initPed(pedigree.id = "test-ped", pb.sex = 0)
  ped <- popPersonData(tmp.ped = ped, id = 1, rc = f3p.race,
    an.aj = FALSE, an.it = FALSE)
  row <- ped[ped$ID == 1, ]
  if (!identical(row$race, f3p.race))
    stop("saving race ", f3p.race, " stored ", row$race)
  stopifnot(row$NPPrace %in% rc.choices, row$NPPeth %in% et.choices)
}

# Legacy columns: Hispanic and the two White Hispanic categories keep the
# ethnicity they imply; a missing race stays missing.
stopifnot(identical(nppFromF3pRace("Hispanic"),
    list(race = "All_Races", eth = "Hispanic")),
  identical(nppFromF3pRace("WH"), list(race = "White", eth = "Hispanic")),
  identical(nppFromF3pRace("WNH"), list(race = "White", eth = "Non-Hispanic")),
  identical(nppFromF3pRace("Black"), list(race = "Black", eth = "Other_Ethnicity")),
  identical(nppFromF3pRace(NA_character_),
    list(race = NA_character_, eth = NA_character_)))

# Relatives inherit the proband's Fam3PRO race, not a recombined one.
ped <- initPed(pedigree.id = "test-ped", pb.sex = 0)
ped <- popPersonData(tmp.ped = ped, is.proband = TRUE, rc = "WNH",
  an.aj = FALSE, an.it = FALSE)
ped <- assumeBackground(ped, id = ped$MotherID[which(ped$isProband == 1)])
stopifnot(ped$race[which(ped$ID == ped$MotherID[which(ped$isProband == 1)])] == "WNH")

# Ancestry radio value -> stored flags -> Fam3PRO Ancestry -> radio value again,
# with flags stored as logicals (in the app) and as 0/1 integers (from the database).
for (choice in anc.choices) {
  ped <- initPed(pedigree.id = "test-ped", pb.sex = 0)
  ped <- popPersonData(tmp.ped = ped, id = 1, rc = "All_Races",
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

message("Race input, legacy race columns, and ancestry round-trip checks passed.")
