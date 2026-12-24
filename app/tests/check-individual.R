# Run from the app directory: source("tests/check-individual.R")
library(Fam3PRO)
library(shiny)
source("R/vars.R")        # min.age, max.age and the race/ancestry choices
source("R/individual-workflow.R")
ped <- makeIndividualPedigree(45, 0, "BRCA1", "All_Races", "nonAJ")
stopifnot(nrow(ped) == 1, ped$BRCA1 == 1,
  all(is.na(ped[setdiff(Fam3PRO:::MODELPARAMS$Fam3PRO22$GENES, "BRCA1")])))
# Independent reference: the previously working single-person R example.
ref <- data.frame(ID = 1, Sex = 0, MotherID = NA_real_, FatherID = NA_real_,
  isProband = 1, CurAge = 45, isDead = 0, race = "All_Races", Ancestry = "nonAJ", Twins = 0,
  riskmodMast = 0, interAgeMast = NA_real_, riskmodOoph = 0,
  interAgeOoph = NA_real_, riskmodHyst = 0, interAgeHyst = NA_real_)
map <- Fam3PRO:::CANCER_NAME_MAP
for (code in map$short[map$long %in% Fam3PRO:::MODELPARAMS$Fam3PRO22$CANCERS]) {
  ref[[paste0("isAff", code)]] <- 0
  ref[[paste0("Age", code)]] <- NA_real_
}
for (gene in Fam3PRO:::MODELPARAMS$Fam3PRO22$GENES) ref[[gene]] <- NA_real_
ref$BRCA1 <- 1
for (netRisk in c(FALSE, TRUE)) {
  actual <- Fam3PRO(ped, model_spec = "Fam3PRO22", age.by = 5,
    max.mut = 2, ignore.proband.germ = FALSE, impute.missing.ages = FALSE, net = netRisk)
  expected <- Fam3PRO(ref, model_spec = "Fam3PRO22", age.by = 5,
    max.mut = 2, ignore.proband.germ = FALSE, impute.missing.ages = FALSE, net = netRisk)
  stopifnot(isTRUE(all.equal(actual$future.risk, expected$future.risk, tolerance = 1e-10)))
}
for (badAge in c(NA, 0, 45.5, 90)) {
  stopifnot(inherits(try(makeIndividualPedigree(badAge, 0, "BRCA1", "All_Races", "nonAJ"), silent = TRUE), "try-error"))
}
# UI lifecycle test uses a mock model, not another clinical calculation.
f3pResultsAndConsole <- function(...) {
  list(posterior.prob = list(`1` = data.frame()), future.risk = list(`1` = list(
    Breast = data.frame(ByAge = c(50, 55), estimate = c(.1, .2), lower = NA, upper = NA))))
}
visRiskF3PI <- function(...) list(fr.full = NULL)
library(plotly)
testServer(individualRiskServer, args = list(authorized = reactive(TRUE),
  workflow = reactive("individual"), goFull = function() NULL), {
  session$setInputs(cancer = "no", gene = "BRCA1",
    age = 45, sex = "0", race = "All_Races", risk = "crude")
  session$setInputs(run = 1)
  stopifnot(!is.null(state$result), state$pedigree$BRCA1 == 1,
    state$pedigree$race == "All_Races", state$pedigree$Ancestry == "nonAJ")
  # The selected race is sent to Fam3PRO as is, as in the pedigree workflow.
  # Ancestry is not collected here and stays at Fam3PRO's default.
  session$setInputs(race = "WNH", run = 2)
  stopifnot(state$pedigree$race == "WNH", state$pedigree$Ancestry == "nonAJ",
    state$settings$unknown.race == "WNH",
    state$settings$unknown.ancestry == "nonAJ",
    identical(individual.ancestry, Fam3PRO:::UNKNOWN_ANCESTRY))
  session$setInputs(race = "Black")
  stopifnot(is.null(state$result), is.null(state$table))
  session$setInputs(run = 3)
  stopifnot(state$pedigree$race == "Black")
  session$setInputs(age = 46)
  stopifnot(is.null(state$result), is.null(state$table))
  session$setInputs(cancer = "yes", run = 4)
  stopifnot(is.null(state$result))
})
message("Single-person risk equivalence, input validation, and UI invalidation checks passed.")

# Cancer history constructor checks (no surgery modifications).
h <- makeIndividualPedigree(60, 0, "BRCA1", "All_Races", "nonAJ",
  history = c(BC = 45, CBC = 50, COL = 55),
  breast = list(FirstBCType = "Invasive", AntiEstrogen = 0))
stopifnot(h$isAffBC == 1, h$AgeBC == 45, h$isAffCBC == 1,
  h$AgeCBC == 50, h$isAffCOL == 1, h$AgeCOL == 55,
  h$isAffOC == 0, is.na(h$AgeOC), h$BRCA1 == 1,
  h$riskmodOoph == 0)
for (hist in list(c(BC = 61), c(BC = NA_real_), c(CBC = 50), c(BC = 55, CBC = 50))) {
  stopifnot(inherits(try(makeIndividualPedigree(60, 0, "BRCA1", "All_Races", "nonAJ",
    history = hist), silent = TRUE), "try-error"))
}
message("Cancer history construction and age/CBC validation checks passed.")
