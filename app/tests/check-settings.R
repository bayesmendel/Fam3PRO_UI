# Run from the app directory: source("tests/check-settings.R")
# Offline check of the Fam3PRO settings panel: which settings are basic, the
# order of the advanced settings, the bold note that opens them, and the
# gray notes shown under individual settings.
library(Fam3PRO)
library(shiny)
library(shinyBS)
source("R/vars.R")

# render the settings panel, from "Basic Settings" to the end of "Advanced Settings"
src <- readLines("app.R")
from <- grep("^\\s*# basic settings\\s*$", src)
to <- grep("^\\s*# RUN MODEL\\s*$", src)
stopifnot(length(from) == 1, length(to) == 1, to > from)
block <- sub(",\\s*$", "", trimws(paste(src[(from + 1):(to - 1)], collapse = "\n")))
html <- as.character(eval(parse(text = paste0("tagList(", block, ")"))))

at <- function(x) regexpr(x, html, fixed = TRUE)[1]
id <- function(x) at(paste0('id="', x, '"'))
note <- function(x) at(paste0('<span class="help-block">', htmltools::htmlEscape(x), "</span>"))
bold.note <- function(x) at(paste0("<h5>", htmltools::htmlEscape(x), "</h5>"))
advanced <- at("Advanced Settings")

# basic settings: only risk type and the year interval
basic <- c("netOrCrude", "ageBy")
stopifnot(all(sapply(basic, id) > 0), all(sapply(basic, id) < advanced))

# advanced settings, in order: model first, then the settings of interest to GCs,
# then the technical ones
adv <- c("modelSpec", "genes", "cancers", "unknownRace", "unknownAncestry",
  "allowInter", "ignorePbGerm", "maxMut", "use.mult.variants", "breakloop",
  "missAgeIters", "missAgeMaxIters", "randomSeed")
pos <- sapply(adv, id)
stopifnot(all(pos > advanced), !is.unsorted(pos, strictly = TRUE))

# gray notes: each sits right under its setting and before the next one
stopifnot(note(age.by.note) > id("ageBy"), note(age.by.note) < advanced,
  bold.note(adv.settings.note) > advanced, bold.note(adv.settings.note) < id("modelSpec"),
  note(model.spec.note) > id("modelSpec"), note(model.spec.note) < id("genes"),
  note(unknown.race.note) > id("unknownRace"), note(unknown.race.note) < id("unknownAncestry"),
  note(unknown.anc.note) > id("unknownAncestry"), note(unknown.anc.note) < id("allowInter"),
  note(allow.inter.note) > id("allowInter"), note(allow.inter.note) < id("ignorePbGerm"),
  note(ignore.pb.germ.note) > id("ignorePbGerm"), note(ignore.pb.germ.note) < id("maxMut"),
  note(max.mut.note) > id("maxMut"), note(max.mut.note) < id("use.mult.variants"))

# the technical settings have no note
technical.notes <- regmatches(substring(html, id("use.mult.variants")),
  gregexpr('class="help-block"', substring(html, id("use.mult.variants"))))[[1]]
stopifnot(length(technical.notes) == 0)

# the model note's numbers match the default model
m <- Fam3PRO:::MODELPARAMS[[formals(Fam3PRO::Fam3PRO)$model_spec]]
stopifnot(grepl(formals(Fam3PRO::Fam3PRO)$model_spec, model.spec.note, fixed = TRUE),
  grepl(sprintf("(%d genes, %d cancers)", length(m$GENES), length(m$CANCERS)),
        model.spec.note, fixed = TRUE))

# defaults are unchanged
stopifnot(grepl('<option value="Fam3PRO22" selected>', html, fixed = TRUE),
  grepl('value="Crude" checked', html, fixed = TRUE))

message("Settings panel checks passed.")
