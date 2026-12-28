# Changelog

This file tracks changes to the Fam3PRO user interface (this R Shiny app).
Entries are dated. The UI has no formal version number yet. The Fam3PRO
R package version is separate and is **not** a UI version.

Release tags: `ui-legacy-baseline` (retroactive historical snapshot) and
`ui-2026-12-14` (current baseline). Tags are created after the corresponding
code is on `main`.

## Unreleased

### Changed 2026-12-24

- Race is now one dropdown with the Fam3PRO race categories, the same in the
  "Carrier cancer risk" (without pedigree) tab and in the pedigree
  demographics: "All Races/Other/Unreported", "American Indian/Alaskan Native",
  "Asian/Pacific Islander", "Black", "White", "Hispanic", "White Hispanic" and
  "White Non-Hispanic". What the user selects is what Fam3PRO receives.
  **This changes the race Fam3PRO receives for some entries.** The separate
  "Hispanic Ethnicity" input is gone; in the pedigree it previously turned
  "White" with unreported ethnicity, and AIAN, Asian or Black with Hispanic
  ethnicity, into "All_Races", losing the reported race. Plain "White" and
  "Hispanic" can now be selected in the pedigree, and the carrier tab keeps the
  categories it had before.
- Both places show a note under the race input: race selects the population
  (SEER/DevCan) cancer rates, which are the noncarrier baseline and may also
  affect carrier estimates.
- Saved pedigrees are not converted. A person loads with the race Fam3PRO
  already used for them, so existing results do not change until someone selects
  a race and saves. The stored `NPPrace` and `NPPeth` columns are kept and
  filled from the selected race; the `race` column is authoritative. The
  database structure is unchanged.
- Ancestry in the pedigree is now a single choice: "Other/Unreported" (default),
  "Ashkenazi Jewish" or "Italian". This replaces the "check all that apply"
  checkboxes, where checking both Ashkenazi Jewish and Italian silently used
  Ashkenazi Jewish only. The default is listed first, as for race, and its label
  no longer says "Non-Ashkenazi Jewish", which also reads as true of Italian
  families even though Fam3PRO treats Italian as a separate category with its
  own allele frequencies. Saved pedigrees load with the same ancestry Fam3PRO
  used before.
- The pedigree demographics show a note under the ancestry input: ancestry
  selects the BRCA1/BRCA2 allele frequencies, and Ashkenazi Jewish or Italian
  should be selected only when reported. BRCA1 and BRCA2 are the only genes
  whose allele frequencies differ by ancestry.
- The "Carrier cancer risk" (without pedigree) tab no longer asks for ancestry:
  ancestry only selects the BRCA1/BRCA2 allele frequencies used to estimate who
  carries a variant, and in that tab the variant is already known. It now always
  uses Fam3PRO's default ancestry (`nonAJ`).
  **This lowers estimates for Ashkenazi Jewish and Italian users of that tab.**
  The tab enters the other genes as untested and keeps `max.mut = 2`, so
  Fam3PRO also allowed a small, ancestry-dependent chance of a second BRCA1 or
  BRCA2 variant. For a fictional 40-year-old woman with a CHEK2 variant, net
  ovarian risk to age 85 was 3.2% with Ashkenazi Jewish ancestry and is now
  1.3%. Setting `max.mut = 1` there, so only the known variant is modelled, is
  still open for discussion.
- Added `app/tests/check-demographics.R` (offline checks of the race input, the
  stored race columns, and the ancestry input).

## 2026-12-14 — Baseline snapshot of the current UI (`ui-2026-12-14`)

This entry records the UI code as it stood on the maintainer's development
machine before the next round of UI changes. This release records previously
developed UI updates; no additional functionality was implemented as part of
the repository sync. Everything listed below already existed in the local
working copy (files last modified October–November 2026) but had not yet been
committed to this repository.

Nothing in UI behavior, database-connection logic, or risk-calculation logic
was changed while preparing this snapshot, and no R packages were upgraded.
Equivalence with the code currently deployed on Posit Connect has **not** been
verified.

### Code brought into the repository

- `app/app.R` — updated to the current local version, which includes:
  - a workflow choice on the Home tab ("Carrier and Cancer Risk Assessment
    Based on Pedigree", "Cancer Risk Assessment for Carriers With Pedigree",
    "Cancer Risk Assessment for Carriers Without Pedigree") and a
    "Carrier cancer risk" tab;
  - extended account registration (registration profile fields, business
    email verification, additional consent checkboxes) that writes to a
    `registration_profiles` table;
  - pedigree IDs limited to digits only, when creating or copying a pedigree;
  - database connection settings read from environment variables, with an
    optional local-development mode (`F3PI_LOCAL_DEV`) used only off
    Posit Connect;
  - the Google Analytics include commented out;
  - style updates to the header and the busy bar.
- `app/www/styles.css` — current stylesheet.
- `app/R/individual-workflow.R` — UI/server module for carrier cancer risk
  without a pedigree.
- `app/R/registration-profile.R` — registration profile fields, consent
  checks, and email-verification helpers.
- `app/setup/` — `create-registration-profile-table.sql` (schema only, no
  data), `preflight.R` (offline parse/dependency check), and
  `RELEASE-CHECKLIST.md` (open items recorded by the previous round of work).
- `app/tests/` — offline check scripts (`check-individual.R`,
  `check-registration.R`; mocked email, no database).

### Repository housekeeping

- Added a `.gitignore` that excludes credentials (`.Renviron`, `secrets`,
  Google service-account keys), database dumps, deployment records
  (`rsconnect/`), logs, R session files, backups, and files the app writes
  temporarily at download time.
- README: added a short section on the app entry point and the configuration
  it expects, and updated the file list.

### Known open items (not addressed here)

- `app/setup/RELEASE-CHECKLIST.md` lists unchecked items, for example the
  database migration for `registration_profiles` and email delivery testing.
  Whether each was completed for the current Posit Connect deployment is not
  recorded in this repository.
- Planned next: cancer-type filtering, noncarrier risk in the results table,
  a shared y-axis across plots, and improved contact information.

## Retroactive snapshot — UI as of April 2025 (`ui-legacy-baseline`)

This entry was written retroactively on 2026-12-14; no change log was kept
before then. It describes the repository state at commit `c9fb4f9` (the tip of
`main` before the 2026-12-14 sync), which was inherited from
`bayesmendel/PPI`. Earlier work is recorded only in the commit history.

Last app-code changes in this snapshot, taken from commit messages:

- 2025-04-02 — updated user guide; button formatting.
- 2025-03-27 — muted Fam3PRO console output; terms-and-conditions agreement
  when logging in or signing up for a new account.
- 2025-02-28 — moved to Fam3PRO R package v2.0.0 (variables and internal
  functions renamed to match).

Commits after 2025-04-02 and up to 2025-10-29 changed only README and license
files and removed unused files (`.gitignore`, `PPI.Rproj`, `task-list.xlsx`,
`formatNewPerson-examples.R`, superseded pedigreejs builds).

Whether this exact code was the version deployed in production at the time has
**not** been verified.
