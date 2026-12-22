# Changelog

This file tracks changes to the Fam3PRO user interface (this R Shiny app).
Entries are dated. The UI has no formal version number yet. The Fam3PRO
R package version is separate and is **not** a UI version.

Release tags: `ui-legacy-baseline` (retroactive historical snapshot) and
`ui-2026-12-14` (current baseline). Tags are created after the corresponding
code is on `main`.

## Unreleased

### Changed 2026-12-21

- Race, ethnicity, and ancestry inputs now use the same options in the
  "Carrier cancer risk" (without pedigree) tab and in the pedigree
  demographics. The carrier tab now asks for race (including
  "Other/Mixed Race/Unreported") and Hispanic ethnicity (including
  "Both/Unreported") separately, and combines them into the Fam3PRO race
  category the same way the pedigree does. In the carrier tab, "White" with
  unreported ethnicity, and AIAN, Asian or Black with Hispanic ethnicity, are
  now sent to Fam3PRO as "All_Races", as the pedigree already did; plain
  "White" can no longer be selected there. "Unreported" now comes last in
  these labels (previously "Other/Unreported/Mixed Race", "Unreported/Both").
- Ancestry is now a single choice in both places: "Italian", "Ashkenazi
  Jewish", or "Non-Ashkenazi Jewish/Unreported" (default). In the pedigree this
  replaces the "check all that apply" checkboxes, where checking both Ashkenazi
  Jewish and Italian silently used Ashkenazi Jewish only. Saved pedigrees load
  with the same ancestry Fam3PRO used before.
- Added `app/tests/check-demographics.R` (offline checks of the race/ethnicity
  mapping and the ancestry input).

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
