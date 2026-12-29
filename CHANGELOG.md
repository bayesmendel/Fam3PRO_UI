# Changelog

This file tracks changes to the Fam3PRO user interface (this R Shiny app).
Entries are dated. The UI has no formal version number yet. The Fam3PRO
R package version is separate and is **not** a UI version.

Release tags: `ui-legacy-baseline` (retroactive historical snapshot) and
`ui-2026-12-14` (current baseline). Tags are created after the corresponding
code is on `main`.

## Unreleased

### Changed 2026-12-29

- Fewer settings up front in the Fam3PRO tab. "Basic Settings" now holds only
  the risk type and the year interval. The model specification, with its
  summary of included genes and cancers and the custom gene and cancer lists,
  moves to the top of "Advanced Settings". Defaults and the values sent to
  Fam3PRO are unchanged.
- Short gray notes explain the settings most relevant to genetic counselors:
  the year interval, and in "Advanced Settings" the model specification,
  unknown race, unknown ancestry, interventions, ignoring the proband's
  germline results, and the maximum number of genes in which one person can
  carry a pathogenic variant (`max.mut`, which GCs asked about; it moves up to
  join these settings). These settings come first; the technical settings
  follow unchanged. "Advanced Settings" opens with a bold "Note: most users
  can keep these defaults.", styled like the other "Note:" lines in the app.
  The note text is in `app/R/vars.R`.
- New check `app/tests/check-settings.R`: basic and advanced settings, their
  order, and the position and style of each note.

### Changed 2026-12-28

- The crude/net choice is easier to find and read. In the Fam3PRO tab it moves
  from the collapsed "Advanced Settings", where it was the last item, up into
  "Basic Settings". `max.mut` moves the other way, into "Advanced Settings".
- Both workflows now label the options "Crude (accounts for competing
  mortality)" and "Net (assumes no competing mortality)". The values sent to
  Fam3PRO are unchanged, so results are unaffected; this is wording and
  placement only.
- The heading above the options in the Fam3PRO tab becomes "Risk type
  ('net'):". It matches the "Risk type" wording of the "Carrier cancer risk"
  tab and keeps the Fam3PRO parameter name, as the other settings do.
- The "What do crude and net risk mean?" link is now shown in both workflows.
  Its wording is unchanged and now lives in one place
  (`riskTypeHelpModal()` in `app/R/f3p-utils.R`), so the two tabs cannot drift
  apart.
- New check `app/tests/check-risk-type.R`: both workflows show the same option
  labels and help link, preselect crude (the Fam3PRO default, `net = FALSE`),
  and still send `Crude`/`Net` and `crude`/`net` to the model.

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
