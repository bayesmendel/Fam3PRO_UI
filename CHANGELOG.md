# Changelog

This file tracks changes to the Fam3PRO user interface (this R Shiny app).
Entries are dated. The UI has no formal version number yet. The Fam3PRO
R package version is separate and is **not** a UI version.

Release tags: `ui-legacy-baseline` (retroactive historical snapshot) and
`ui-2026-12-14` (current baseline). Tags are created after the corresponding
code is on `main`.

## Unreleased

Changes to the "Carrier cancer risk" (single-person, no pedigree) workflow in
`app/R/individual-workflow.R`. The risk calculation itself is unchanged; these
are display, table and export changes.

### Added

- **Cancer view filter: "All cancers" / "Gene-associated cancers".** The
  gene-associated list comes from the Fam3PRO package's own
  `checkGeneCancerAssociations` (called on a database built for the tested
  gene, across all model races and sexes), using the gene's default
  heterozygous variant; a MUTYH homozygous association does not define the
  heterozygous display. If the package does not provide the helper or the
  check fails, the filter option is disabled and all cancers are shown.
  Contralateral breast cancer, which the helper does not classify, is kept as
  a separate outcome when the person has a breast cancer history. The filter
  does not change the risk calculation.
- **Carrier and noncarrier risks in the table and CSV.** The risk table now
  shows carrier and noncarrier risk side by side for the selected cancer view.
  The CSV contains carrier and noncarrier estimates with lower/upper columns
  (probabilities 0–1; missing values are `NA`). The RDS download also includes
  the comparison table and the association map/status.
- `app/setup/check-gene-associations.R` — prints the association map for
  BRCA1, ATM and MUTYH from the installed Fam3PRO package (no database or
  email).
- `app/tests/check-risk-display.R` — offline checks for carrier/noncarrier
  row alignment, missing reference, `NA` handling, the shared axis, and
  variant-column matching.

### Changed

- **Shared vertical axis.** Within a cancer view, the "Risk overview" and
  "Compare carrier and noncarrier risk" plots use the same y-axis, which stays
  fixed when switching the compared cancer or hiding curves. The selected
  comparison cancer is kept when the view changes, if it is still available.

### Fixed

- The overview plot now calls `shiny::validate(shiny::need(...))` explicitly,
  avoiding a clash with `jsonlite::validate` (`jsonlite` is attached after
  `shiny` in `app.R`), and shows a message when no curves are available in
  the selected view.

### Testing (local, 2026-12-14)

- `setup/preflight.R`: all app scripts parse; dependency check passes.
- `tests/check-risk-display.R`, `tests/check-individual.R`,
  `tests/check-registration.R`: pass (no database; email mocked).
- `setup/check-gene-associations.R` with Fam3PRO 2.0.6.1: returns association
  results for BRCA1, ATM and MUTYH.
- Not yet done: running the app in a browser to check the filter, table, CSV
  and shared axis interactively; any test against the production database or
  Posit Connect.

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
