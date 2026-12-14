# Changelog

This file tracks changes to the Fam3PRO user interface (this R Shiny app).
Entries are dated. The UI has no formal version number yet. The Fam3PRO
R package version is separate and is **not** a UI version.

## 2026-12-14 — Baseline snapshot of the current UI

This entry records the UI code as it stood on the maintainer's development
machine before the next round of UI changes. It adds **no new features**:
everything listed below already existed in the local working copy (files last
modified October–November 2026) but had not yet been committed to this
repository. The repository's earlier history (inherited from
`bayesmendel/PPI`) remains the record of older work.

Nothing in UI behavior, database-connection logic, or risk-calculation logic
was changed while preparing this snapshot, and no R packages were upgraded.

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
