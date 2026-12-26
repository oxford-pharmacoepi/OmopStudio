# OmopStudio

OmopStudio is the Shiny application for managing researcher-owned data
sources, codelists, cohorts and studies. It is a separate application from the
OmopSap R package. The HDS platform serves the local pilot at `/omopstudio/`.

## Current starting point

The Shiny app uses `bslib::page_navbar()` with a home page, navigation for the
four work areas, and an icon on each home card. The Studies tab is a
placeholder. The Data sources
panel lists display names in the form `Database name (acronym)` in owned,
shared and public groups. **New data source** opens a page with the 17 fields in
`data_source_schema`, grouped into Administrative details, Data collection
and OMOP standardisation. The form marks the data source name and acronym as
compulsory. **Visibility** defaults to Private for new sources and copies.
Owners can select Public read or Public write, and the list shows a lock, eye
or pen beside each name. **Save** creates the OmopSap data source, stores its
JSON under the configured storage directory, and adds a row to `elements` under
the session's user. The pencil opens the same form with the saved values and
updates the existing source on save. **Copy** opens the form with the same
saved values and creates a new source on save. A successful save
returns to the updated listing. **Save** is available at the top and bottom
of the form. **Back to data sources** returns without saving.
**Delete** asks the owner to confirm permanent removal of the source, its
permission grants, and its saved JSON. The ID counter keeps its current value.
**Export** downloads the saved JSON as `Database name (acronym).json`.
**Import** opens one exported JSON file in the data source form for review.
Saving it creates a new source, with visibility defaulting to Private.
Direct sharing is deferred until multi-user access is configured.

The Codelists tab can import multiple CSV and JSON files at once using the
formats supported by `omopgenerics::importConceptSetExpression()`. Imports
resolve expression rules and rebuild concept details from the configured
Delphi vocabulary. **Save** gives each named codelist its own
private element under its codelist name, with a separate ID and
`codelist_with_details` JSON file in `storage/codelist/`. Saved codelists can
be copied under a new ID or permanently deleted.

The Cohorts tab creates named OmopSap definitions. **New cohort** opens a form
for a denominator, target denominator, concept or death cohort. The fields
follow the chosen type. **Add criterion** adds an age or sex requirement.
Criteria can be edited, copied, moved up or down, and removed before saving.
New cohorts, copies and imports default to Private. Readable cohorts can be
copied or exported as JSON. Users with write access can edit the definition.
Owners can change visibility and confirm permanent deletion.

In the local pilot, elements have an owner and access is checked by the
application. Private elements are visible to their owner and any explicitly
granted users. Public read and Public write make an element readable or
writable, respectively, by other authenticated users; they do not mean public
internet access. Direct grant management is not yet available in the UI.
Production identity mapping, database-level enforcement and isolation remain
to be confirmed before connecting research data.

Cohort JSON lives in `storage/cohort/` and uses the OmopSap cohort component
format. Codelist and target cohort selections use OmopSap names from readable
elements. Saved or imported names that are missing or ambiguous in the current
workspace are shown as unavailable. Select an available name in the cohort form
to update a reference. Cohort execution against a CDM is a separate workflow.

## HDS deployment

From the `hds-platform` RStudio project, run the following on the Mac Studio.

```r
source("scripts/deploy-omopstudio.R")
```

The script takes a private snapshot of the saved OmopStudio working folder, including
uncommitted app files. It excludes local `storage/`, Git metadata, RStudio
state, environment files and common private key files. The user LaunchAgent
runs the snapshot and the HDS gateway serves it at
<http://127.0.0.1:1234/omopstudio/>. The existing PostgreSQL connection and
installed R packages are used. Live element records and files are stored
separately from the development workspace and persist across releases.
See `OMOPSTUDIO_DEPLOYMENT.md` in the sibling `hds-platform` checkout for
first deployment, verification and rollback.

OmopStudio shares the HDS Keycloak session. The gateway redirects signed-out
requests to sign-in and supplies the Keycloak subject for ownership. The
header shows the HDS username and available picture, with an initial as
fallback. Select the username or avatar to manage your profile in Keycloak.
The sign-out link ends the HDS session. The local pilot is for synthetic data.

## Development

Open `OmopStudio.Rproj` in RStudio and run:

```r
shiny::runApp()
```

The app uses `OmopSap` for data sources and cohort definitions and `omopgenerics` and
`CodelistGenerator` for codelists. Codelist conversion reads the configured
CDM vocabulary and uses scratch tables in the local `omop_studio` PostgreSQL
schema during development and in `omop_studio_live` when hosted. Standalone
development uses the development user configured in `global.R`. A fresh local
development schema needs that ID in `omop_studio.users` with role `user`
before saving. Hosted users get an ordinary local account on first sign-in.
