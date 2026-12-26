# OmopStudio

OmopStudio is the Shiny application for managing researcher-owned data
sources, codelists, cohorts and studies. It is a separate application from the
OmopSap R package. The HDS platform is intended to deploy OmopStudio at
`/omopstudio/` after its per-user authorisation and persistence model is ready.

## Current starting point

The Shiny app uses `bslib::page_navbar()` with a home page, navigation for the
four work areas, and an icon on each home card. Cohorts and studies are
interface placeholders. The Data sources
panel lists display names in the form `Database name (acronym)` in owned,
shared and public groups. **New data source** opens a page with the 17 fields in
`data_source_schema`, grouped into Administrative details, Data collection
and OMOP standardisation. The form marks the data source name and acronym as
compulsory. **Visibility** defaults to Private for new sources and copies.
Owners can select Public read or Public write, and the list shows a lock, eye
or pen beside each name. **Save** creates the OmopSap data source, stores its
JSON under `storage/data_source/`, and adds a row to `elements` under the
development user. The pencil opens the same form with the saved values and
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

The header reads the signed-in display name from the HDS landing page's
same-origin `/api/profile` endpoint and links to the shared sign-out route.
Authentication is expected to be enforced by the HDS reverse proxy. The app
does not collect or handle passwords.

## Development

Open `OmopStudio.Rproj` in RStudio and run:

```r
shiny::runApp()
```

The app uses `OmopSap` for data sources and `omopgenerics` and
`CodelistGenerator` for codelists. Codelist conversion reads the configured
CDM vocabulary and uses scratch tables in the local `omop_studio` PostgreSQL
schema. The prototype uses the development user
configured in `global.R` for synthetic data. A fresh local database needs
that ID in `omop_studio.users` with role `user` before saving. Before
connecting real data, define how the authenticated identity maps to a stable
user ID, how each read and write is scoped to that owner, and how database
permissions prevent cross-user access.
