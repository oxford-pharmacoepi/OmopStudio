# OmopStudio

OmopStudio is the Shiny application for managing researcher-owned data
sources, codelists, cohorts and studies. It is a separate application from the
OmopSap R package. The HDS platform is intended to deploy OmopStudio at
`/omopstudio/` after its per-user authorisation and persistence model is ready.

## Current starting point

The Shiny app uses `bslib::page_navbar()` with a home page, navigation for the
four work areas, and a compact home card for each area. The current sections
for codelists, cohorts and studies are interface placeholders. The Data sources
panel lists display names in the form `Database name (acronym)` in owned,
shared and public groups. **New data source** opens a page with the 17 fields in
`data_source_schema`, grouped into Administrative details, Data collection
and OMOP standardisation. The form marks the data source name and acronym as
compulsory. **Save** creates the OmopSap data source, stores its JSON under
`storage/data_source/`, and adds a private row to `elements` under the
development user. A successful save returns to the updated listing.
**Back to data sources** returns without saving. Editing existing sources
still needs to use the current storage model.

The header reads the signed-in display name from the HDS landing page's
same-origin `/api/profile` endpoint and links to the shared sign-out route.
Authentication is expected to be enforced by the HDS reverse proxy. The app
does not collect or handle passwords.

## Development

Open `OmopStudio.Rproj` in RStudio and run:

```r
shiny::runApp()
```

The app loads `OmopSap` as its domain package and connects to the local
`omop_studio` PostgreSQL database. The prototype uses the development user
configured in `global.R` for synthetic data. A fresh local database needs
that ID in `omop_studio.users` with role `user` before saving. Before
connecting real data, define how the authenticated identity maps to a stable
user ID, how each read and write is scoped to that owner, and how database
permissions prevent cross-user access.
