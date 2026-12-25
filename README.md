# OmopStudio

OmopStudio is the Shiny application for managing researcher-owned data
sources, codelists, cohorts and studies. It is a separate application from the
OmopSap R package. The HDS platform is intended to deploy OmopStudio at
`/omopstudio/` after its per-user authorisation and persistence model is ready.

## Current starting point

The Shiny app uses `bslib::page_navbar()` with a home page, navigation for the
four work areas, and a compact home card for each area. The current sections
for codelists, cohorts and studies are interface placeholders. The Data sources
panel lists names and IDs from PostgreSQL's `elements` table in owned, shared
and public groups. **New data source** opens a page with the 17 fields in
`data_source_schema`, grouped into Administrative details, Data collection
and OMOP standardisation. The form marks the data source name and acronym as
compulsory. **Back to data sources** returns to the listing.
Saving a new source and editing existing sources still need to be wired to
the current element and file-storage model.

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
`omop_studio` PostgreSQL database. The prototype uses a fixed development user
to group data sources. Before connecting real data, define how the
authenticated identity is mapped to a stable user ID, how every read and write
is scoped to that owner, and how database permissions prevent cross-user access.
