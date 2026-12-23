# OmopStudio

OmopStudio is the Shiny application for managing researcher-owned data
sources, codelists, cohorts and studies. It is a separate application from the
OmopSap R package. The HDS platform is intended to deploy OmopStudio at
`/omopstudio/` after its per-user authorisation and persistence model is ready.

## Current starting point

The Shiny app uses `bslib::page_navbar()` with a home page, navigation for the
four work areas, and a compact home card for each area. The current sections
are interface placeholders; they do not yet read or write research data. The
Data sources panel shows illustrative rows using OmopSap's `name` and `id`
fields. Its action buttons are visual placeholders and are not connected to
storage yet.

The header reads the signed-in display name from the HDS landing page's
same-origin `/api/profile` endpoint and links to the shared sign-out route.
Authentication is expected to be enforced by the HDS reverse proxy. The app
does not collect or handle passwords.

## Development

Open `OmopStudio.Rproj` in RStudio and run:

```r
shiny::runApp()
```

The app currently loads `OmopSap` as its domain package. No user-specific data
access has been implemented yet. Before connecting real data, define how the
authenticated identity is mapped to a stable user ID, how every read and write
is scoped to that owner, and how database permissions prevent cross-user
access. Do not use a browser-supplied username as an authorization credential.
