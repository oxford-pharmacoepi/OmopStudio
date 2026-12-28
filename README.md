# OmopStudio

OmopStudio is the Shiny application for managing researcher-owned data
sources, codelists, cohorts and studies. It is a separate application from the
OmopSap R package. The HDS platform serves the local pilot at `/omopstudio/`.

## Current starting point

The Shiny app uses `bslib::page_navbar()` with a home page, navigation for the
four work areas, and an icon on each home card. A source review found that the
Home card click handler constructs
a selector containing escaped quote characters; a synthetic selector check did
not match the navigation tabs. Use the navbar links while browser verification
and a fix are pending. The Data sources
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

The Codelists tab can import multiple CSV and JSON files at once using the
formats supported by `omopgenerics::importConceptSetExpression()`. Imports
resolve expression rules and rebuild concept details from the configured
Delphi vocabulary. **Save** gives each named codelist its own
private element under its codelist name, with a separate ID and
`codelist_with_details` JSON file in `storage/codelist/`. Use **Edit** to
rename a saved codelist or change its concept IDs. The app preserves the
details of retained concepts and looks up new IDs in the Delphi vocabulary.
Readable codelists can be copied under a new ID. Owners can delete them.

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
internet access. Production identity
mapping, database-level enforcement and isolation remain to be confirmed
before connecting research data.

### Share a library item

Under **Owned by me**, use **Share** on a data source, cohort, or codelist.
Select an HDS user, choose **Can view** or **Can edit**, and select **Save access**.
Users appear after they first sign in to OmopStudio. The recipient can open
**View** in the corresponding shared group. Edit access also lets them save
changes to the same library item. Readable items can be copied and, where
available, exported. Owners manage named access, visibility, and deletion.

Select the user again to change their grant, or choose **Revoke** beside their
name. Public visibility can still grant access. Cohort grants cover the saved
definition. Share any referenced library cohorts or codelists separately.

Cohort JSON lives in `storage/cohort/` and uses the OmopSap cohort component
format. Codelist and target cohort selections use OmopSap names from readable
elements. Saved or imported names that are missing or ambiguous in the current
workspace are shown as unavailable. Select an available name in the cohort form
to update a reference. Cohort execution against a CDM is a separate workflow.

## Studies drafts

Open **Studies** from the navbar. **New study** starts a private draft with
fields for the SAP ID, title, authors, version, and description. **Import**
opens an OmopSap study JSON as a new draft and shows the counts of its existing
components. **Save draft** adds it to your Studies list. Use the row actions
to reopen a study, copy it into an independent draft, or open its review for
export. A copy keeps the SAP ID and component definitions and adds
`(copy)` to its title. The SAP ID is editable and the app assigns a new
OmopStudio element ID on save.

Saved studies remain private and support named grants. Imported and copied
plans keep their data sources, codelists, cohorts, modifications, and analyses
inside the plan.

### Study components

Each **Data sources**, **Codelists**, and **Cohorts** section offers **Copy
from library**, **Import JSON**, and **Create**. Select one or more readable
library items, or upload one or more component exports or OmopSap plans and
choose the items you want. Choose **Continue** to review the selection. A
single item opens its editor. For multiple items, check the list and choose
**Add to draft**. A batch with duplicate names or data source acronyms is
rejected as a whole. You can add a conflicting item individually to rename it.

Use **Apply to draft** to add or edit a component, then **Save draft** to
persist the study. The study keeps its own copy. Its edits leave the library
entry intact, and later library edits leave the study copy intact. Create
codelists by entering OMOP concept IDs. Imported concept set expressions keep
their descendants, mapping, and exclusion flags.

Choose each copied or imported cohort's target cohort or codelist within the
study. The form shows the original reference to help you choose. A cohort
batch can include its target cohorts. Add referenced codelists to the study
before bringing in the cohorts that use them. Renaming an item updates its
study references.
Resolve any references to an item before removing it. See the
[Studies plan](STUDIES_PLAN.md) for the remaining workflow.

### Data source modifications and analyses

Use **Create** or **Edit** in either section to choose an OmopSap type and
fill in its fields. The data source and cohort selectors draw from the study.
Leaving the data source selection empty applies the item to all study data
sources. Use **Move up** and **Move down** to set the order of modifications.
**Save draft** preserves that order and the analysis settings in the OmopSap
JSON.

### Review and export a study

Select **Review** from a draft to see the current plan, including applied
component edits and unsaved study details. The **Review** action in the Studies
list opens the saved plan. The HTML review includes study details, data sources,
ordered modifications, codelists, cohorts with their inclusion criteria, and
analyses. Expand a codelist to see its full contents.

Review reports missing data source, cohort, and codelist references and
circular target cohort references. Once the checks pass, study owners can use
**Download PDF** and **Download JSON**. Drafts can still be saved while
references are unresolved. PDF export prints the review with Chrome or Chromium
on the app host. JSON export uses OmopSap's native format and can be imported
back into Studies.

### Share a study

From **My studies**, select **Share**, choose an HDS user, then select **Can
view** or **Can edit** and choose **Save access**. Users appear in the picker
after they first sign in to OmopStudio. Recipients find the study under
**Shared with me**. Viewers can read the full Review, including embedded study
components. Editors can also save changes to the original study. Owners
manage access, copies, and downloads.

To change a grant, select that user again and save the new access level. To
remove a grant, choose **Revoke** beside the user. Server requests use the
current grant, and OmopStudio closes an open shared study within a few seconds
of revocation. When an editor becomes a viewer, their open draft returns to
the saved Review.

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
The sign-out link ends the HDS browser session. Whether already-open Shiny
sessions are revoked has not been verified. The local pilot is for synthetic data.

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
Run `source("scripts/createDatabase.R")` once to migrate an existing
development schema for Studies. It preserves existing records and counters.
