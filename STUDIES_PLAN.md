# OmopStudio Studies

## Confirmed workflow

A researcher starts a study and assembles its statistical analysis plan in the
Studies workspace. Each study contains its own editable definitions.

| Component | Add to a study |
| --- | --- |
| Data sources | Copy from the library, import JSON, or create in the study. |
| Codelists | Copy from the library, import JSON, or create in the study. |
| Cohorts | Copy from the library, import JSON, or create in the study. |
| Data source modifications | Create in the study. |
| Analyses | Create in the study. |

Adding a library item copies its full definition at that point in time. Later
edits in the study and in the library are independent. Creating or importing an
item inside a study saves that item only as part of the study. The Studies list
supports importing, copying, exporting, and sharing whole studies.

## Proposed editor and storage

- Open **New study** from the Studies list. Use the OmopSap study metadata
  fields and give data sources, codelists, cohorts, modifications, and analyses
  their own sections. Reuse the OmopStudio data source and cohort forms in the
  study context. The codelist editor accepts OMOP concept IDs and preserves
  imported concept set rules. Modification and analysis fields come from the
  installed OmopSap schema. Saves preserve modification and inclusion order.
- Use one owner-scoped `study` element and a current OmopSap JSON revision in
  the existing private storage. Keep the application element ID separate from
  the SAP's study ID. The initializer migrates the element and counter tables
  and keeps study visibility private. Named study grants use the existing
  permissions table.
- Import and export the complete plan with `OmopSap::importSap()` and
  `OmopSap::exportSap()`. Import opens a private draft for review. Copy gives
  the current user an independent private draft with the full plan contents and
  its own element ID on save. Ownership and grants stay in OmopStudio.
- Resolve references within the study. When a cohort is added, show which
  codelists or target cohorts it needs and let the researcher confirm each
  match. Researchers can copy readable dependencies into the study and select
  them when editing the cohort. Library copy and JSON import can apply several
  components of one type together. Cohort batches can reference target cohorts
  selected in the same batch. Require unique
  data source acronyms and unique names within each named collection. A rename
  updates all dependent fields in the same save. When removing a referenced
  component, show its dependants and ask for a replacement or removal of the
  dependent references. Review uses `OmopSap::checkSap()` and checks for
  circular target cohorts before enabling PDF and JSON export.
- Study owners can grant **Can view** or **Can edit** access to named HDS
  users and can change or revoke grants. A share gives access to the study
  and its embedded definitions. Ownership is required to manage access, copy,
  or download the study.

## Implementation order

1. Private study storage and the Studies list are deployed to local HDS.
   The first editor covers study details and shows the number of items in each
   imported or copied component collection.
2. The local HDS release includes the three component editors and their
   library and JSON import paths. Cohort import and library copy require the
   researcher to select the target cohort or codelist within the study.
3. The local HDS release includes schema-driven modification and analysis
   editors, controls to reorder modifications, and an HTML Review section
   with validated PDF and OmopSap JSON exports.
4. Named, owner-managed study sharing and batch component selection are
   deployed to local HDS. The signed-in HDS workflow remains to be verified
   with separate synthetic users.

## Reference and verification

The local copy of OmopSap `update_shiny` at `e1589e0` informed the editor
sections, schema-driven forms, ordered modifications, rename handling, and
Review section. OmopStudio's installed OmopSap exposes `sapTypeInfo()` and
the reference branch uses `sapSchemaInfo()`. Reuse the pattern in the existing
cohort editor for reading the available schema API. [OmopSap Shiny reference](https://github.com/oxford-pharmacoepi/OmopSap/tree/update_shiny/inst/app)

A synthetic SAP with all five component types round-tripped through both the
installed OmopSap and the reference branch under SAP schema `0.1.0`. The
installed package also preserved the order of two modifications and reported
an intentionally missing codelist via `checkSap()`.

Chrome verified new, save, reopen, independent copy, invalid JSON feedback,
and a lossless import and download of the synthetic plan. Disposable
PostgreSQL checks covered a fresh schema, two consecutive migrations of an
existing schema, owner access, stale edits, and preservation of the previous
revision when a commit fails. The deployed Studies controls and HDS sign-in
gate passed live checks. The signed-in Studies workflow remains to be tested.

Chrome verified all nine ways to add components, cohort inclusion criteria,
reference updates on rename, guarded removal, save, reopen, and export. The
exported SAP passed `checkSap()`. Synthetic PostgreSQL records and library
file checksums confirmed that study saves left the library intact.

R checks round-tripped both modification types and all five analysis types
with study-local references. Chrome verified creating, editing, and moving
modifications, creating and editing analyses, and reopening and exporting the
saved draft with the chosen modification order and analysis parameters.

Chrome verified HTML Review from saved and unsaved drafts and downloaded both
export formats. Missing and circular references blocked both exports. Visual
inspection checked all PDF pages, and text extraction confirmed section order,
page numbers, and accented and Chinese text.

Chrome verified view and edit grants, a collaborator save, a role downgrade,
and revocation of open shared studies across four synthetic users. Disposable
PostgreSQL checks verified the repeatable migration, denied stale saves, and
denied an edit that was waiting behind a revocation.

Chrome verified adding four data sources and three codelists from the
library, selecting items across multiple JSON files, and confirming targets
within a cohort batch. Invalid uploads, duplicate names, and circular target
cohorts left the study unchanged. The saved and reopened plan passed OmopSap
validation after export, and the library files matched their original checksums.
