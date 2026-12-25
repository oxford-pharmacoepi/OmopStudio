# AGENTS.md

## Project purpose

OmopStudio is an R Shiny application for researcher-managed data sources,
codelists, cohorts and analyses. It is intended to run behind HDS Platform
authentication. The database and file-storage model must support per-user
ownership and authorization.

## Source of truth

- `README.md` describes the current application state.
- `data-dict.yaml` is the draft data contract for application persistence.
- `scripts/createDatabase.R` creates the initial PostgreSQL tables from that
  dictionary.
- The HDS Platform repository's `ARCHITECTURE.md`, `DECISIONS.md`, `ROADMAP.md`,
  `STATUS.md`, and `IT_REQUIREMENTS.md` govern deployment and authentication.

Check these files and existing implementation before changing the data model,
database behavior, or authentication assumptions. Distinguish confirmed
decisions from proposals and assumptions.

## Owner's R preferences

- Prefer R for application logic, data work, repeatable workflows, and routine
  automation whenever practical.
- Match the owner's simple, direct R style. The owner's packages
  [OmopIndices](https://github.com/OHDSI/OmopIndices) and
  [omopgenerics](https://github.com/darwin-eu/omopgenerics) are useful
  references; prefer their established patterns over generic agent-written
  scaffolding.
- Load application packages with `library()` calls together at the top of
  `global.R`. App code in `server.R` and sourced helper files can use those
  attached packages. In standalone scripts, put the needed `library()` calls
  at the top of the script.
- Assume the project's R packages are installed. If a needed package is
  missing, tell the owner which package to install; do not install it silently
  or add elaborate package-discovery code.
- Prefer tidyverse packages and readable pipes for data work. Use concise
  `purrr` patterns such as `map()`, `walk()`, and `set_names()` when they make
  the operation clearer. Keep transformations straightforward and avoid
  nested mapping or generic machinery when a direct expression is enough.
- Load `cli` with `library(cli)` and use `cli_abort()` for explicit R errors.
- Validate user inputs and external data at entry points. Let internal
  functions rely on established input contracts.
- Keep scripts as ordinary top-level R scripts. Do not add a `main()` wrapper,
  configuration framework, or defensive validation layer unless the task
  clearly needs it.
- Follow the naming style already used in the surrounding code. Do not rename
  existing functions or rewrite working code just to enforce a uniform naming
  preference.
- Prefer existing packages and explain the reason before adding a dependency.

## Database and security rules

- Keep database credentials out of source files and version control.
- Use DBI and the project's existing PostgreSQL driver. Quote SQL identifiers
  and values safely; never build SQL from untrusted input.
- Scope every data read and write to the authenticated user's trusted HDS
  identity. Do not trust a browser-supplied username or ID for authorization.
- The HDS identity claim and its production stability must be confirmed before
  using real research data.
- Keep uploaded or generated files in an approved managed location and store
  references in the database. Do not expose host-specific paths or credentials.
- Make database creation and migration behavior explicit and safe to rerun.
- Do not execute destructive database, filesystem, or deployment actions
  without explaining them first.

## Working method

1. Read relevant project documentation and inspect the existing implementation.
2. Check changes against the data dictionary and HDS architecture decisions.
3. Implement the smallest coherent change in the project's established style.
4. Verify focused behavior and state clearly what was verified.
5. Update the data dictionary and documentation when the model or behavior
   changes.

Do not silently redesign the architecture, introduce dependencies without
reason, commit secrets, or leave authorization assumptions undocumented.
