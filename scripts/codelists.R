# Codelist import and concept-ID helpers.
import_codelist <- function(path, filename, vocabulary) {
  # to respect naming
  pth <- file.path(tempdir(), uniqueId())
  file <- file.path(pth, filename)
  dir.create(path = pth)
  file.copy(from = path, to = file)

  # import concepts
  x <- importConceptSetExpression(path = file) |>
    # needed because CodelistGenerator::asCodelistWithDetails.concept_set_expression
    # does not exist yet
    asCodelist() |>
    asCodelistWithDetails(cdm = vocabulary)

  # delete temporary file
  unlink(x = pth, recursive = TRUE)

  return(x)
}

codelist_vocabulary <- function() {
  cdmFromCon(
    con = con,
    cdmSchema = "vocabulary_delphi",
    writeSchema = schema,
    writePrefix = "vocab_",
    .softValidation = TRUE
  )
}

read_codelist_upload <- function(path, filename) {
  vocabulary <- codelist_vocabulary()
  filename <- basename(filename)

  # read all codelist
  map2(path, filename, \(path, filename) import_codelist(path, filename, vocabulary)) |>
    bind()
}

codelist_concept_ids <- function(ids) {
  integers <- suppressWarnings(as.integer(ids))
  if (!length(ids) || anyNA(integers) || any(integers <= 0L) || !all(grepl("^[0-9]+$", ids))) {
    cli_abort("Enter positive whole-number OMOP concept IDs.")
  }
  integers
}

parse_codelist_ids <- function(text) {
  if (!is_string(text) || !nzchar(trimws(text))) cli_abort("Enter the concept IDs.")
  ids <- trimws(strsplit(text, "[,[:space:]]+")[[1L]])
  sort(unique(codelist_concept_ids(ids[nzchar(ids)])))
}

edit_codelist_codes <- function(codes, text) {
  if (identical(text, paste(codes$concept_id, collapse = "\n"))) return(codes)
  ids <- parse_codelist_ids(text)
  added <- setdiff(ids, codes$concept_id)
  codes <- filter(codes, .data$concept_id %in% .env$ids)
  if (length(added)) {
    details <- asCodelistWithDetails(newCodelist(list(codes = added)), cdm = codelist_vocabulary())[[1L]]
    missing <- setdiff(added, details$concept_id[!is.na(details$concept_name)])
    if (length(missing)) cli_abort("These concept IDs are unavailable in the vocabulary: {missing}.")
    codes <- bind_rows(codes, details)
  }
  arrange(codes, .data$concept_id)
}
