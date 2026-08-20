library(dplyr)

# for some reason Chatty G loves to mess around with paths and roots..
# it's ok sir! I'll behave and run this script from the right place!
data_path <- function(filename) file.path("data", filename)

# Read a CSV without altering source column names, then verify its required schema.
read_analysis_set <- function(filename, required_columns) {
  path <- data_path(filename)
  if (!file.exists(path)) stop("Missing input file: ", path, call. = FALSE)

  data <- utils::read.csv(
    path,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = c("", "NA")
  )
  blank_names <- which(is.na(names(data)) | names(data) == "")
  names(data)[blank_names] <- paste0("unnamed_", seq_along(blank_names))
  names(data) <- make.unique(names(data))
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns)) {
    stop(
      filename, " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  data
}

# Treat blank and literal "null" publication identifiers as missing join keys.
clean_pubmed_id <- function(values) {
  values <- trimws(as.character(values))
  values[is.na(values) | values == "" | tolower(values) == "null"] <- NA_character_
  values
}

# Identify author fields that contain no usable citation text.
is_missing_text <- function(values) {
  values <- trimws(as.character(values))
  is.na(values) | values == "" | tolower(values) == "null"
}

# Fill only missing K13 author fields when a populated PubMed lookup is available.
fill_missing_authors_from_pubmed <- function(data, lookup) {
  data |>
    dplyr::left_join(
      lookup |>
        dplyr::rename(PubMed_Authors = Authors),
      by = "PubMedID"
    ) |>
    dplyr::mutate(
      Authors = dplyr::if_else(
        !is.na(PubMedID) & is_missing_text(Authors),
        PubMed_Authors,
        as.character(Authors)
      )
    ) |>
    dplyr::select(-PubMed_Authors)
}

# Convert an author field to a compact first-author citation.  The source data
# contain several export formats: comma/semicolon-delimited lists, lists where
# each author is separated by a full stop, and (occasionally) a surname and
# given name split across two full-stop-delimited fields.  Do not split on
# every full stop: titles and DOI/URL text can follow an author list.
format_first_author_one <- function(author) {
  author <- trimws(author)
  if (is.na(author) || author == "" || tolower(author) == "null") {
    return(NA_character_)
  }

  # These are source descriptors or complete collaboration names, rather than
  # author lists that should be shortened with "et al.".
  if (grepl("unpublished", author, ignore.case = TRUE, perl = TRUE)) {
    return("Unpublished")
  }
  unchanged_authors <- c(
    "Programme National de Lutte Contre le Paludisme",
    "WHO",
    "Personal communications with Madagascar NMCP",
    "Jaishree Raman and E8",
    "Malawi NMCP",
    "Raman J and E8"
  )
  if (tolower(author) %in% tolower(unchanged_authors)) {
    return(author)
  }

  author <- sub(
    "([[:space:]]+et al[.]?)+[[:space:]]*$", "", author,
    ignore.case = TRUE, perl = TRUE
  )

  # The reliable citation delimiters take precedence over the heuristics below.
  if (grepl("[,;]", author, perl = TRUE)) {
    first_author <- trimws(sub("[,;].*$", "", author, perl = TRUE))
  } else {
    pieces <- trimws(strsplit(author, "[.]\\s+", perl = TRUE)[[1]])
    pieces <- pieces[nzchar(pieces)]

    if (length(pieces) == 0L) {
      first_author <- author
    } else if (length(pieces) == 1L) {
      first_author <- pieces[[1L]]
    } else if (grepl("(^|[[:space:]])[[:upper:]][.]?$", pieces[[1L]], perl = TRUE) &&
               length(strsplit(pieces[[2L]], "[[:space:]]+", perl = TRUE)[[1L]]) == 1L) {
      # A middle initial can look like an author separator after splitting on
      # full stops: "Melissa D. Conrad".
      first_author <- paste0(pieces[[1L]], ". ", pieces[[2L]])
    } else if (grepl("\\band\\b", pieces[[2L]], ignore.case = TRUE, perl = TRUE) &&
               !grepl("\\b(available|doi|http|https|detection|mutation|mutations|across)\\b",
                      pieces[[2L]], ignore.case = TRUE, perl = TRUE)) {
      # E.g. "Akala. Hoseah and Opot. Benjamin and Juma." is a flattened
      # surname/given-name list; the first author is "Akala Hoseah".
      first_author <- paste(pieces[[1L]], trimws(sub("\\band\\b.*$", "", pieces[[2L]],
                                                     ignore.case = TRUE, perl = TRUE)),
                           sep = " ")
    } else {
      # A full name followed by another full-stop-delimited author is the
      # common long-list form (e.g. "Pedro Rafael Dimbu. Roberta Horth.").
      first_author <- pieces[[1L]]
    }
  }

  first_author <- trimws(gsub("\\s+", " ", first_author, perl = TRUE))
  if (is.na(first_author) || first_author == "") NA_character_
  else paste0(first_author, " et al.")
}

format_first_author <- function(authors) {
  vapply(as.character(authors), format_first_author_one, character(1L))
}

# Collapse publication metadata into a deterministic semicolon-delimited field.
collapse_unique_values <- function(values) {
  values <- trimws(as.character(values))
  values <- values[!is.na(values) & values != "" & tolower(values) != "null"]
  values <- unique(values)
  if (length(values)) paste(values, collapse = "; ") else NA_character_
}

# Retain one formatted author entry per publication represented in a site group.
collapse_study_authors <- function(authors, pubmed_ids) {
  authors <- trimws(as.character(authors))
  pubmed_ids <- clean_pubmed_id(pubmed_ids)
  usable <- !is.na(authors) & authors != "" & tolower(authors) != "null"
  if (!any(usable)) return(NA_character_)

  authors <- authors[usable]
  pubmed_ids <- pubmed_ids[usable]
  publication_key <- ifelse(
    is.na(pubmed_ids), paste0("missing|", authors), paste0("pubmed|", pubmed_ids)
  )
  paste(authors[!duplicated(publication_key)], collapse = "; ")
}

# Return the first usable value in a group while preserving a missing value if none exist.
first_non_missing <- function(values) {
  usable <- values[!is.na(values) & trimws(as.character(values)) != ""]
  if (length(usable)) usable[[1]] else NA_character_
}

# Sum or maximise count fields without turning an entirely missing group into zero.
sum_if_present <- function(values) {
  if (all(is.na(values))) NA_real_ else sum(values, na.rm = TRUE)
}

max_if_present <- function(values) {
  if (all(is.na(values))) NA_real_ else max(values, na.rm = TRUE)
}

# Read the complete MOLDM export and retain one row for each unique publication.
message("Reading unique MOLDM articles...")
moldm_articles <- read_analysis_set(
  "moldm_data_15062026.csv",
  c("Title", "Journal", "Authors", "Year Published", "PubMedID", "uniq_id_publication")
) |>
  dplyr::select(
    Title, Journal, Authors, `Year Published`, PubMedID, uniq_id_publication
  ) |>
  dplyr::mutate(
    uniq_id_publication = as.character(uniq_id_publication),
    PubMedID = clean_pubmed_id(PubMedID)
  ) |>
  dplyr::distinct()

if (anyDuplicated(moldm_articles$uniq_id_publication)) {
  stop("MOLDM article metadata contains duplicate uniq_id_publication values.", call. = FALSE)
}

# if (anyDuplicated(moldm_articles$PubMedID)) {
#   stop("MOLDM article metadata contains duplicate PubMedID values.", call. = FALSE)
# }

# Add publication metadata from the tidied K13 dataset to cover newer articles.
marcse_articles <- read_analysis_set(
  "tidied_k13_dashboard_data.csv",
  c("PubMedID", "Authors")
) |>
  dplyr::transmute(
    PubMedID = clean_pubmed_id(PubMedID),
    Authors = as.character(Authors),
    source_priority = 2L,
    source_order = dplyr::row_number()
  ) |>
  dplyr::filter(!is.na(PubMedID))

# Build one deterministic metadata row per PubMed ID across both article sources.
# Prefer populated authors, then retain the original MOLDM value where both exist.
pubmed_article_lookup <- dplyr::bind_rows(
  moldm_articles |>
    dplyr::transmute(
      PubMedID,
      Authors,
      source_priority = 1L,
      source_order = dplyr::row_number()
    ),
  marcse_articles
) |>
  dplyr::filter(!is.na(PubMedID)) |>
  dplyr::mutate(author_missing = is_missing_text(Authors)) |>
  dplyr::arrange(PubMedID, author_missing, source_priority, source_order) |>
  dplyr::distinct(PubMedID, .keep_all = TRUE) |>
  dplyr::select(PubMedID, Authors)

# Link crt76 analysis rows to publication metadata using the public publication ID.
message("Linking crt76 analysis data...")
crt76 <- read_analysis_set(
  "moldm_crt76.csv",
  c("Longitude", "Latitude", "year", "Present", "Tested", "uniq_id_publication")
) |>
  dplyr::mutate(
    uniq_id_publication = as.character(uniq_id_publication),
    model = "crt76",
    Marker = "K76T",
    Marker_details = NA_character_
  ) |>
  dplyr::left_join(
    moldm_articles |>
      dplyr::select(uniq_id_publication, Authors, PubMedID),
    by = "uniq_id_publication"
  ) |>
  dplyr::mutate(Authors = format_first_author(Authors))

# Link all three pfmdr loci to publication metadata using PubMed ID.
message("Linking pfmdr analysis data...")
pfmdr <- read_analysis_set(
  "pfmdr_single_locus.csv",
  c("Longitude", "Latitude", "year", "Present", "Tested", "PubMedID", "loc")
) |>
  dplyr::mutate(
    PubMedID = clean_pubmed_id(PubMedID),
    Marker = as.character(loc),
    model = dplyr::recode(
      Marker,
      N86Y = "mdr1_86",
      Y184F = "mdr1_184",
      D1246Y = "mdr1_1246"
    ),
    Marker_details = NA_character_
  ) |>
  dplyr::left_join(pubmed_article_lookup, by = "PubMedID") |>
  dplyr::mutate(Authors = format_first_author(Authors))

# Recreate the aggregate K13 analysis set while keeping one record per sampled site.
message("Preparing aggregate K13 analysis data...")
k13_source <- read_analysis_set(
  "moldm_marcse_with_markers.csv",
  c(
    "Longitude", "Latitude", "year", "Marker", "Authors", "PubMedID",
    "mutant", "Present", "Tested"
  )
) |>
  dplyr::mutate(
    PubMedID = clean_pubmed_id(PubMedID)
  ) |>
  fill_missing_authors_from_pubmed(pubmed_article_lookup) |>
  dplyr::mutate(Authors = format_first_author(Authors)) |>
  dplyr::filter(mutant | Marker == "wildtype")

k13_mutants <- k13_source |>
  dplyr::filter(mutant, Present > 0)

k13_wildtypes <- k13_source |>
  dplyr::filter(Marker == "wildtype") |>
  dplyr::anti_join(
    k13_mutants |>
      dplyr::distinct(Longitude, Latitude, year, PubMedID),
    by = c("Longitude", "Latitude", "year", "PubMedID")
  ) |>
  dplyr::mutate(
    Marker = "Any WHO-listed",
    Present = 0
  )


k13_all <- dplyr::bind_rows(k13_mutants, k13_wildtypes) |>
  # First, consolidate repeated rows for the same marker,
  dplyr::group_by(Longitude, Latitude, year, PubMedID, Marker) |>
  dplyr::summarise(
    Present = sum_if_present(Present),
    Tested = max_if_present(Tested),
    Authors = first_non_missing(Authors),
    .groups = "drop"
  ) |>
  dplyr::arrange(Longitude, Latitude, year, PubMedID, Marker) |>
  dplyr::mutate(
    Marker_detail = paste0(Marker, " - Present: ", Present, "; Tested: ", Tested)
  ) |>
  # Second, calculate site-level totals.
  dplyr::group_by(Longitude, Latitude, year) |>
  dplyr::summarise(
    model = "k13_all",
    Marker = paste(unique(Marker), collapse = "; "),
    Present = sum_if_present(Present),
    Tested = max_if_present(Tested),
    Authors = collapse_study_authors(Authors, PubMedID),
    PubMedID = collapse_unique_values(PubMedID),
    Marker_details = paste(unique(Marker_detail), collapse = " | "),
    .groups = "drop"
  )

# K13 SNP filenames
k13_snp_files <- c(
  A675V = "moldm_marcse_k13snp_A675V.csv",
  C469Y = "moldm_marcse_k13snp_C469Y.csv",
  P441L = "moldm_marcse_k13snp_P441L.csv",
  R561H = "moldm_marcse_k13snp_R561H.csv",
  R622I = "moldm_marcse_k13snp_R622I.csv"
)

# Read each K13 SNP analysis set directly because it already contains
# article metadata.
k13_snps <- lapply(names(k13_snp_files), function(marker) {
  read_analysis_set(
    k13_snp_files[[marker]],
    c("Longitude", "Latitude", "year", "Present", "Tested", "Authors", "PubMedID")
  ) |>
    dplyr::mutate(
      PubMedID = clean_pubmed_id(PubMedID)
    ) |>
    fill_missing_authors_from_pubmed(pubmed_article_lookup) |>
    dplyr::mutate(
      Authors = format_first_author(Authors),
      model = paste0("k13_", marker),
      Marker = marker,
      Marker_details = NA_character_
    )
})

# Combine every analysis set, calculate prevalence, and shorten author lists.
message("Combining and formatting analysis metadata...")
analysis_sets <- c(list(crt76, pfmdr, k13_all), k13_snps)
analysis_sets <- lapply(analysis_sets, function(data) {
  dplyr::select(
    data, Longitude, Latitude, year, model, Marker, Present, Tested,
    Authors, PubMedID, Marker_details
  )
})

moldm_reorged <- dplyr::bind_rows(analysis_sets) |>
  dplyr::mutate(
    Prevalence = dplyr::if_else(
      !is.na(Tested) & Tested > 0,
      as.numeric(Present) / as.numeric(Tested),
      NA_real_
    ),
    PubMedID = clean_pubmed_id(PubMedID)
  ) |>
  dplyr::select(
    Longitude, Latitude, year, model, Marker, Present, Tested, Prevalence,
    Authors, PubMedID, Marker_details
  )

# Validate model coverage, point coordinates, ratios, and aggregate-site uniqueness.
expected_models <- c(
  "k13_all", "k13_A675V", "k13_C469Y", "k13_P441L", "k13_R561H",
  "k13_R622I", "crt76", "mdr1_86", "mdr1_184", "mdr1_1246"
)
if (!setequal(unique(moldm_reorged$model), expected_models)) {
  stop("The reorganised data do not contain exactly the ten expected model IDs.", call. = FALSE)
}
if (anyNA(moldm_reorged[c("year", "model")])) {
  stop("The reorganised data contain missing years or model IDs.", call. = FALSE)
}
missing_coordinates <- is.na(moldm_reorged$Longitude) | is.na(moldm_reorged$Latitude)
if (any(missing_coordinates)) {
  message(sprintf(
    "Retaining %d source records with missing coordinates; the dashboard must not map them.",
    sum(missing_coordinates)
  ))
}
valid_tested <- !is.na(moldm_reorged$Tested) & moldm_reorged$Tested > 0
expected_prevalence <- moldm_reorged$Present[valid_tested] / moldm_reorged$Tested[valid_tested]
if (any(abs(moldm_reorged$Prevalence[valid_tested] - expected_prevalence) > 1e-12, na.rm = TRUE)) {
  stop("At least one prevalence does not equal Present / Tested.", call. = FALSE)
}
k13_site_key <- with(
  moldm_reorged[moldm_reorged$model == "k13_all", ],
  paste(Longitude, Latitude, year, sep = "|")
)
if (anyDuplicated(k13_site_key)) {
  stop("Aggregate K13 data contain duplicate site/year records.", call. = FALSE)
}

# Write atomically so a failed run cannot leave a partial output CSV.
output_path <- data_path("moldm_reorged.csv")
temporary_path <- tempfile("moldm_reorged_", tmpdir = dirname(output_path), fileext = ".csv")
on.exit(if (file.exists(temporary_path)) unlink(temporary_path), add = TRUE)
utils::write.csv(moldm_reorged, temporary_path, row.names = FALSE, na = "")
if (!file.rename(temporary_path, output_path)) {
  stop("Could not replace output file: ", output_path, call. = FALSE)
}

message(sprintf("Wrote %s rows to %s", nrow(moldm_reorged), output_path))
