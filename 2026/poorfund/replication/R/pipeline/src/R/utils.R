options(stringsAsFactors = FALSE)

required_packages <- c(
  "digest", "dplyr", "jsonlite", "purrr", "readr", "stringr", "tibble",
  "xml2"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Missing required R packages: ",
    paste(missing_packages, collapse = ", "),
    ". Install them before running the cleaning pipeline.",
    call. = FALSE
  )
}

find_project_root <- function(start = getwd()) {
  current <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(current, "data_quality_handoff_2026-07-11.md")
    if (file.exists(marker)) return(current)
    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Could not find project root from: ", start, call. = FALSE)
    }
    current <- parent
  }
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

read_zip_xml <- function(zip_file, member) {
  con <- unz(zip_file, member, open = "rb")
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  xml2::read_xml(con)
}

zip_members <- function(zip_file) {
  utils::unzip(zip_file, list = TRUE)$Name
}

attr_by_local_name <- function(node, local_name) {
  attrs <- xml2::xml_attrs(node)
  if (!length(attrs)) return(NA_character_)
  attr_names <- sub("^.*:", "", names(attrs))
  hit <- which(attr_names == local_name)
  if (!length(hit)) return(NA_character_)
  unname(attrs[hit[1]])
}

excel_col_to_int <- function(x) {
  x <- toupper(x)
  vapply(strsplit(x, "", fixed = TRUE), function(chars) {
    as.integer(
      sum(match(chars, LETTERS) * 26^rev(seq_along(chars) - 1L))
    )
  }, integer(1))
}

int_to_excel_col <- function(x) {
  vapply(x, function(n) {
    if (is.na(n) || n < 1L) return(NA_character_)
    chars <- character()
    while (n > 0L) {
      n <- n - 1L
      chars <- c(LETTERS[(n %% 26L) + 1L], chars)
      n <- n %/% 26L
    }
    paste0(chars, collapse = "")
  }, character(1))
}

cell_ref_parts <- function(ref) {
  col_letters <- sub("[0-9]+$", "", ref)
  row_number <- suppressWarnings(as.integer(sub("^[A-Z]+", "", toupper(ref))))
  tibble::tibble(
    cell_ref = ref,
    row = row_number,
    col = excel_col_to_int(col_letters),
    col_letter = toupper(col_letters)
  )
}

range_ref_parts <- function(ref) {
  bits <- strsplit(ref, ":", fixed = TRUE)[[1]]
  if (length(bits) == 1L) bits <- rep(bits, 2L)
  p1 <- cell_ref_parts(bits[1])
  p2 <- cell_ref_parts(bits[2])
  tibble::tibble(
    range_ref = ref,
    row_min = min(p1$row, p2$row),
    row_max = max(p1$row, p2$row),
    col_min = min(p1$col, p2$col),
    col_max = max(p1$col, p2$col)
  )
}

load_shared_strings <- function(zip_file) {
  member <- "xl/sharedStrings.xml"
  if (!member %in% zip_members(zip_file)) return(character())
  doc <- read_zip_xml(zip_file, member)
  nodes <- xml2::xml_find_all(doc, ".//*[local-name()='si']")
  vapply(nodes, xml2::xml_text, character(1))
}

decode_cell <- function(cell, shared_strings) {
  type <- attr_by_local_name(cell, "t")
  value_node <- xml2::xml_find_first(cell, "./*[local-name()='v']")
  formula_node <- xml2::xml_find_first(cell, "./*[local-name()='f']")
  formula <- if (inherits(formula_node, "xml_missing")) NA_character_ else xml2::xml_text(formula_node)

  if (identical(type, "inlineStr")) {
    value <- xml2::xml_text(cell)
  } else if (inherits(value_node, "xml_missing")) {
    value <- NA_character_
  } else {
    value <- xml2::xml_text(value_node)
    if (identical(type, "s")) {
      index <- suppressWarnings(as.integer(value))
      value <- if (is.na(index) || index + 1L > length(shared_strings)) {
        NA_character_
      } else {
        shared_strings[index + 1L]
      }
    }
  }

  list(
    raw_value = value,
    cell_type = ifelse(is.na(type), "numeric_or_untyped", type),
    formula = formula,
    style_id = attr_by_local_name(cell, "s")
  )
}

decode_cells_vectorized <- function(cells, shared_strings) {
  if (!length(cells)) {
    return(tibble::tibble(
      cell_ref = character(), row = integer(), col = integer(),
      col_letter = character(), raw_value = character(),
      cell_type = character(), formula = character(), style_id = character()
    ))
  }

  refs <- xml2::xml_attr(cells, "r")
  types <- xml2::xml_attr(cells, "t")
  styles <- xml2::xml_attr(cells, "s")
  value_nodes <- xml2::xml_find_first(cells, "./*[local-name()='v']")
  formula_nodes <- xml2::xml_find_first(cells, "./*[local-name()='f']")
  values <- xml2::xml_text(value_nodes)
  formulas <- xml2::xml_text(formula_nodes)

  shared_index <- which(!is.na(types) & types == "s")
  if (length(shared_index)) {
    indices <- suppressWarnings(as.integer(values[shared_index])) + 1L
    valid <- !is.na(indices) & indices >= 1L & indices <= length(shared_strings)
    replacement <- rep(NA_character_, length(shared_index))
    replacement[valid] <- shared_strings[indices[valid]]
    values[shared_index] <- replacement
  }

  inline_index <- which(!is.na(types) & types == "inlineStr")
  if (length(inline_index)) {
    values[inline_index] <- vapply(cells[inline_index], xml2::xml_text, character(1))
  }

  dplyr::bind_cols(
    cell_ref_parts(refs),
    tibble::tibble(
      raw_value = values,
      cell_type = dplyr::coalesce(types, "numeric_or_untyped"),
      formula = formulas,
      style_id = styles
    )
  ) |>
    dplyr::filter(
      (!is.na(raw_value) & nzchar(raw_value)) |
        (!is.na(formula) & nzchar(formula))
    )
}

read_workbook_sheet_map <- function(zip_file) {
  workbook <- read_zip_xml(zip_file, "xl/workbook.xml")
  relationships <- read_zip_xml(zip_file, "xl/_rels/workbook.xml.rels")
  sheets <- xml2::xml_find_all(workbook, ".//*[local-name()='sheet']")
  rel_nodes <- xml2::xml_find_all(relationships, ".//*[local-name()='Relationship']")
  rel_ids <- vapply(rel_nodes, attr_by_local_name, character(1), local_name = "Id")
  rel_targets <- vapply(rel_nodes, attr_by_local_name, character(1), local_name = "Target")
  rel_lookup <- stats::setNames(rel_targets, rel_ids)

  purrr::map_dfr(seq_along(sheets), function(i) {
    sheet <- sheets[[i]]
    rel_id <- attr_by_local_name(sheet, "id")
    target <- unname(rel_lookup[rel_id])
    xml_member <- if (startsWith(target, "/")) {
      sub("^/", "", target)
    } else {
      paste0("xl/", target)
    }
    sheet_name <- attr_by_local_name(sheet, "name")
    sheet_state <- attr_by_local_name(sheet, "state")
    if (is.na(sheet_state)) sheet_state <- "visible"
    tibble::tibble(
      sheet_index = i,
      sheet_name = sheet_name,
      sheet_state = sheet_state,
      sheet_type = dplyr::case_when(
        grepl("^[0-9]{4}$", sheet_name) ~ "year",
        grepl("index", sheet_name, ignore.case = TRUE) ~ "index",
        TRUE ~ "other"
      ),
      year = if (grepl("^[0-9]{4}$", sheet_name)) as.integer(sheet_name) else NA_integer_,
      xml_member = xml_member
    )
  })
}

normalise_text <- function(x) {
  x <- enc2utf8(x)
  x <- gsub("[[:space:]]+", " ", x)
  trimws(x)
}

collapse_header_path <- function(values) {
  values <- normalise_text(values)
  values <- values[!is.na(values) & nzchar(values)]
  values <- values[!duplicated(values)]
  if (!length(values)) return(NA_character_)
  paste(values, collapse = " | ")
}

parse_historical_number <- function(raw_value) {
  trimmed <- trimws(raw_value)
  numeric_text <- gsub("^`+|`+$", "", trimmed)
  numeric_text <- sub(",$", "", numeric_text)
  numeric_text <- sub("[[:space:]]*\\(\\?\\)$", "", numeric_text)
  numeric_text <- sub("[[:space:]]*\\?$", "", numeric_text)
  numeric_text <- sub("^([0-9]+) Paard$", "\\1", numeric_text, ignore.case = TRUE)
  parsed <- rep(NA_real_, length(trimmed))

  explicit_zero <- tolower(numeric_text) %in% c("nil")
  parsed[explicit_zero] <- 0

  ordinary <- grepl("^-?[0-9]+([.,][0-9]+)?$", numeric_text) & !explicit_zero
  parsed[ordinary] <- suppressWarnings(
    as.numeric(sub(",", ".", numeric_text[ordinary], fixed = TRUE))
  )

  sixteenth_words <- c(
    "1 sixteenth" = 1 / 16,
    "3 sixteenths" = 3 / 16
  )
  word_hit <- tolower(numeric_text) %in% names(sixteenth_words)
  parsed[word_hit] <- unname(sixteenth_words[tolower(numeric_text[word_hit])])
  parsed[tolower(numeric_text) == "halfvaam"] <- 0.5

  comma_fraction <- grepl("^[0-9]+,[0-9]+/[0-9]+$", numeric_text)
  if (any(comma_fraction)) {
    parts <- strsplit(numeric_text[comma_fraction], "[,/]")
    parsed[comma_fraction] <- vapply(
      parts,
      function(x) as.numeric(x[1]) + as.numeric(x[2]) / as.numeric(x[3]),
      numeric(1)
    )
  }

  fractions <- c(
    "¼" = 0.25, "½" = 0.5, "¾" = 0.75,
    "⅛" = 0.125, "⅜" = 0.375, "⅝" = 0.625, "⅞" = 0.875,
    "⅓" = 1 / 3, "⅔" = 2 / 3,
    "⅕" = 1 / 5, "⅖" = 2 / 5, "⅗" = 3 / 5, "⅘" = 4 / 5,
    "⅙" = 1 / 6, "⅚" = 5 / 6,
    "⅐" = 1 / 7, "⅑" = 1 / 9, "⅒" = 1 / 10
  )
  for (symbol in names(fractions)) {
    hit <- grepl(paste0("^[0-9]*[[:space:]]*", symbol, "$"), numeric_text)
    if (!any(hit)) next
    whole_text <- trimws(sub(paste0(symbol, "$"), "", numeric_text[hit]))
    whole <- ifelse(nzchar(whole_text), as.numeric(whole_text), 0)
    parsed[hit] <- whole + unname(fractions[symbol])
  }

  reciprocal_hit <- grepl("^⅟[0-9]+$", trimmed)
  if (any(reciprocal_hit)) {
    denominator <- as.numeric(sub("^⅟", "", trimmed[reciprocal_hit]))
    parsed[reciprocal_hit] <- 1 / denominator
  }

  # The transcription sometimes writes a whole number immediately before the
  # Unicode reciprocal fraction slash (for example, 1 plus one-sixteenth).
  mixed_reciprocal_hit <- grepl("^[0-9]+[[:space:]]*⅟[0-9]+$", numeric_text)
  if (any(mixed_reciprocal_hit)) {
    pieces <- strsplit(numeric_text[mixed_reciprocal_hit], "⅟", fixed = TRUE)
    parsed[mixed_reciprocal_hit] <- vapply(
      pieces,
      function(x) as.numeric(trimws(x[1])) + 1 / as.numeric(x[2]),
      numeric(1)
    )
  }

  parsed
}

classify_historical_numeric_token <- function(raw_value, parsed_value = NULL) {
  trimmed <- trimws(raw_value)
  lower <- tolower(trimmed)
  if (is.null(parsed_value)) parsed_value <- parse_historical_number(raw_value)
  status <- rep("numeric_expected_unparsed", length(trimmed))

  status[!is.na(parsed_value)] <- "numeric_parsed"
  status[lower == "nil"] <- "numeric_parsed_explicit_zero_word"
  status[
    !is.na(parsed_value) & grepl("\\?", lower) & lower != "?"
  ] <- "numeric_parsed_transcription_uncertain"
  status[
    !is.na(parsed_value) & grepl("paard|sixteenth|halfvaam", lower)
  ] <- "numeric_parsed_annotated_source"

  source_marker <-
    !nzchar(lower) |
    lower %in% c("?", "x", ".", "..", "]", "`") |
    grepl("^illegible$", lower) |
    grepl("^no[ .]*(no[.]?s[.]?|nomb[.]?|numbers?)$", lower) |
    grepl("^no further$", lower) |
    grepl("^page .*missing|^page damaged|^columns do not match", lower) |
    grepl("^\\?{2,}[0-9]*$", lower)
  status[source_marker & is.na(parsed_value)] <- "numeric_source_marker_missing"

  ditto <- grepl("^(ditto|do[.]|ditto one farm)$", lower)
  status[ditto & is.na(parsed_value)] <- "numeric_ditto_requires_context"
  lower_bound <- grepl("^[0-9]+[+]$", lower)
  status[lower_bound & is.na(parsed_value)] <- "numeric_lower_bound_unresolved"
  status
}
