# Shared helpers for Wordbank → Redivis import.

suppressPackageStartupMessages({
  library(tidyverse)
})

is_blank_cell <- function(x) {
  is.na(x) | str_trim(as.character(x)) == ""
}

#' Drop rows where every column is blank or NA.
drop_all_na_rows <- function(df) {
  if (nrow(df) == 0L || ncol(df) == 0L) return(df)
  df |>
    filter(!if_all(everything(), is_blank_cell))
}

#' Read `*_values.csv`. A blank `value` is an asked-negative. The token `NA` in
#' `value` is missing. The same token in `data_value` is a code, so it stays.
read_values_csv <- function(path) {
  read_csv(
    path,
    show_col_types = FALSE,
    col_types = cols(.default = col_character()),
    na = character(),
    name_repair = "check_unique"
  ) |>
    distinct() |>
    mutate(
      across(any_of(c("type", "value", "data_value")), as.character),
      value = na_if(value, "NA")
    )
}

#' A numeric column's blanks must stay `""`. readr's numeric guess turns them into NA.
#' Non-blank numbers are rewritten the way `as.character(as.numeric())` would,
#' except that whole numbers never become scientific notation (100000, not 1e+05).
#' Leading zeros are still dropped: the ID registry keys on the stripped form.
normalize_numeric_token <- function(x) {
  keep <- is.na(x) | x == "" | x %in% c("NA", "N/A")
  if (all(keep)) return(x)
  num <- suppressWarnings(as.numeric(x))
  if (any(is.na(num) & !keep)) return(x)
  out <- as.character(num)
  sci <- !keep & str_detect(out, "e") & abs(num) >= 1
  out[sci] <- str_trim(formatC(num[sci], format = "fg", digits = 15))
  x[!keep] <- out[!keep]
  x
}

#' Read a raw `*_data.csv` as text. Blank cells stay `""`. The token `NA` stays
#' the token, so it can match a `data_value` of `NA` in the values file.
read_raw_data_csv <- function(path, ...) {
  read_csv(
    path,
    show_col_types = FALSE,
    col_types = cols(.default = col_character()),
    na = character(),
    guess_max = 3000,
    name_repair = "check_unique",
    ...
  ) |>
    mutate(across(everything(), normalize_numeric_token)) |>
    drop_all_na_rows()
}

# Old Wordbank importer (`import_dataset_helper.py`): an unmapped token in this
# set is missing. A values-file row for that token still wins.
MISSING_VALUE_TOKENS <- c(
  "", "na", "n/a", "99", "?", "missing", "null", "#null!", "unknown/other"
)

fill_unmarked_item_blanks <- function(df) {
  if (!all(c("data_value", "value") %in% names(df))) return(df)
  hit <- if (".values_hit" %in% names(df)) !is.na(df$.values_hit) else rep(FALSE, nrow(df))
  is_item <- if ("group" %in% names(df)) coalesce(df$group, "") == "item" else rep(TRUE, nrow(df))
  is_word <- if ("type" %in% names(df)) coalesce(df$type, "") == "word" else rep(TRUE, nrow(df))
  raw <- str_to_lower(str_trim(as.character(df$data_value)))
  raw[is.na(raw)] <- ""
  unmarked <- is_item & is_word & !hit & raw %in% MISSING_VALUE_TOKENS
  df$value[unmarked] <- NA_character_
  df$value[!is.na(df$value) & df$value == "NA" & is_item] <- NA_character_
  df
}

DATASET_GROUP_COLS <- c(
  "dataset_name", "dataset_origin_name", "language", "form"
)

HARMONIZED_DIR_NAME <- "harmonized_data"

#' Harmonized output directory (`harmonized_data/` at repo root).
harmonized_dir <- function(root = ".") {
  file.path(root, HARMONIZED_DIR_NAME)
}

#' Immutable 1-based row index in `datasets.csv` (append-only manifest policy).
#' Assign once on the manifest as read from file; never renumber after sorting.
attach_manifest_row <- function(manifest) {
  if ("manifest_row" %in% names(manifest)) {
    return(manifest)
  }
  manifest |>
    mutate(manifest_row = row_number())
}

#' Sort natural-key rows before surrogate ID allocation (manifest chronology first).
sort_keys_for_allocation <- function(keys, id_col) {
  order_cols <- switch(
    id_col,
    instrument_id = c("manifest_row", "language", "form"),
    dataset_id = c("manifest_row", "dataset_name", "dataset_origin_name"),
    child_id = c(
      "manifest_row", "dataset_origin_name", "study_internal_id", "admin_row"
    ),
    data_id = c("manifest_row", "admin_row", "study_internal_id"),
    character()
  )
  order_cols <- intersect(order_cols, names(keys))
  if (!length(order_cols)) return(keys)
  keys |> arrange(across(all_of(order_cols)))
}

#' First non-missing value (typed NA when there is none).
first_non_na <- function(x) {
  x[!is.na(x)][1]
}

#' Child-group demographic fields from raw `*_fields.csv` (group = child).
CHILD_DEMO_COLS <- c(
  "sex", "race", "ethnicity", "birth_order", "caregiver_education"
)

#' Natural key for child_id assignment. `dataset_origin_name` is the scope in
#' which a `study_internal_id` names one child: forms that share an origin name
#' share children. Demographics are attributes, canonicalized per child upstream.
CHILD_KEY_COLS <- c("dataset_origin_name", "study_internal_id")

ADMIN_NATURAL_KEY_COLS <- c(
  "dataset_name", "dataset_origin_name", "language", "form",
  "study_internal_id", "admin_row"
)

HARMONIZED_TABLES <- c(
  "instrument", "dataset", "children", "administrations",
  "language_exposures", "health_conditions", "item_responses", "items"
)

HARMONIZED_DATASET_TABLES <- setdiff(
  HARMONIZED_TABLES,
  c("instrument", "items")
)

slug_sanitize <- function(x) {
  x |>
    str_replace_all("[^a-zA-Z0-9]+", "_") |>
    str_replace_all("^_|_$", "")
}

#' Filename slug for one instrument (matches raw `[Lang_Form].csv` naming).
instrument_slug <- function(language, form) {
  lang <- replace_values(
    language,
    "American Sign Language" ~ "ASL",
    "British Sign Language" ~ "BSL"
  )
  frm <- replace_values(form, "Oxford CDI" ~ "Oxford")
  glue("[{str_replace_all(lang, '[ ()]', '')}_{str_replace_all(frm, '[ ()]', '')}]")
}

#' Path to harmonized items CSV for one language + form.
harmonized_items_path <- function(language, form, out_harm) {
  file.path(out_harm, "_instruments", paste0(instrument_slug(language, form), ".csv"))
}

#' Path to the shared harmonized instrument registry CSV.
harmonized_instrument_path <- function(out_harm) {
  file.path(out_harm, "_instruments", "instrument.csv")
}

has_unilemma <- function(x) {
  chr <- harm_chr(x)
  !is.na(chr) & chr != "" & toupper(chr) != "NA"
}

#' Infer `has_grammar` and `unilemma_coverage` from harmonized item definitions.
instrument_stats_from_items <- function(items) {
  items |>
    group_by(language, form) |>
    summarise(
      has_grammar = any(!is.na(item_kind) & item_kind != "word"),
      unilemma_coverage = {
        n_word <- sum(item_kind == "word", na.rm = TRUE)
        if (n_word == 0L) {
          0
        } else {
          round(mean(has_unilemma(uni_lemma[item_kind == "word"])), 2)
        }
      },
      .groups = "drop"
    )
}

#' One instrument row per distinct language + form in the manifest.
instrument_table_from_manifest <- function(manifest) {
  stopifnot("manifest_row" %in% names(manifest))
  stopifnot(all(c("age_min", "age_max") %in% names(manifest)))
  manifest |>
    mutate(
      age_min = harm_int(age_min),
      age_max = harm_int(age_max)
    ) |>
    group_by(language, form) |>
    summarise(
      form_type = dplyr::first(form_type),
      manifest_row = min(manifest_row),
      age_min = min(age_min, na.rm = TRUE),
      age_max = max(age_max, na.rm = TRUE),
      .groups = "drop"
    )
}

#' Build the instrument table with inferred and manifest metadata columns.
build_instrument_table <- function(manifest, items) {
  instrument_table_from_manifest(manifest) |>
    left_join(instrument_stats_from_items(items), by = c("language", "form")) |>
    mutate(
      has_grammar = coalesce(has_grammar, FALSE),
      unilemma_coverage = coalesce(unilemma_coverage, 0)
    )
}

#' Collapse items to one row set per language + form.
dedupe_items <- function(items) {
  items |> distinct(language, form, item_id, .keep_all = TRUE)
}

#' Paths to raw triplet CSVs for one manifest row.
triplet_paths <- function(meta, raw_root) {
  raw_loc <- file.path(raw_root, meta$instrument_dir, meta$data_file)
  list(
    data = raw_loc,
    fields = str_replace(raw_loc, "_data\\.csv$", "_fields.csv"),
    values = str_replace(raw_loc, "_data\\.csv$", "_values.csv")
  )
}

#' Split decoded child `condition` field values into condition name(s).
parse_health_condition_names <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x)) || all(x == "")) {
    return(character())
  }
  lines <- x[!is.na(x) & x != ""] |>
    str_split("\\n") |>
    unlist() |>
    str_trim()
  lines <- unique(lines[lines != ""])
  if (length(lines) == 0L) character() else lines
}

#' Parse language-exposure cells of the form "Lang;pct;AoFE".
parse_languages <- function(x) {
  empty <- tibble(
    language = character(),
    exposure_percentage = numeric(),
    age_of_first_exposure = numeric()
  )
  if (is.null(x) || length(x) == 0 || all(is.na(x)) || all(x == "")) return(empty)

  lines <- x[!is.na(x) & x != ""] |>
    str_split("\\n") |>
    unlist() |>
    str_trim()
  lines <- lines[lines != ""]
  if (length(lines) == 0) return(empty)

  read_delim(
    I(str_c(lines, collapse = "\n")),
    delim = ";",
    col_names = c("language", "exposure_percentage", "age_of_first_exposure"),
    show_col_types = FALSE,
    col_types = cols(
      language = col_character(),
      exposure_percentage = col_double(),
      age_of_first_exposure = col_double()
    )
  ) |>
    filter(!is.na(language), language != "") |> 
    mutate(exposure_percentage = exposure_percentage |> 
             replace_when(exposure_percentage < 0 ~ NA,
                          exposure_percentage > 100 ~ NA))
}

#' TRUE when a triplet's values file distinguishes word comprehension (understands).
values_collects_comprehension <- function(df_values) {
  if (is.null(df_values) || nrow(df_values) == 0L) {
    return(FALSE)
  }
  word_vals <- df_values |>
    filter(type == "word") |>
    pull(value) |>
    unique()
  word_vals <- word_vals[!is.na(word_vals) & word_vals != ""]
  "understands" %in% word_vals
}

scores_comprehension <- function(collects_comprehension, form_type = NULL, form = NULL) {
  isTRUE(collects_comprehension) ||
    identical(as.character(form_type), "WG") ||
    identical(as.character(form), "WS Extended")
}

WORD_RESPONSE_LEVELS <- c("produces", "understands")

#' Decode one long-row value after the `*_values.csv` join (ingest + validation).
#' Item value `""` is an asked negative; NA is missing. Other fields still collapse `""` to NA.
coalesce_decoded_field_value <- function(group, type, value, data_value, values_types) {
  use_values_table <- coalesce(group, "") == "item" | type %in% values_types
  decoded <- if (use_values_table) value else coalesce(value, data_value)
  decoded <- str_trim(as.character(decoded))
  if (coalesce(group, "") != "item") {
    decoded <- na_if(na_if(decoded, ""), "NA")
  }
  if (use_values_table) {
    raw <- str_trim(as.character(data_value))
    if (is.na(decoded) && !is.na(raw) && nzchar(raw) && raw %in% WORD_RESPONSE_LEVELS) {
      decoded <- raw
    }
  }
  decoded
}

#' Map produces / understands from a response value (wordbankr conventions).
#' `""` is asked-negative (FALSE). NA is missing (NA), not a real zero.
code_produces_understands <- function(value, item_kind, collects_comprehension) {
  is_word <- item_kind == "word"
  score_comp <- isTRUE(collects_comprehension)
  missing <- is.na(value)
  negative <- !missing & value == ""
  tibble(
    produces = case_when(
      !is_word | missing ~ NA,
      negative ~ FALSE,
      TRUE ~ value == "produces"
    ),
    understands = case_when(
      !score_comp | !is_word | missing ~ NA,
      negative ~ FALSE,
      TRUE ~ value %in% c("understands", "produces")
    )
  )
}

#' Put `""` back on asked-negative words. A false response is an empty string;
#' only a missing response stays NA.
restore_negative_word_values <- function(df) {
  if (!all(c("value", "produces", "item_kind") %in% names(df))) {
    return(df)
  }
  if (!"understands" %in% names(df)) {
    df$understands <- NA
  }
  df |>
    mutate(
      value = if_else(
        is.na(value) & item_kind == "word" & !is.na(produces) & !produces &
          (is.na(understands) | !understands),
        "",
        as.character(value)
      )
    )
}

write_item_responses_csv <- function(df, path, append = FALSE) {
  # `""` is a false response. The token NA is missing.
  write_csv(df, path, na = "NA", append = append, quote = "all")
}

#' Read a harmonized item_responses CSV. Only the token NA is missing, so `""`
#' (a false response) survives for every item kind, not just words.
read_item_responses_csv <- function(path) {
  read_csv(
    path,
    show_col_types = FALSE,
    na = "NA",
    col_types = cols(
      admin_row = col_integer(),
      produces = col_logical(),
      understands = col_logical(),
      .default = col_character()
    )
  )
}

#' Parquet keeps `""` and null distinct. A delimited Redivis upload does not.
item_responses_csv_to_parquet <- function(path) {
  df <- read_csv(
    path,
    show_col_types = FALSE,
    na = "NA",
    col_types = cols(
      instrument_id = col_integer(),
      data_id = col_integer(),
      produces = col_logical(),
      understands = col_logical(),
      .default = col_character()
    )
  )
  dest <- tempfile(fileext = ".parquet")
  arrow::write_parquet(df, dest)
  rm(df)
  gc(verbose = FALSE)
  dest
}

#' Read an instrument definition CSV.
read_instrument <- function(instrument_path) {
  df <- read_csv(instrument_path, show_col_types = FALSE)
  if ("itemID" %in% names(df)) df <- df |> rename(item_id = itemID)
  if ("definition" %in% names(df)) df <- df |> rename(item_definition = definition)
  if ("gloss" %in% names(df)) df <- df |> rename(english_gloss = gloss)
  if ("type" %in% names(df)) df <- df |> rename(item_kind = type)

  df |>
    mutate(across(any_of(c(
      "item_id", "item_kind", "category", "item_definition",
      "english_gloss", "uni_lemma", "complexity_category"
    )), as.character)) |>
    select(any_of(c(
      "item_id", "item_kind", "category", "item_definition",
      "english_gloss", "uni_lemma", "complexity_category"
    )))
}

parse_is_norming <- function(x) {
  case_when(
    is.na(x) | x == "" ~ FALSE,
    tolower(as.character(x)) %in% c("true", "t", "1", "yes") ~ TRUE,
    tolower(as.character(x)) %in% c("false", "f", "0", "no") ~ FALSE,
    TRUE ~ FALSE
  )
}

harm_chr <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) {
    x <- format(as.Date(x), "%Y-%m-%d")
  }
  out <- as.character(x)
  out[!is.na(out) & out == ""] <- NA_character_
  out
}

harm_int <- function(x) {
  suppressWarnings(as.integer(x))
}

harm_dbl <- function(x) {
  suppressWarnings(as.double(x))
}

harm_lgl <- function(x) {
  if (is.logical(x)) return(x)
  raw <- harm_chr(x)
  case_when(
    is.na(raw) ~ NA,
    tolower(raw) %in% c("true", "t", "1", "yes") ~ TRUE,
    tolower(raw) %in% c("false", "f", "0", "no") ~ FALSE,
    TRUE ~ NA
  )
}

cast_cols <- function(df, chr = character(), int = character(), dbl = character(), lgl = character()) {
  if (length(chr)) {
    df <- df |> mutate(across(any_of(chr), harm_chr))
  }
  if (length(int)) {
    df <- df |> mutate(across(any_of(int), harm_int))
  }
  if (length(dbl)) {
    df <- df |> mutate(across(any_of(dbl), harm_dbl))
  }
  if (length(lgl)) {
    df <- df |> mutate(across(any_of(lgl), harm_lgl))
  }
  df
}

#' Restore column types after reading harmonized CSVs (readr guesses vary by file).
cast_harmonized_table <- function(df, table) {
  switch(
    table,
    dataset = cast_cols(
      df,
      chr = c(
        "dataset_name", "dataset_origin_name", "contributor", "citation", "license",
        "language", "form", "form_type"
      ),
      dbl = "n_admins",
      int = "manifest_row",
      lgl = c("longitudinal", "collects_comprehension")
    ),
    children = cast_cols(
      df,
      chr = c(
        "study_internal_id", "dataset_origin_name", "caregiver_education", "ethnicity",
        "race", "sex", "birth_order", "date_of_birth", "born_early_or_late", "zygosity"
      ),
      int = "gestational_age",
      dbl = "birth_weight"
    ),
    administrations = cast_cols(
      df,
      chr = c(
        "study_internal_id", "date_of_test", "dataset_name", "dataset_origin_name",
        "language", "form", "form_type", "caregiver_education", "ethnicity",
        "race", "sex", "birth_order", "born_early_or_late", "zygosity"
      ),
      int = c(
        "admin_row", "age", "comprehension", "production",
        "gestational_age", "manifest_row"
      ),
      dbl = "birth_weight",
      lgl = "is_norming"
    ),
    language_exposures = cast_cols(
      df,
      chr = c(
        "study_internal_id", "language", "dataset_name", "dataset_origin_name",
        "instrument_language", "instrument_form"
      ),
      int = "admin_row",
      dbl = c("exposure_percentage", "age_of_first_exposure")
    ),
    health_conditions = cast_cols(
      df,
      chr = c("study_internal_id", "dataset_origin_name", "health_condition_name")
    ),
    item_responses = restore_negative_word_values(cast_cols(
      df,
      chr = c(
        "study_internal_id", "dataset_name", "dataset_origin_name", "language", "form",
        "form_type", "item_id", "item_kind"
      ),
      int = "admin_row",
      lgl = c("produces", "understands")
    ) |>
      # `value` keeps `""` (asked negative) distinct from NA (missing).
      mutate(across(any_of("value"), as.character))),
    items = cast_cols(
      df,
      chr = c(
        "item_id", "language", "form", "form_type", "item_kind", "category",
        "item_definition", "english_gloss", "uni_lemma", "lexical_category",
        "complexity_category"
      )
    ),
    triplet_ranges = cast_cols(
      df,
      chr = c(
        "dataset_name", "dataset_origin_name", "language", "form", "data_file",
        "instrument_dir"
      ),
      int = c("admin_row_min", "admin_row_max")
    ),
    instrument = cast_cols(
      df,
      chr = c("language", "form", "form_type"),
      int = c("manifest_row", "age_min", "age_max"),
      dbl = "unilemma_coverage",
      lgl = "has_grammar"
    ),
    df
  )
}
