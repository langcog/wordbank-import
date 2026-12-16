# Validation for merged Redivis tables and raw triplet fidelity.

suppressPackageStartupMessages({
  library(tidyverse)
  library(assertthat)
  library(glue)
})

if (!exists("DATASET_GROUP_COLS", inherits = FALSE)) {
  stop("Source import/helpers.R before import/validate.R")
}

#' Raw CSV column holding child age (from *_fields.csv data_age row).
raw_age_column <- function(fields_path) {
  fields <- read_csv(fields_path, show_col_types = FALSE, name_repair = "check_unique")
  col <- fields |>
    filter(field == "data_age") |>
    pull(column)
  if (length(col) != 1L || is.na(col) || col == "") {
    stop("Could not find data_age column in ", fields_path)
  }
  col[[1]]
}

default_measure <- function(form_type, collects_comprehension = FALSE) {
  if (scores_comprehension(collects_comprehension, form_type)) {
    "understands"
  } else {
    "produces"
  }
}

read_values_collects_comprehension <- function(values_path) {
  if (!file.exists(values_path)) {
    return(FALSE)
  }
  suppressMessages(
    df <- read_values_csv(values_path)
  )
  values_collects_comprehension(df)
}

triplet_label <- function(meta) {
  glue(
    "{meta$language} {meta$form} / {meta$dataset_name} ({meta$dataset_origin_name}; {meta$data_file})"
  )
}

#' Extract failing rows from one `validate_triplet()` result.
validation_failures <- function(res) {
  out <- list(label = res$label, paths = res$paths)
  if (isTRUE(res$admin$row_diff)) {
    out$row_count <- tibble(
      harm_n = res$admin$n_harm,
      raw_n = res$admin$n_raw
    )
  }
  if (res$admin$n_diff > 0) {
    out$age_bins <- res$admin$combined |> filter(diff)
  }
  if (!is.null(res$inst) && res$inst$n_diff > 0) {
    out$items <- res$inst$combined |> filter(diff)
  }
  if (length(out) <= 2L) return(NULL)
  out
}

#' Summarize failures from `validate_imports()` output.
summarize_validation_failures <- function(results) {
  compact(map(results, validation_failures))
}

#' Subset harmonized tables to one manifest triplet (handles combined multi-triplet groups).
slice_triplet <- function(new_parts, meta, triplet_ranges = NULL, manifest = NULL) {
  admins <- new_parts$administrations |>
    filter(
      dataset_name == meta$dataset_name,
      dataset_origin_name == meta$dataset_origin_name,
      language == meta$language,
      form == meta$form
    )

  group_n <- if (!is.null(manifest)) {
    manifest |>
      filter(
        dataset_name == meta$dataset_name,
        dataset_origin_name == meta$dataset_origin_name,
        language == meta$language,
        form == meta$form
      ) |>
      nrow()
  } else {
    1L
  }

  range <- NULL
  if (!is.null(triplet_ranges) && nrow(triplet_ranges) > 0) {
    range <- triplet_ranges |>
      filter(
        dataset_name == meta$dataset_name,
        dataset_origin_name == meta$dataset_origin_name,
        language == meta$language,
        form == meta$form,
        data_file == meta$data_file
      )
  }

  if (group_n > 1L) {
    if (is.null(range) || nrow(range) != 1L) {
      stop(
        "triplet_ranges required for combined dataset ",
        meta$dataset_name, " / ", meta$dataset_origin_name,
        " (", meta$data_file, ")"
      )
    }
    admins <- admins |>
      filter(
        admin_row >= range$admin_row_min,
        admin_row <= range$admin_row_max
      )
  }

  responses <- new_parts$item_responses |>
    semi_join(
      admins |> distinct(dataset_origin_name, study_internal_id, admin_row),
      by = c("dataset_origin_name", "study_internal_id", "admin_row")
    )

  list(administrations = admins, item_responses = responses, triplet_range = range)
}

#' Compare harmonized administration ages to raw CSV age counts.
validate_admin_raw <- function(administrations, raw_loc, raw_age_var) {
  suppressMessages(raw_df <- read_raw_data_csv(raw_loc))

  n_raw <- nrow(raw_df)
  n_harm <- nrow(administrations)
  row_diff <- n_harm != n_raw

  harm_age <- table(administrations$age) |>
    as_tibble(.name_repair = ~c("age", "n"))

  raw_vals <- suppressWarnings(as.numeric(raw_df[[raw_age_var]]) |> na_if(0))
  raw_age <- table(floor(raw_vals)) |>
    as_tibble(.name_repair = ~c("age", "n"))

  combined <- harm_age |>
    rename(harm_n = n) |>
    full_join(raw_age |> rename(raw_n = n), by = "age") |>
    mutate(
      harm_n = coalesce(harm_n, 0L),
      raw_n = coalesce(raw_n, 0L),
      diff = harm_n != raw_n
    )

  list(
    combined = combined,
    n_diff = sum(combined$diff, na.rm = TRUE) + if (row_diff) 1L else 0L,
    n_raw = n_raw,
    n_harm = n_harm,
    row_diff = row_diff
  )
}

#' Flag administrations with no decoded word responses (issue wordbank-import#7).
validate_word_admin_coverage <- function(item_responses, meta, raw_root) {
  paths <- triplet_paths(meta, raw_root)
  if (!file.exists(paths$fields) || !file.exists(paths$data)) {
    return(list(skipped = TRUE, reason = "missing raw triplet"))
  }
  suppressMessages(
    fields <- read_csv(paths$fields, show_col_types = FALSE, name_repair = "check_unique")
  )
  word_fields <- fields |>
    filter(group == "item", type == "word", !is.na(field), field != "")
  if (nrow(word_fields) == 0L) {
    return(list(skipped = TRUE, reason = "no word fields"))
  }

  ir <- item_responses |>
    filter(item_kind == "word", item_id %in% word_fields$field)
  if (nrow(ir) == 0L) {
    return(list(skipped = TRUE, reason = "no word item_responses"))
  }

  harm_by_admin <- ir |>
    group_by(admin_row) |>
    summarise(
      n_answered = sum(!is.na(value) & value != ""),
      .groups = "drop"
    )
  n_empty <- sum(harm_by_admin$n_answered == 0L)
  n_total <- nrow(harm_by_admin)

  suppressMessages(raw_df <- read_raw_data_csv(paths$data))
  wcols <- intersect(word_fields$column, names(raw_df))
  if (length(wcols) == 0L) {
    return(list(
      skipped = FALSE,
      n_empty = n_empty,
      n_total = n_total,
      empty_frac = if (n_total) n_empty / n_total else NA_real_,
      n_empty_with_raw_answers = NA_integer_,
      raw_ref_cells = NA_integer_
    ))
  }

  values_types <- character()
  if (file.exists(paths$values)) {
    suppressMessages(
      values <- read_values_csv(paths$values) |>
        mutate(.values_hit = TRUE)
    )
    values_types <- values |>
      filter(!is.na(type), type != "", !is.na(data_value), data_value != "") |>
      pull(type) |>
      unique()
    raw_long <- raw_df |>
      mutate(admin_row = row_number(), across(all_of(wcols), as.character)) |>
      pivot_longer(all_of(wcols), names_to = "column", values_to = "data_value") |>
      select(admin_row, column, data_value) |>
      left_join(word_fields |> select(column, type), by = "column") |>
      left_join(values, by = c("type", "data_value")) |>
      mutate(
        group = "item",
        value = pmap_chr(
          list(group, type, value, data_value),
          coalesce_decoded_field_value,
          values_types = values_types
        )
      ) |>
      fill_unmarked_item_blanks()
  } else {
    raw_long <- raw_df |>
      mutate(admin_row = row_number(), across(all_of(wcols), as.character)) |>
      pivot_longer(all_of(wcols), names_to = "column", values_to = "data_value") |>
      select(admin_row, column, data_value) |>
      left_join(word_fields |> select(column, type), by = "column") |>
      mutate(value = data_value, group = "item")
  }

  raw_by_admin <- raw_long |>
    group_by(admin_row) |>
    summarise(
      n_raw_answered = sum(!is.na(value) & value != ""),
      n_ref = sum(str_trim(as.character(data_value)) == "#REF!", na.rm = TRUE),
      .groups = "drop"
    )

  joined <- harm_by_admin |>
    left_join(raw_by_admin, by = "admin_row")
  n_empty_with_raw <- sum(joined$n_answered == 0L & joined$n_raw_answered > 0L, na.rm = TRUE)
  n_ref <- sum(raw_by_admin$n_ref, na.rm = TRUE)

  list(
    skipped = FALSE,
    n_empty = n_empty,
    n_total = n_total,
    empty_frac = if (n_total) n_empty / n_total else NA_real_,
    n_empty_with_raw_answers = n_empty_with_raw,
    raw_ref_cells = n_ref
  )
}

#' Compare harmonized word-item sums to raw CSV (testing.R validate_inst logic).
#' Applies *_values.csv mapping when present (same as ingest).
validate_inst_raw <- function(item_responses, measure, fields_loc, raw_loc, values_loc = NULL) {
  suppressMessages(fields <- read_csv(fields_loc, show_col_types = FALSE, name_repair = "check_unique"))
  suppressMessages(raw_df <- read_raw_data_csv(raw_loc))
  if (is.null(values_loc)) {
    values_loc <- str_replace(raw_loc, "_data\\.csv$", "_values.csv")
  }

  word_fields <- fields |> filter(type == "word")
  word_cols <- word_fields$column
  word_cols <- word_cols[!is.na(word_cols) & word_cols %in% names(raw_df)]

  harm_id <- item_responses |>
    filter(item_id %in% word_fields$field) |>
    group_by(item_id) |>
    summarise(harm_sum = sum(value == measure, na.rm = TRUE), .groups = "drop")

  if (length(word_cols) == 0L) {
    return(list(
      combined = harm_id |> mutate(raw_sum = NA_integer_, diff = NA),
      n_diff = NA_integer_,
      skipped = TRUE,
      reason = "no word columns in raw data matching fields"
    ))
  }

  raw_long <- raw_df |>
    mutate(across(all_of(word_cols), as.character)) |>
    pivot_longer(cols = all_of(word_cols), names_to = "column", values_to = "data_value") |>
    mutate(data_value = as.character(data_value)) |>
    select(column, data_value) |>
    left_join(
      fields |> select(column, item_id = field, type_ = type),
      by = "column"
    )

  if (file.exists(values_loc)) {
    suppressMessages(
      values <- read_values_csv(values_loc)
    )
    values_types <- values |>
      filter(!is.na(type), type != "", !is.na(data_value), data_value != "") |>
      pull(type) |>
      unique()
    raw_long <- raw_long |>
      left_join(values, by = join_by(type_ == type, data_value)) |>
      mutate(
        group = "item",
        value = pmap_chr(
          list(group, type_, value, data_value),
          coalesce_decoded_field_value,
          values_types = values_types
        )
      )
    raw_id <- raw_long |>
      filter(!is.na(item_id)) |>
      group_by(item_id) |>
      summarise(raw_sum = sum(value == measure, na.rm = TRUE), .groups = "drop")
  } else {
    raw_id <- raw_long |>
      filter(!is.na(item_id)) |>
      group_by(item_id) |>
      summarise(
        raw_sum = sum(data_value == "1" | data_value == measure, na.rm = TRUE),
        .groups = "drop"
      )
  }

  combined <- harm_id |>
    full_join(raw_id, by = "item_id") |>
    mutate(
      harm_sum = coalesce(harm_sum, 0L),
      raw_sum = coalesce(raw_sum, 0L),
      diff = harm_sum != raw_sum
    ) |>
    arrange(item_id)

  list(combined = combined, n_diff = sum(combined$diff, na.rm = TRUE))
}

#' Validate one manifest triplet against its raw CSV files.
validate_triplet <- function(meta, new_parts, raw_root, triplet_ranges = NULL, 
                             manifest = NULL, coverage = FALSE) {
  paths <- triplet_paths(meta, raw_root)
  raw_loc <- paths$data
  fields_loc <- paths$fields
  raw_age_var <- raw_age_column(fields_loc)
  values_path <- str_replace(raw_loc, "_data\\.csv$", "_values.csv")
  collects_comprehension <- scores_comprehension(
    read_values_collects_comprehension(values_path),
    meta$form_type,
    meta$form
  )
  measure <- default_measure(meta$form_type, collects_comprehension)

  sliced <- slice_triplet(new_parts, meta, triplet_ranges, manifest)
  label <- triplet_label(meta)

  if (nrow(sliced$item_responses) == 0L) {
    stop("item_responses empty in ", label)
  }

  message(glue("...Validating {meta$data_file}"))

  admin_res <- validate_admin_raw(sliced$administrations, raw_loc, raw_age_var)
  inst_res <- validate_inst_raw(
    sliced$item_responses, measure, fields_loc, raw_loc
  )
  word_cov <- NULL
  if (coverage) word_cov <- validate_word_admin_coverage(sliced$item_responses, meta, raw_root)

  list(
    label = label,
    meta = meta,
    paths = paths,
    measure = measure,
    sliced = sliced,
    admin = admin_res,
    inst = inst_res,
    word_coverage = word_cov
  )
}

validation_error <- function(msg, res) {
  structure(
    list(message = msg, call = sys.call(-1), validation = res),
    class = c("validation_error", "error", "condition")
  )
}

#' Run admin + instrument validation for each manifest row before export.
validate_imports <- function(
    manifest,
    new_parts,
    raw_root,
    triplet_ranges = NULL,
    stop_on_fail = TRUE
) {
  results <- map(seq_len(nrow(manifest)), \(i) {
    meta <- manifest[i, ]
    res <- validate_triplet(meta, new_parts, raw_root, triplet_ranges, manifest)

    if (isTRUE(res$admin$row_diff)) {
      msg <- glue(
        "Admin row count mismatch in {res$label}: ",
        "{res$admin$n_harm} harmonized vs {res$admin$n_raw} raw"
      )
      if (stop_on_fail) stop(validation_error(msg, res)) else warning(msg, call. = FALSE)
    }
    if (res$admin$n_diff > 0) {
      msg <- glue(
        "Admin age mismatch in {res$label}: ",
        "{res$admin$n_diff} age bin(s)"
      )
      if (stop_on_fail) stop(validation_error(msg, res)) else warning(msg, call. = FALSE)
    }
    if (!is.null(res$inst) && !isTRUE(res$inst$skipped) && res$inst$n_diff > 0) {
      msg <- glue(
        "Instrument item mismatch in {res$label}: ",
        "{res$inst$n_diff} item(s)"
      )
      if (stop_on_fail) stop(validation_error(msg, res)) else warning(msg, call. = FALSE)
    }
    wc <- res$word_coverage
    if (!is.null(wc) && !isTRUE(wc$skipped)) {
      if (isTRUE(wc$n_empty_with_raw_answers > 0L)) {
        msg <- glue(
          "Word response decode failure in {res$label}: ",
          "{wc$n_empty_with_raw_answers} admin(s) have raw answers but no decoded value ",
          "({wc$n_empty}/{wc$n_total} empty overall)"
        )
        if (stop_on_fail) stop(validation_error(msg, res)) else warning(msg, call. = FALSE)
      } else if (
        isTRUE(wc$n_empty == wc$n_total) &&
          isTRUE(wc$raw_ref_cells > 0L)
      ) {
        msg <- glue(
          "All word item responses empty in {res$label} but raw has ",
          "{wc$raw_ref_cells} #REF! cell(s) — fix source export"
        )
        if (stop_on_fail) stop(validation_error(msg, res)) else warning(msg, call. = FALSE)
      }
    }

    res
  })

  # message("...Raw validation OK: ", length(results), " triplet(s)")
  results
}

validate_item_response_exports <- function(export_dir, administrations, instruments) {
  files <- list.files(export_dir, pattern = "\\.csv$", full.names = TRUE)
  if (!length(files)) return(invisible())

  for (path in files) {
    keys <- read_csv(
      path,
      show_col_types = FALSE,
      col_select = c("data_id", "item_id", "instrument_id", "language", "form")
    )
    assert_that(
      nrow(keys |> filter(is.na(data_id) | is.na(item_id) | is.na(instrument_id))) == 0,
      msg = paste("NA keys in", basename(path))
    )
    assert_that(
      nrow(keys |> anti_join(administrations, by = "data_id")) == 0,
      msg = paste("unresolved data_id in", basename(path))
    )
    assert_that(
      nrow(keys |>
             anti_join(instruments, by = c("language", "form", "instrument_id"))) == 0,
      msg = paste("unresolved instrument_id in", basename(path))
    )
    rm(keys)
  }
  message("validation OK: ", length(files), " item_response export file(s)")
  invisible()
}

summarize_admin_na <- function(administrations, required = c(
  "data_id", "child_id", "age", "language", "form", "dataset_name"
)) {
  required <- intersect(required, names(administrations))
  na_admins <- administrations |>
    filter(if_any(all_of(required), is.na))
  if (nrow(na_admins) == 0L) {
    return(tibble())
  }
  col_counts <- map(required, \(col) {
    tibble(column = col, n_na = sum(is.na(na_admins[[col]])))
  }) |>
    list_rbind() |>
    filter(n_na > 0L) |>
    arrange(desc(n_na))
  attr(na_admins, "na_column_counts") <- col_counts
  na_admins
}

ADMIN_VALIDATE_REQUIRED <- c(
  "data_id", "child_id", "language", "form", "dataset_name"
)

#' Drop administrations with NA `age`; write them to `export/admin_na.csv`.
drop_na_age_admins <- function(
    admins,
    export_path = file.path("export", "admin_na.csv")
) {
  na_age <- admins |> filter(is.na(age))
  if (nrow(na_age) == 0L) {
    return(list(
      kept = admins,
      dropped = na_age,
      drop_data_ids = numeric(),
      drop_child_ids = integer()
    ))
  }
  dir.create(dirname(export_path), recursive = TRUE, showWarnings = FALSE)
  write_csv(na_age, export_path, na = "")
  message(
    "Dropped ", nrow(na_age), " administration(s) with NA age; wrote ",
    export_path
  )
  drop_child_ids <- na_age |>
    filter(!is.na(child_id)) |>
    pull(child_id) |>
    unique()
  list(
    kept = admins |> filter(!is.na(age)),
    dropped = na_age,
    drop_data_ids = na_age$data_id,
    drop_child_ids = drop_child_ids
  )
}

#' Remove rows tied to NA-age administrations (lexp, children, registry maps, HC).
cascade_na_age_admin_drops <- function(
    admins_merged,
    new_lexp,
    children_new,
    alloc_adm_map,
    alloc_ch_map,
    health_conditions,
    export_path = file.path("export", "admin_na.csv")
) {
  drop <- drop_na_age_admins(admins_merged, export_path)
  out <- list(
    admins_merged = drop$kept,
    new_lexp = new_lexp,
    children_new = children_new,
    alloc_adm_map = alloc_adm_map,
    alloc_ch_map = alloc_ch_map,
    health_conditions = health_conditions,
    drop_data_ids = drop$drop_data_ids,
    drop_child_ids = integer()
  )
  if (nrow(drop$dropped) == 0L) {
    return(out)
  }

  dropped_keys <- drop$dropped |>
    select(any_of(ADMIN_NATURAL_KEY_COLS))
  keep_child_ids <- drop$kept |>
    filter(!is.na(child_id)) |>
    pull(child_id) |>
    unique()
  orphan_child_ids <- setdiff(drop$drop_child_ids, keep_child_ids)

  lexp_keys <- c(
    "dataset_name", "dataset_origin_name", "study_internal_id", "admin_row",
    "instrument_language", "instrument_form"
  )
  lexp_drop <- dropped_keys |>
    rename(
      instrument_language = language,
      instrument_form = form
    )
  out$new_lexp <- new_lexp |>
    anti_join(lexp_drop, by = intersect(names(lexp_drop), lexp_keys))

  out$alloc_adm_map <- alloc_adm_map |>
    filter(!data_id %in% drop$drop_data_ids)

  out$children_new <- children_new |>
    filter(!is.na(child_id), child_id %in% keep_child_ids)
  out$alloc_ch_map <- alloc_ch_map |>
    semi_join(out$children_new, by = CHILD_KEY_COLS)

  if (nrow(health_conditions) && length(orphan_child_ids)) {
    out$health_conditions <- health_conditions |>
      filter(!child_id %in% orphan_child_ids)
  }

  out$drop_child_ids <- orphan_child_ids
  if (length(orphan_child_ids)) {
    message(
      "Dropped ", length(orphan_child_ids),
      " child row(s) with no remaining administrations after NA-age filter"
    )
  }
  out
}

format_admin_na_message <- function(na_admins, export_path = NULL) {
  col_counts <- attr(na_admins, "na_column_counts", exact = TRUE)
  lines <- paste0("  ", col_counts$column, ": ", col_counts$n_na, " NA")
  msg <- paste0(
    nrow(na_admins), " administration(s) with NA in required fields:\n",
    paste(lines, collapse = "\n")
  )
  if (!is.null(export_path)) {
    msg <- paste0(msg, "\n  wrote ", export_path)
  }
  msg
}

validate_merged <- function(
    tables,
    item_response_export_dir = NULL
) {
  instruments <- tables$instruments
  datasets <- tables$datasets
  children <- tables$children
  administrations <- tables$administrations
  items <- tables$items
  language_exposures <- tables$language_exposures
  health_conditions <- tables$health_conditions

  assert_that(n_distinct(instruments$instrument_id) == nrow(instruments))
  assert_that(n_distinct(datasets$dataset_id) == nrow(datasets))
  assert_that(n_distinct(children$child_id) == nrow(children))
  assert_that(n_distinct(administrations$data_id) == nrow(administrations))

  assert_that(
    nrow(administrations |> anti_join(children, by = "child_id")) == 0,
    msg = "administrations.child_id must resolve to children"
  )
  assert_that(
    nrow(health_conditions |> anti_join(children, by = "child_id")) == 0,
    msg = "health_conditions.child_id must resolve to children"
  )
  assert_that(
    nrow(language_exposures |> anti_join(administrations, by = "data_id")) == 0,
    msg = "language_exposures.data_id must resolve to administrations"
  )

  dup_admins <- administrations |>
    count(data_id) |>
    filter(n > 1)
  assert_that(
    nrow(dup_admins) == 0,
    msg = "duplicate data_id after merge"
  )

  na_admins <- summarize_admin_na(administrations, required = ADMIN_VALIDATE_REQUIRED)
  if (nrow(na_admins) > 0L) {
    export_path <- file.path("export", "admin_na_other.csv")
    dir.create(dirname(export_path), recursive = TRUE, showWarnings = FALSE)
    write_csv(na_admins, export_path, na = "")
    stop(format_admin_na_message(na_admins, export_path), call. = FALSE)
  }

  na_children <- children |> filter(if_any(c("child_id", "dataset_origin_name"), is.na))
  assert_that(nrow(na_children) == 0, msg = "required child fields have NA")

  if (!is.null(item_response_export_dir) && dir.exists(item_response_export_dir)) {
    validate_item_response_exports(
      item_response_export_dir,
      administrations,
      instruments
    )
  }

  message("validation OK: ",
          nrow(administrations), " admins, ",
          nrow(children), " children, ",
          nrow(instruments), " instruments, ",
          nrow(datasets), " datasets")
  invisible()
}

#' Compare children whose study_internal_id recurs across dataset_origin_names
#' within one dataset_name + language. A study_internal_id names one child only
#' within its dataset_origin_name, so overlapping IDs across origins should be
#' different children. Pairs whose sex and birth_order agree almost always look
#' like the same children under two origin names; give them one origin name in
#' datasets.csv (after confirming with the contributor).
#'
#' @return Tibble with one row per origin pair, written to `path`.
check_cross_origin_study_ids <- function(
    administrations,
    min_shared = 10L,
    same_rate = 0.95,
    different_rate = 0.8,
    path = file.path("export", "cross_origin_study_ids.csv")
) {
  kids <- administrations |>
    mutate(study_internal_id = as.character(study_internal_id)) |>
    summarise(
      across(c(sex, birth_order), \(x) first_non_na(as.character(x))),
      .by = c(dataset_name, language, dataset_origin_name, study_internal_id)
    )
  pairs <- kids |>
    inner_join(
      kids,
      by = c("dataset_name", "language", "study_internal_id"),
      suffix = c("_a", "_b"),
      relationship = "many-to-many"
    ) |>
    filter(dataset_origin_name_a < dataset_origin_name_b) |>
    summarise(
      n_shared = n(),
      n_compared = sum(!is.na(sex_a) & !is.na(sex_b)) +
        sum(!is.na(birth_order_a) & !is.na(birth_order_b)),
      n_agree = sum(sex_a == sex_b, na.rm = TRUE) +
        sum(birth_order_a == birth_order_b, na.rm = TRUE),
      .by = c(dataset_name, language, dataset_origin_name_a, dataset_origin_name_b)
    ) |>
    mutate(
      agree_rate = if_else(n_compared > 0L, n_agree / n_compared, NA_real_),
      verdict = case_when(
        n_shared < min_shared | n_compared < min_shared ~ "unclear",
        agree_rate >= same_rate ~ "likely_same_children",
        agree_rate <= different_rate ~ "likely_different_children",
        .default = "unclear"
      )
    ) |>
    arrange(dataset_name, language, desc(n_shared))

  if (nrow(pairs) == 0L) {
    if (file.exists(path)) unlink(path)
    return(invisible(pairs))
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_csv(pairs, path, na = "")
  flagged <- pairs |> filter(verdict != "likely_different_children")
  if (nrow(flagged)) {
    same <- flagged |> filter(verdict == "likely_same_children")
    warning(
      nrow(flagged), " dataset_origin_name pair(s) share study_internal_ids but ",
      "are not clearly different children (", nrow(same),
      " look like the same children under two origin names); see ", path,
      call. = FALSE
    )
  }
  invisible(pairs)
}
