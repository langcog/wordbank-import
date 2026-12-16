# Compare manifest / harmonized ingest to live Redivis datasets before merge.
# Supports field-level rename aliases (see dataset_aliases.csv).

suppressPackageStartupMessages({
  library(tidyverse)
})

DATASET_KEY_COLS <- c(
  "dataset_name", "dataset_origin_name", "language", "form"
)

ALIAS_FIELDS <- DATASET_KEY_COLS

empty_aliases <- function() {
  tibble(
    field = character(),
    redivis_value = character(),
    manifest_value = character(),
    notes = character()
  )
}

#' Load field-level rename aliases (`field`, `redivis_value`, `manifest_value`).
load_dataset_aliases <- function(path = "dataset_aliases.csv") {
  if (!file.exists(path)) return(empty_aliases())
  read_csv(path, show_col_types = FALSE) |>
    filter(!is.na(field), field != "") |>
    mutate(across(c(field, redivis_value, manifest_value, notes), as.character))
}

alias_map <- function(aliases, field, direction = c("to_redivis", "to_manifest")) {
  direction <- match.arg(direction)
  sub <- aliases |> filter(field == !!field)
  if (nrow(sub) == 0) return(character())
  if (direction == "to_redivis") {
    set_names(sub$redivis_value, sub$manifest_value)
  } else {
    set_names(sub$manifest_value, sub$redivis_value)
  }
}

#' Map manifest key values to Redivis names (or the reverse).
translate_dataset_keys <- function(
    df,
    aliases,
    direction = c("to_redivis", "to_manifest"),
    origin_substrings = TRUE
) {
  direction <- match.arg(direction)
  out <- df
  for (fld in intersect(ALIAS_FIELDS, names(out))) {
    mp <- alias_map(aliases, fld, direction)
    if (length(mp) == 0) next
    vals <- out[[fld]]
    hit <- !is.na(vals) & vals %in% names(mp)
    if (any(hit)) vals[hit] <- unname(mp[vals[hit]])
    out[[fld]] <- vals
  }
  if (isTRUE(origin_substrings) && "dataset_origin_name" %in% names(out)) {
    out$dataset_origin_name <- translate_origin_name(
      out$dataset_origin_name, aliases, direction
    )
  }
  out
}

translate_origin_name <- function(origin, aliases, direction) {
  if (length(origin) == 0L || nrow(aliases) == 0L) return(origin)
  out <- origin
  # Whole-field origin renames are applied by translate_dataset_keys(); as
  # substrings they would corrupt names that contain them (A -> A_WG -> A_WG_WS).
  rows <- aliases |> filter(field %in% setdiff(ALIAS_FIELDS, "dataset_origin_name"))
  if (direction == "to_redivis") {
    from <- rows$manifest_value
    to <- rows$redivis_value
  } else {
    from <- rows$redivis_value
    to <- rows$manifest_value
  }
  for (i in seq_len(nrow(rows))) {
    if (is.na(from[i]) || from[i] == "" || is.na(to[i]) || to[i] == "") next
    out <- str_replace_all(out, fixed(from[i]), to[i])
  }
  out
}

#' Normalize legacy Redivis key values to manifest names for ID lookup.
#'
#' Used when joining manifest ingest rows onto Redivis/registry ID maps so renamed
#' fields (e.g. `German` -> `German (German)`) reuse existing surrogate IDs.
#' Only whole-field aliases apply (not substring rewrites of `dataset_origin_name`).
#'
#' When multiple rows collapse to the same key, prefer rows that already used
#' manifest labels (not legacy Redivis values), then lower `id_col`, then input order
#' (so registry rows bound before Redivis win at equal priority).
alias_normalize_id_map <- function(
    map,
    key_cols,
    aliases = empty_aliases(),
    id_col = NULL
) {
  if (nrow(map) == 0L) return(map)
  key_cols <- intersect(key_cols, names(map))

  legacy_score <- rep(0L, nrow(map))
  if (nrow(aliases)) {
    for (fld in intersect(ALIAS_FIELDS, names(map))) {
      mp <- alias_map(aliases, fld, "to_manifest")
      if (!length(mp)) next
      legacy_score <- legacy_score + as.integer(
        !is.na(map[[fld]]) & map[[fld]] %in% names(mp)
      )
    }
  }

  out <- if (nrow(aliases)) {
    translate_dataset_keys(map, aliases, "to_manifest", origin_substrings = FALSE)
  } else {
    map
  }
  out$.row_order <- seq_len(nrow(out))
  out$.legacy_alias_score <- legacy_score

  if (is.null(id_col)) {
    id_col <- setdiff(
      names(out),
      c(key_cols, ".row_order", ".legacy_alias_score")
    )[1]
  }

  dupes <- out |>
    count(across(all_of(key_cols)), name = "n") |>
    filter(n > 1)
  if (nrow(dupes)) {
    examples <- dupes |>
      left_join(out, by = key_cols) |>
      distinct(across(all_of(key_cols)), .legacy_alias_score, .keep_all = TRUE) |>
      head(5)
    warning(
      nrow(dupes),
      " aliased ID key(s) collide after normalization; ",
      "keeping manifest-canonical row (examples: ",
      paste(
        map_chr(seq_len(nrow(examples)), \(i) {
          r <- examples[i, ]
          paste0(
            "{", paste(map_chr(key_cols, \(k) paste0(k, "=", r[[k]])), collapse = ", "),
            "}"
          )
        }),
        collapse = "; "
      ),
      ")",
      call. = FALSE
    )
  }

  if (!is.null(id_col) && id_col %in% names(out)) {
    out <- out |>
      group_by(across(all_of(key_cols))) |>
      arrange(.legacy_alias_score, .data[[id_col]], .row_order) |>
      slice(1) |>
      ungroup()
  } else {
    out <- out |>
      group_by(across(all_of(key_cols))) |>
      arrange(.legacy_alias_score, .row_order) |>
      slice(1) |>
      ungroup()
  }

  out |>
    select(-.row_order, -.legacy_alias_score)
}

dataset_keys <- function(df) {
  df |>
    select(any_of(DATASET_KEY_COLS)) |>
    distinct()
}

alias_field_summary <- function(mdn, mdo, ml, mf, rdn, rdo, rl, rf) {
  changed <- c(
    if (!identical(mdn, rdn)) paste0("dataset_name: ", rdn, " -> ", mdn),
    if (!identical(mdo, rdo)) paste0("dataset_origin_name: ", rdo, " -> ", mdo),
    if (!identical(ml, rl)) paste0("language: ", rl, " -> ", ml),
    if (!identical(mf, rf)) paste0("form: ", rf, " -> ", mf)
  )
  str_c(changed, collapse = "; ")
}

#' Match manifest dataset rows to Redivis dataset rows (exact, then alias).
match_manifest_to_redivis <- function(manifest_dataset, redivis_datasets, aliases = empty_aliases()) {
  manifest_keys <- dataset_keys(manifest_dataset) |>
    mutate(manifest_row = row_number())
  redivis_keys <- dataset_keys(redivis_datasets) |>
    mutate(redivis_row = row_number())

  exact <- manifest_keys |>
    inner_join(redivis_keys, by = DATASET_KEY_COLS) |>
    mutate(
      manifest_row,
      redivis_row,
      match_type = "exact",
      dataset_name_manifest = dataset_name,
      dataset_origin_name_manifest = dataset_origin_name,
      language_manifest = language,
      form_manifest = form,
      dataset_name_redivis = dataset_name,
      dataset_origin_name_redivis = dataset_origin_name,
      language_redivis = language,
      form_redivis = form,
      alias_fields = NA_character_,
      .keep = "none"
    )

  remaining <- manifest_keys |>
    anti_join(exact, by = "manifest_row")

  alias_matches <- if (nrow(remaining) == 0L || nrow(aliases) == 0L) {
    tibble(
      manifest_row = integer(), redivis_row = integer(), match_type = character(),
      dataset_name_manifest = character(), dataset_origin_name_manifest = character(),
      language_manifest = character(), form_manifest = character(),
      dataset_name_redivis = character(), dataset_origin_name_redivis = character(),
      language_redivis = character(), form_redivis = character(),
      alias_fields = character()
    )
  } else {
    map(seq_len(nrow(remaining)), \(i) {
      m <- remaining[i, ]
      lookup <- translate_dataset_keys(m, aliases, "to_redivis")
      # Redivis may hold only some fields under legacy names, so also try the
      # untranslated keys. One manifest origin may stand for several Redivis
      # origins (one per form); try each and let `form` pick the match.
      lookup <- bind_rows(lookup, m) |>
        select(all_of(DATASET_KEY_COLS)) |>
        distinct()
      cands <- aliases |>
        filter(
          field == "dataset_origin_name",
          manifest_value == m$dataset_origin_name
        ) |>
        pull(redivis_value)
      if (length(cands)) {
        lookup <- lookup |>
          select(-dataset_origin_name) |>
          distinct() |>
          cross_join(tibble(dataset_origin_name = cands))
      }
      hit <- redivis_keys |>
        inner_join(lookup, by = DATASET_KEY_COLS)
      if (nrow(hit) == 0L) return(NULL)
      if (nrow(hit) > 1L) {
        warning(
          "Multiple Redivis matches for manifest row ", m$manifest_row,
          call. = FALSE
        )
      }
      hit <- hit[1, ]
      tibble(
        manifest_row = m$manifest_row,
        redivis_row = hit$redivis_row,
        match_type = "alias",
        dataset_name_manifest = m$dataset_name,
        dataset_origin_name_manifest = m$dataset_origin_name,
        language_manifest = m$language,
        form_manifest = m$form,
        dataset_name_redivis = hit$dataset_name,
        dataset_origin_name_redivis = hit$dataset_origin_name,
        language_redivis = hit$language,
        form_redivis = hit$form,
        alias_fields = alias_field_summary(
          m$dataset_name, m$dataset_origin_name, m$language, m$form,
          hit$dataset_name, hit$dataset_origin_name, hit$language, hit$form
        )
      )
    }) |> list_rbind()
  }

  matches <- bind_rows(exact, alias_matches)

  unmatched_manifest <- manifest_keys |>
    anti_join(matches, by = "manifest_row")

  manifest_lang_form <- manifest_keys |> distinct(language, form)
  redivis_scope <- redivis_keys |>
    inner_join(manifest_lang_form, by = c("language", "form"), relationship = "many-to-many")

  unmatched_redivis <- redivis_scope |>
    anti_join(matches, by = "redivis_row")

  list(
    matches = matches,
    unmatched_manifest = unmatched_manifest,
    unmatched_redivis = unmatched_redivis
  )
}

#' Redivis administrations omit `dataset_origin_name`; attach it from children.
enrich_redivis_administrations <- function(existing) {
  admins <- existing$administrations
  if ("dataset_origin_name" %in% names(admins)) {
    return(admins)
  }
  if (is.null(existing$children) || !"child_id" %in% names(admins)) {
    return(admins)
  }
  admins |>
    left_join(
      existing$children |> distinct(child_id, dataset_origin_name),
      by = "child_id"
    )
}

filter_administrations <- function(admins, keys) {
  out <- admins |>
    filter(
      dataset_name == keys$dataset_name,
      language == keys$language,
      form == keys$form
    )
  if ("dataset_origin_name" %in% names(out) && !is.na(keys$dataset_origin_name)) {
    out <- out |> filter(dataset_origin_name == keys$dataset_origin_name)
  }
  out
}

score_distribution <- function(admins, col) {
  vals <- suppressWarnings(as.integer(admins[[col]]))
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0L) {
    return(tibble(score = integer(), n = integer()))
  }
  tibble(score = vals) |>
    count(score, name = "n") |>
    arrange(score)
}

score_distribution_diff <- function(ingest_admins, redivis_admins, col) {
  ing <- score_distribution(ingest_admins, col)
  red <- score_distribution(redivis_admins, col)
  if (nrow(ing) == 0L && nrow(red) == 0L) {
    return(list(
      applicable = FALSE,
      equivalent = NA,
      max_abs_delta = 0L,
      n_diff_scores = 0L,
      table = tibble(
        score = integer(), n_ingest = integer(), n_redivis = integer(), delta = integer()
      )
    ))
  }
  table <- full_join(ing, red, by = "score", suffix = c("_ingest", "_redivis")) |>
    mutate(
      n_ingest = replace_na(n_ingest, 0L),
      n_redivis = replace_na(n_redivis, 0L),
      delta = n_ingest - n_redivis
    ) |>
    arrange(score)
  list(
    applicable = TRUE,
    equivalent = all(table$delta == 0L),
    max_abs_delta = max(abs(table$delta)),
    n_diff_scores = sum(table$delta != 0L),
    table = table
  )
}

compare_vocab_distributions <- function(
    ingest_admins,
    redivis_admins,
    form_type = NULL,
    collects_comprehension = FALSE
) {
  prod <- score_distribution_diff(ingest_admins, redivis_admins, "production")
  comp <- if (
    !isTRUE(collects_comprehension) &&
      !is.null(form_type) &&
      form_type == "WS"
  ) {
    list(
      applicable = FALSE,
      equivalent = NA,
      max_abs_delta = 0L,
      n_diff_scores = 0L,
      table = tibble(
        score = integer(), n_ingest = integer(), n_redivis = integer(), delta = integer()
      )
    )
  } else {
    score_distribution_diff(ingest_admins, redivis_admins, "comprehension")
  }
  list(production = prod, comprehension = comp)
}

dataset_row_for_match <- function(new_parts, m) {
  new_parts$dataset |>
    filter(
      dataset_name == m$dataset_name_manifest,
      dataset_origin_name == m$dataset_origin_name_manifest,
      language == m$language_manifest,
      form == m$form_manifest
    ) |>
    slice(1)
}

form_type_for_match <- function(new_parts, m) {
  hit <- dataset_row_for_match(new_parts, m)
  if (nrow(hit)) hit$form_type[[1]] else NA_character_
}

collects_comprehension_for_match <- function(new_parts, m) {
  hit <- dataset_row_for_match(new_parts, m)
  if (nrow(hit) && "collects_comprehension" %in% names(hit)) {
    isTRUE(hit$collects_comprehension[[1]])
  } else {
    identical(as.character(form_type_for_match(new_parts, m)), "WG")
  }
}

compare_matched_vocab_distributions <- function(existing, new_parts, matches) {
  if (nrow(matches) == 0L) {
    return(list(summary = tibble(), diffs = tibble()))
  }

  parts <- map(seq_len(nrow(matches)), \(i) {
    m <- matches[i, ]
    ingest_keys <- m |>
      mutate(
        dataset_name = dataset_name_manifest,
        dataset_origin_name = dataset_origin_name_manifest,
        language = language_manifest,
        form = form_manifest,
        .keep = "none"
      )
    redivis_keys <- m |>
      mutate(
        dataset_name = dataset_name_redivis,
        dataset_origin_name = dataset_origin_name_redivis,
        language = language_redivis,
        form = form_redivis,
        .keep = "none"
      )
    ingest_admins <- filter_administrations(new_parts$administrations, ingest_keys)
    redivis_admins <- filter_administrations(existing$administrations, redivis_keys)
    dist <- compare_vocab_distributions(
      ingest_admins,
      redivis_admins,
      form_type = form_type_for_match(new_parts, m),
      collects_comprehension = collects_comprehension_for_match(new_parts, m)
    )
    summary <- tibble(
      production_equivalent = dist$production$equivalent,
      production_max_abs_delta = dist$production$max_abs_delta,
      production_n_diff_scores = dist$production$n_diff_scores,
      comprehension_equivalent = dist$comprehension$equivalent,
      comprehension_max_abs_delta = dist$comprehension$max_abs_delta,
      comprehension_n_diff_scores = dist$comprehension$n_diff_scores
    )
    diffs <- bind_rows(
      if (dist$production$applicable) {
        dist$production$table |> mutate(score_type = "production")
      },
      if (dist$comprehension$applicable) {
        dist$comprehension$table |> mutate(score_type = "comprehension")
      }
    ) |>
      filter(delta != 0L) |>
      mutate(
        dataset_name_manifest = m$dataset_name_manifest,
        dataset_origin_name_manifest = m$dataset_origin_name_manifest,
        language_manifest = m$language_manifest,
        form_manifest = m$form_manifest,
        dataset_name_redivis = m$dataset_name_redivis,
        dataset_origin_name_redivis = m$dataset_origin_name_redivis,
        language_redivis = m$language_redivis,
        form_redivis = m$form_redivis,
        match_type = m$match_type,
        alias_fields = m$alias_fields
      )
    list(summary = summary, diffs = diffs)
  })

  list(
    summary = bind_rows(map(parts, "summary")),
    diffs = bind_rows(map(parts, "diffs"))
  )
}

count_manifest_metrics <- function(new_parts, keys) {
  map(seq_len(nrow(keys)), \(i) {
    k <- keys[i, ]
    admins <- filter_administrations(new_parts$administrations, k)
    n_admins_val <- new_parts$dataset |>
      filter(
        dataset_name == k$dataset_name,
        dataset_origin_name == k$dataset_origin_name,
        language == k$language,
        form == k$form
      ) |>
      pull(n_admins)
    tibble(
      ingest_administrations = nrow(admins),
      ingest_children = admins |> distinct(across(all_of(CHILD_KEY_COLS))) |> nrow(),
      ingest_n_admins = if (length(n_admins_val)) n_admins_val[[1]] else NA_real_
    )
  }) |> list_rbind()
}

count_redivis_metrics <- function(existing, keys) {
  map(seq_len(nrow(keys)), \(i) {
    k <- keys[i, ]
    admins <- filter_administrations(existing$administrations, k)
    children <- existing$children |>
      filter(child_id %in% admins$child_id)
    n_admins_val <- existing$datasets |>
      filter(
        dataset_name == k$dataset_name,
        dataset_origin_name == k$dataset_origin_name,
        language == k$language,
        form == k$form
      ) |>
      pull(n_admins)
    tibble(
      redivis_administrations = nrow(admins),
      redivis_children = n_distinct(children$child_id),
      redivis_n_admins = if (length(n_admins_val)) n_admins_val[[1]] else NA_real_
    )
  }) |> list_rbind()
}

#' Compare manifest ingest to Redivis before merge.
compare_manifest_to_redivis <- function(
    existing,
    new_parts,
    aliases = empty_aliases(),
    manifest_dataset = new_parts$dataset
) {
  existing$administrations <- enrich_redivis_administrations(existing)

  matching <- match_manifest_to_redivis(
    manifest_dataset,
    existing$datasets,
    aliases
  )

  comparison <- tibble()
  score_distribution_diffs <- tibble()

  if (nrow(matching$matches) > 0L) {
    manifest_for_metrics <- matching$matches |>
      mutate(
        dataset_name = dataset_name_manifest,
        dataset_origin_name = dataset_origin_name_manifest,
        language = language_manifest,
        form = form_manifest,
        .keep = "none"
      )
    redivis_for_metrics <- matching$matches |>
      mutate(
        dataset_name = dataset_name_redivis,
        dataset_origin_name = dataset_origin_name_redivis,
        language = language_redivis,
        form = form_redivis,
        .keep = "none"
      )

    vocab <- compare_matched_vocab_distributions(
      existing, new_parts, matching$matches
    )

    comparison <- matching$matches |>
      bind_cols(count_manifest_metrics(new_parts, manifest_for_metrics)) |>
      bind_cols(count_redivis_metrics(existing, redivis_for_metrics)) |>
      bind_cols(vocab$summary) |>
      mutate(
        administration_delta = ingest_administrations - redivis_administrations,
        children_delta = ingest_children - redivis_children,
        n_admins_delta = ingest_n_admins - redivis_n_admins,
        equivalent = administration_delta == 0L &
          children_delta == 0L &
          (is.na(n_admins_delta) | n_admins_delta == 0) &
          (is.na(production_equivalent) | production_equivalent) &
          (is.na(comprehension_equivalent) | comprehension_equivalent)
      )

    score_distribution_diffs <- vocab$diffs
  }

  list(
    comparison = comparison,
    score_distribution_diffs = score_distribution_diffs,
    unmatched_manifest = matching$unmatched_manifest,
    unmatched_redivis = matching$unmatched_redivis,
    aliases = aliases
  )
}

format_alias_rename <- function(row) {
  if (is.na(row$alias_fields) || row$alias_fields == "") {
    return(paste0(
      row$dataset_name_manifest, " / ", row$language_manifest, " ", row$form_manifest
    ))
  }
  paste0(
    row$dataset_name_manifest, " / ", row$language_manifest, " ", row$form_manifest,
    "  [", row$alias_fields, "]"
  )
}

#' Print a human-readable pre-merge equivalence report.
print_dataset_equivalence <- function(report) {
  cmp <- report$comparison
  if (nrow(cmp) > 0L) {
    message("Dataset equivalence (ingest vs Redivis):")
    walk(seq_len(nrow(cmp)), \(i) {
      r <- cmp[i, ]
      label <- format_alias_rename(r)
      status <- if (isTRUE(r$equivalent)) "OK" else "MISMATCH"
      if (!isTRUE(r$equivalent)) {
        score_bits <- c(
          if (!is.na(r$administration_delta) && r$administration_delta != 0) {
            paste0("admins delta ", r$administration_delta)
          },
          if (!is.na(r$children_delta) && r$children_delta != 0) {
            paste0("children delta ", r$children_delta)
          },
          if (isFALSE(r$production_equivalent)) {
            paste0(
              "production distribution differs (",
              r$production_n_diff_scores, " score value(s), max delta ",
              r$production_max_abs_delta, ")"
            )
          },
          if (isFALSE(r$comprehension_equivalent)) {
            paste0(
              "comprehension distribution differs (",
              r$comprehension_n_diff_scores, " score value(s), max delta ",
              r$comprehension_max_abs_delta, ")"
            )
          }
        )
        detail <- paste(score_bits, collapse = "; ")
      } else {
        detail <- paste0(
          "admins ", r$ingest_administrations,
          if (isTRUE(r$production_equivalent)) "; production OK" else "",
          if (isTRUE(r$comprehension_equivalent)) "; comprehension OK" else ""
        )
      }
      message(
        "  ", status, ": ", label,
        " — ", detail
      )
      if (identical(r$match_type, "alias")) {
        message("    matched via alias (Redivis: ", r$dataset_name_redivis,
                " / ", r$language_redivis, " ", r$form_redivis, ")")
      }
    })
  }

  if (nrow(report$unmatched_manifest) > 0L) {
    message(
      "Manifest datasets with no Redivis match (", nrow(report$unmatched_manifest), "):"
    )
    walk(seq_len(nrow(report$unmatched_manifest)), \(i) {
      r <- report$unmatched_manifest[i, ]
      message(
        "  NEW? ", r$dataset_name, " / ", r$language, " ", r$form,
        " (", r$dataset_origin_name, ")"
      )
    })
  }

  if (nrow(report$unmatched_redivis) > 0L) {
    message(
      "Redivis datasets in manifest language/form scope with no ingest match (",
      nrow(report$unmatched_redivis), "):"
    )
    walk(seq_len(nrow(report$unmatched_redivis)), \(i) {
      r <- report$unmatched_redivis[i, ]
      message(
        "  OLD? ", r$dataset_name, " / ", r$language, " ", r$form,
        " (", r$dataset_origin_name, ")"
      )
    })
  }

  invisible(report)
}

write_dataset_equivalence_report <- function(report, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- list()
  if (nrow(report$comparison) > 0L) {
    paths$comparison <- file.path(out_dir, "dataset_equivalence.csv")
    write_csv(report$comparison, paths$comparison, na = "")
  }
  if (!is.null(report$score_distribution_diffs) && nrow(report$score_distribution_diffs) > 0L) {
    paths$score_distribution_diffs <- file.path(out_dir, "score_distribution_diffs.csv")
    write_csv(report$score_distribution_diffs, paths$score_distribution_diffs, na = "")
  }
  if (nrow(report$unmatched_manifest) > 0L) {
    paths$unmatched_manifest <- file.path(out_dir, "unmatched_manifest.csv")
    write_csv(report$unmatched_manifest, paths$unmatched_manifest, na = "")
  }
  if (nrow(report$unmatched_redivis) > 0L) {
    paths$unmatched_redivis <- file.path(out_dir, "unmatched_redivis.csv")
    write_csv(report$unmatched_redivis, paths$unmatched_redivis, na = "")
  }
  paths
}
