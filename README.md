Wordbank import
======

[Wordbank](http://wordbank.stanford.edu/) is an open database of children's vocabulary development, archiving data from the MacArthur-Bates Communicative Development Inventories (CDIs) contributed by researchers around the world.
This repository contains code for importing data into the Wordbank format as expected by the [Redivis](https://stanford.redivis.com/datasets/627v-9ewzpdvz0) database. 

## Structure

Scripts for import are contained in `import`.
Raw data files are contained in `raw_data`, with one folder per instrument (language x form); each instrument folder contains one instrument file `[<Lang>_<Form>].csv` and one triplet of `_data`, `_fields`, and `_values` CSV files per dataset. 

The root directory contains the following files:

- `categories.csv`: This records all the vocabulary categories and their lexical classes.
- `datasets.csv`: This is the main manifest that is trawled during ingestion; it contains one row per dataset.
- `merge_and_export.Rmd`: Rerunning this file reingests, harmonises, and exports the data.
- `run_merge.R`: This is an alternative method for `merge_and_export.Rmd` in a non-interactive setting.
- `dataset_aliases.csv`: Field-level renames between Redivis and the manifest, so that renamed datasets keep their existing IDs.

## Child IDs and `dataset_origin_name`

A `study_internal_id` identifies one child only within its `dataset_origin_name`, not within a `dataset_name`: many contributors reuse the same ID numbers across separate studies.
Joining on `dataset_name` + `study_internal_id` can therefore merge different children; use `child_id` instead, or join on `dataset_origin_name` + `study_internal_id`.

`child_id` is assigned per (`dataset_origin_name`, `study_internal_id`).
Rows of `datasets.csv` that contain the same children (e.g., a WG and a WS form from one longitudinal study) must share a `dataset_origin_name`, so that those children get a single `child_id`. Rows whose children are different must have different origin names.
Demographics (sex, race, ethnicity, birth order) must agree across a child's forms; a conflict stops the import and is logged to `export/demog_mismatch.csv`.

When renaming a `dataset_origin_name` that is already on Redivis, add a `dataset_origin_name` row to `dataset_aliases.csv` mapping each old name to the new one.
Existing `dataset_id`s and `data_id`s are kept. When several old children become one, the lowest `child_id` is kept and the others are listed in `export/retired_child_ids.csv`.

Each ingest writes `export/cross_origin_study_ids.csv`, which compares sex and birth order for IDs that recur across origin names within a `dataset_name` + language, and warns about pairs that look like the same children or cannot be told apart.
