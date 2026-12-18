# LEVANTE data tools

This repo contains a bunch of scripts that are used to perform various data flow
tasks.

## Variable metadata

Scripts that read data from an Airtable table and use it to update the variable
metadata for a defined set of Redivis datasets.

```
# update variable metadata for all "processed" datasets
Rscript scripts/metadata/sync_metadata_processed.R
```

```
# update variable metadata for all "raw" datasets
Rscript scripts/metadata/sync_metadata_raw.R
```

## Tables

The `sync_table.R` script reads data from an Airtable table and uploads it to
Redivis table. The specific set of possible sync operations is defined in
`sync_tables.yaml`. Each operation is specified with the following fields:

- `name`: Key identifying operation
- `src_base`: ID of source Airtable base
- `src_table`: ID of source Airtable table
- `src_view`: (optional) Name of source Airtable view
- `export_fields`: List of fields to export
- `target_dataset`: Qualified reference for target Redivis table
- `target_table`: Name or reference id for target Redivis table
- `fields_sort`: (optional) List of field(s) to sort output by
- `fields_unnest`: (optional) List of field(s) to unnest (e.g. fields that are
                   multiselects in Airtable and each selection value should get
                   its own row in Redivis); records where the field is empty
                   are kept, with the field as NA
- `fields_jsonify`: (optional) List of field(s) to jsonify (e.g. fields that are
                    rollups in Airtable and should by stored as JSON in Redivis)
- `field_tom_story`: (optional) Field holding a story number to insert into
                     theory of mind item UIDs (`tom_{group}_{entry}` becomes
                     `tom_story{story}_{group}_{entry}`); the field itself is
                     not exported

The script includes a rudimentary command line interface -- the first argument
(required) is the name of one of the defined sync operations, and the second
argument (optional) is a boolean indicating whether to release the updated
Redivis dataset (default to false).

```
# sync table levante_metadata_scoring.scoring_models from Airtable
Rscript scripts/sync_table/sync_table.R scoring_table
```

```
# sync each table in levante_metadata_items from Airtable
Rscript scripts/sync_table/sync_table.R corpus_items
Rscript scripts/sync_table/sync_table.R exclusions
Rscript scripts/sync_table/sync_table.R survey_items
Rscript scripts/sync_table/sync_table.R item_mapping_fields
Rscript scripts/sync_table/sync_table.R item_mapping_id
Rscript scripts/sync_table/sync_table.R item_mapping_trials
```

## Model registry

Scripts to perform various operations related to the model registry.

```
# sanitize the model records of the registry being released (drop their
# calibration data)
Rscript registry/sanitize_registry.R

# upload the model records selected by the scoring table (one row per task x
# language) to the levante_metadata_scoring model_registry folder; sync the
# scoring table first. the full registry is kept in levante_metadata_calibration.
# note: no redivis API call for deleting files, so need to first manually delete
# all existing files in the model_registry folder
Rscript registry/upload_registry.R
```

```
# internally synchronize levante_metadata_scoring by extracting parameters from
# the model files in the model_registry folder that are referenced in the
# levante_metadata_scoring.scoring_models table,
# plus adding item metadata from table levante_metadata_items.corpus_items,
# and updating table levante_metadata_scoring.item_parameters
Rscript registry/update_registry_params.R
```

```
# same, but extracting the group-level parameters (the latent mean and
# variance of each group) from the multigroup models and updating table
# levante_metadata_scoring.group_parameters
# note: single-group (by_language) models have these fixed at mean 0 / var 1
# by definition, so they are skipped
Rscript registry/update_registry_group_params.R
```

```
The upload and the two parameter scripts all write to the next version of
levante_metadata_scoring and don't release it, so the models, scoring table and
parameters are released together as one version. After the last of them,
review the next version and release it (in the Redivis GUI, or
`redivis$organization("levante")$dataset("levante_metadata_scoring:e97h", version = "next")$release()`).

```
# sync table levante_metadata_scoring.item_parameters *to* Airtable, tagging
# each row with the released version it comes from; run after the release
Rscript registry/update_corpus_params.R
```

## Combined data

Script to point the `update_levante_data_latest` Redivis workflow at the
current version of each of its datasources and then run its `stack tables`
notebook, which stacks the per-dataset tables into the combined
`levante_data_latest` tables. Run nightly by
`.github/workflows/update-data-latest.yaml`.

```
# update datasources and rebuild levante_data_latest
Rscript scripts/processing/update_data_latest.R
```
