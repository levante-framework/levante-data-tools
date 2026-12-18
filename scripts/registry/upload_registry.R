library(redivis)
library(dplyr)
library(purrr)
library(glue)
library(levantemodels)

# uploads the model records that the scoring table selects (not the whole
# registry: full registries are kept in levante_metadata_calibration) to the
# next version of levante_metadata_scoring. sync the scoring table to the next
# version first (sync_table.R scoring_table), and run sanitize_registry.R.

scoring_dataset <- redivis$organization("levante")$dataset("levante_metadata_scoring:e97h")
scoring_dataset <- scoring_dataset$create_next_version(if_not_exists = TRUE)
registry_table <- scoring_dataset$table("model_registry:rqwv")

# sanitized model records, without calibration data
regdir <- "../levante-calibration/calibration/stage2b_items/02_scoring_outputs/model_registry_sanitized"

# models selected by the scoring table, except rows that take their model from
# another registry version
scoring_table <- scoring_dataset$table("scoring_models:t416")$to_tibble()
if ("registry_version" %in% names(scoring_table)) {
  scoring_table <- scoring_table |> filter(is.na(registry_version))
}
selected_files <- scoring_table |>
  select(-any_of(c("language", "task_id"))) |>
  distinct() |>
  as.list() |> transpose() |>
  map_chr(\(spec) as.character(model_spec_filename(spec))) |>
  unique() |> sort()

missing_files <- selected_files[!file.exists(file.path(regdir, selected_files))]
if (length(missing_files) > 0) {
  stop(glue("Model records not in {regdir}:\n{paste(missing_files, collapse = '\n')}"))
}

message(glue("Uploading {length(selected_files)} model records:\n{paste(selected_files, collapse = '\n')}"))
regfiles <- map(selected_files, \(f) list(name = f, path = file.path(regdir, f)))

# delete existing files in GUI first, no file delete API call
registry_table$add_files(files = regfiles)

# not released here: update_registry_params.R and
# update_registry_group_params.R add their tables to the same next version,
# which is then released once (see README)
