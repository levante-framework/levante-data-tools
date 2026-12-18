library(tidyverse)
library(redivis)
library(glue)
library(levantemodels)
library(here)

# shared task_code -> task_label/task_category (task_info) and task_id (task_ids)
source(here("..", "levante-data-meta", "task_info.R"))

# reads the models from the next version, which upload_registry.R filled with
# the scoring models (and only those), and adds its table to it; release once
# afterwards
scoring_dataset <- redivis$organization("levante")$dataset("levante_metadata_scoring:e97h")
scoring_dataset <- scoring_dataset$create_next_version(if_not_exists = TRUE)

registry_dir <- scoring_dataset$table("model_registry:rqwv")$to_directory()
registry_tbl <- scoring_dataset$table("model_registry:rqwv")$to_tibble()

# model spec from each file's path in the registry,
# {task}/{model_set}/{subset}/{task}_{itemtype}_{nfact}[_{invariance}].rds
registry_mods <- registry_tbl |>
  select(file_name, file_id, added_at) |>
  mutate(spec = str_match(file_name, "^([^/]+)/([^/]+)/([^/]+)/[^_/]+_([^_]+)_([^_]+)(?:_([^_]+))?\\.rds$")) |>
  mutate(item_task = spec[, 2], model_set = spec[, 3], subset = spec[, 4],
         itemtype = spec[, 5], nfact = spec[, 6], invariance = spec[, 7]) |>
  select(-spec)
stopifnot("registry has files not named by model spec" = !anyNA(registry_mods$item_task))

registry_recs <- registry_mods$file_name |>
  map(\(mod_filename) get_registry_file(mod_filename, registry_dir))

mod_coefs <- \(mod_rec, item_sep = "-") {
  n_resp <- response_counts(mod_rec) |>
    group_by(item) |>
    summarise(n_responses = sum(n_responses))
  levantemodels:::model_vals(mod_rec) |>
    as_tibble() |>
    filter(group != "GROUP", item != "GROUP") |>
    select(group, item, name, value) |>
    pivot_wider(names_from = name, values_from = value) |>
    left_join(n_resp) |>
    mutate(item = str_remove(item, glue("{item_sep}[0-9]+$"))) |>
    group_by(group, item, d, a1, g) |>
    summarise(n_responses = sum(n_responses), .groups = "drop") |>
    select(item_uid = item, n_responses, d, a1, g) |>
    distinct() |>
    mutate(difficulty = -d / a1) |>
    arrange(difficulty) |>
    mutate(model_n_runs = sum(run_counts(mod_rec)$n_runs))
}

registry_mods$params <- map(registry_recs, mod_coefs)
scoring_params_tbl <- registry_mods |>
  unnest(params) |>
  select(task_code = item_task, item_uid, n_responses,
         difficulty, discrimination = a1, guessing = g,
         model_set, subset, itemtype, nfact, invariance, model_n_runs,
         file_name, file_id, added_at) |>
  mutate(across(c(difficulty, discrimination, guessing), \(x) round(x, 2)),
         n_responses = as.integer(n_responses)) |>
  distinct() |>
  arrange(item_uid)

corpus <- fetch_corpus_items() |> distinct()
item_metadata <- corpus |>
  select(item_uid_join = item_uid, item_group = group,
         item_entry = entry, item_group_label = group_label)
  
item_parameters <- scoring_params_tbl |>
  # rename(n_factors = nfact, model_registry = redivis_source) |>
  mutate(item_uid_join = item_uid |>
           str_remove("_v2_[0-9]+ms") |>
           str_remove("_start|_stay|_switch") |>
           str_remove("_[0-9]m[0-9]n") |>
           str_replace("(?<=sds_same_).*", "same") |>
           str_remove("story[0-9]+_")) |>
  left_join(item_metadata) |>
  left_join(task_ids, by = "task_code") |>
  left_join(task_info, by = "task_code") |>
  arrange(item_uid) |>
  select(-item_uid_join) |>
  select(task_category, task_label, task_id, task_code, contains("item_"), everything())

params_table <- scoring_dataset$table("item_parameters:4cvk")
params_table$update(upload_merge_strategy = "replace")
params_table$upload("item_parameters")$create(item_parameters, if_not_exists = FALSE, rename_on_conflict = TRUE)
