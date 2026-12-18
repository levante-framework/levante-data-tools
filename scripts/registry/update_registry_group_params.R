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

# group-level parameters: the latent distribution of each group, i.e. the
# item == "GROUP" rows of mod2values that mod_coefs() drops. single-group
# (by_language) models have these fixed at mean 0 / var 1 by definition, so
# they contribute nothing and are skipped.
mod_group_coefs <- \(mod_rec) {
  if (model_class(mod_rec) != "MultipleGroupClass") return(NULL)
  stopifnot(mod_rec@nfact == 1)

  n_runs <- run_counts(mod_rec)

  n_resp <- response_counts(mod_rec) |>
    group_by(group) |>
    summarise(n_responses = sum(n_responses))

  model_vals(mod_rec) |>
    as_tibble() |>
    filter(item == "GROUP") |>
    select(group, name, value, est) |>
    pivot_wider(names_from = name, values_from = c(value, est)) |>
    transmute(group,
              group_mean = value_MEAN_1,
              group_var = value_COV_11,
              group_sd = sqrt(value_COV_11),
              mean_estimated = est_MEAN_1,
              var_estimated = est_COV_11) |>
    left_join(n_runs, by = "group") |>
    left_join(n_resp, by = "group") |>
    arrange(group_mean) |>
    mutate(model_n_runs = sum(run_counts(mod_rec)$n_runs))
}

registry_mods$group_params <- map(registry_recs, mod_group_coefs)
# unnest drops the NULL entries, i.e. the single-group models
scoring_group_params_tbl <- registry_mods |>
  unnest(group_params) |>
  select(task_code = item_task, group,
         group_mean, group_var, group_sd, mean_estimated, var_estimated,
         n_runs, n_responses,
         model_set, subset, itemtype, nfact, invariance, model_n_runs,
         file_name, file_id, added_at) |>
  mutate(across(c(group_mean, group_var, group_sd), \(x) round(x, 2)),
         across(c(n_runs, n_responses), as.integer)) |>
  distinct() |>
  arrange(task_code, group)

group_parameters <- scoring_group_params_tbl |>
  left_join(task_ids, by = "task_code") |>
  left_join(task_info, by = "task_code") |>
  select(task_category, task_label, task_id, task_code, everything())

group_params_table <- scoring_dataset$table("group_parameters:1yy8")
group_params_table$update(upload_merge_strategy = "replace")
group_params_table$upload("group_parameters")$create(group_parameters, if_not_exists = FALSE, rename_on_conflict = TRUE)
