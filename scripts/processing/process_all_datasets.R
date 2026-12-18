library(redivis)
library(glue)
library(purrr)

source("scripts/utils/list_datasets.R")

# datasets to process: names given as arguments, otherwise all raw datasets
args <- commandArgs(trailingOnly = TRUE)
datasets <- if (length(args) > 0) args else list_raw_datasets()

# connect to processing workflow and processing notebook
# (workflow given as "owner.name:id", default levante.process_dataset:zr0v)
wf_ref <- Sys.getenv("PROCESS_WORKFLOW", "levante.process_dataset:zr0v")
wf <- redivis$user(str_extract(wf_ref, "^[^.]+"))$workflow(str_remove(wf_ref, "^[^.]+\\."))
nb <- wf$list_notebooks() |> keep(\(n) n$properties$name == "process_dataset") |> first()

# update all workflow datasources to current version
wf_ds <- wf$list_datasources()
walk(wf_ds, \(ds) ds$get())
walk(wf_ds, \(ds) ds$update(version = "current"))

# extract workflow datasource that's *not* metadata (i.e. actual dataset)
ds_names <- wf_ds |> map(\(ds) ds$properties$sourceDataset$name)
wf_data <- wf_ds[[which(!str_detect(ds_names, "metadata"))]]

# a dataset is empty if every table has only the placeholder schema row
is_empty_dataset <- \(ds_name) {
  ds <- redivis$organization("levante")$dataset(ds_name)
  n_rows <- map_dbl(ds$list_tables(), \(t) t$properties$numRows)
  all(n_rows <= 1)
}

process_dataset <- \(ds_name) {
  if (is_empty_dataset(ds_name)) {
    message(glue("Skipping empty dataset {ds_name}"))
    return(invisible(NULL))
  }
  message(glue("Processing dataset {ds_name}..."))
  # replace datasource with dataset from given name
  wf_data$update(source_dataset = paste0("levante.", ds_name))
  # run processing notebook
  nb$run()
  # release the next version of the processed dataset that the notebook wrote
  out_ds <- redivis$organization("levante")$dataset(str_remove(ds_name, "-raw$"))
  out_ds$release()
  message(glue("Released {str_remove(ds_name, '-raw$')}"))
}

# process each dataset
walk(datasets, process_dataset)
