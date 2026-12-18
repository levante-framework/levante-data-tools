library(redivis)
library(glue)
library(purrr)

datasets <- list_raw_datasets()

# connect to processing workflow and processing notebook
wf <- redivis$user("levante")$workflow("process_dataset:zr0v")

# update all workflow datasources to current version
wf_ds <- wf$list_datasources()
walk(wf_ds, \(ds) ds$get())
walk(wf_ds, \(ds) ds$update(version = "current"))

# extract workflow datasource that's *not* metadata (i.e. actual dataset)
ds_names <- wf_ds |> map(\(ds) ds$properties$sourceDataset$name)
wf_data <- wf_ds[[which(!str_detect(ds_names, "metadata"))]]

process_dataset <- \(ds_name) {
  message(glue("Processing dataset {ds_name}..."))
  # replace datasource with dataset from given name
  wf_data$update(source_dataset = paste0("levante.", ds_name))
  # run processing notebook
  nb <- wf$notebook("process_dataset:4k9f")
  nb$run()
}

# process each dataset
walk(datasets, process_dataset)
