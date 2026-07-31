.libPaths(c(normalizePath("r-library"), .libPaths()))
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(h2o)
})

pkg <- "four_model_nitrate_package"
dir.create(pkg, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(pkg, "models"), showWarnings = FALSE)
dir.create(file.path(pkg, "data"), showWarnings = FALSE)
dir.create(file.path(pkg, "results"), showWarnings = FALSE)

prepare <- function(path) {
  d <- read_csv(path, show_col_types = FALSE)
  excluded <- c("Point_ID", "Nitrate", "DryWeight", "FreshWeight",
                "LeafArea_cm2", "WaterContent", "LMA", "EWT", "N (Kg/ha)")
  x <- setdiff(names(d), excluded)
  list(data = d %>% select(all_of(c("Point_ID", "Nitrate", x))), x = x)
}

tryCatch(h2o.shutdown(prompt = FALSE), error = function(e) NULL)
h2o.init(nthreads = 4, max_mem_size = "6G", strict_version_check = FALSE)

fit_h2o <- function(scale, path, selector) {
  z <- prepare(path)
  hf <- as.h2o(z$data)
  aml <- h2o.automl(
    x = z$x, y = "Nitrate", training_frame = hf, nfolds = 5,
    max_runtime_secs = 300, max_models = 15, sort_metric = "RMSE",
    exclude_algos = "DeepLearning", keep_cross_validation_predictions = TRUE,
    seed = 123
  )
  model <- selector(aml)
  cv <- as.data.frame(h2o.cross_validation_holdout_predictions(model))[[1]]
  y <- z$data$Nitrate
  perf <- data.frame(
    model = scale, algorithm = model@algorithm, model_id = model@model_id,
    RMSE = sqrt(mean((y-cv)^2)), MAE = mean(abs(y-cv)),
    R2 = 1-sum((y-cv)^2)/sum((y-mean(y))^2)
  )
  native_dir <- normalizePath(file.path(pkg, "models"), mustWork = TRUE)
  binary <- h2o.saveModel(model, path = native_dir, force = TRUE)
  mojo <- tryCatch(h2o.download_mojo(model, path = native_dir, get_genmodel_jar = TRUE),
                   error = function(e) NA_character_)
  write_csv(data.frame(observed=y, predicted=cv),
            file.path(pkg, "results", paste0(gsub(" ","_",tolower(scale)), "_cv_predictions.csv")))
  write_csv(data.frame(variable=z$x),
            file.path(pkg, "models", paste0(gsub(" ","_",tolower(scale)), "_features.csv")))
  write_csv(as.data.frame(aml@leaderboard),
            file.path(pkg, "results", paste0(gsub(" ","_",tolower(scale)), "_leaderboard.csv")))
  perf$binary_path <- basename(binary); perf$mojo_path <- basename(mojo)
  perf
}

canopy_perf <- fit_h2o(
  "Canopy ASD", "fieldshp/final_dataset_indices_LMA_EWT_canopy.csv",
  function(aml) aml@leader
)
leaf_perf <- fit_h2o(
  "Leaf ASD", "fieldshp/final_dataset_indices_LMA_EWT_leaves.csv",
  function(aml) {
    ids <- as.data.frame(aml@leaderboard)$model_id
    id <- ids[grepl("^GBM_3_", ids)][1]
    if (is.na(id)) stop("GBM_3 model not found")
    h2o.getModel(id)
  }
)
write_csv(bind_rows(canopy_perf, leaf_perf),
          file.path(pkg, "results", "asd_selected_model_performance.csv"))
h2o.shutdown(prompt = FALSE)
