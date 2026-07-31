.libPaths(c(normalizePath("r-library"), .libPaths()))
suppressPackageStartupMessages({library(readr); library(dplyr); library(pls)})

pkg <- "four_model_nitrate_package"
dir.create(file.path(pkg, "models"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(pkg, "data"), showWarnings = FALSE)
dir.create(file.path(pkg, "results"), showWarnings = FALSE)
dir.create(file.path(pkg, "figures"), showWarnings = FALSE)

bands <- c("B2","B3","B4","B5","B6","B7","B8","B8A","B11","B12")
pro_cols <- c("N_leaf","Cab","Car","Anth","Cw","Protein","CBC","LAI",
              "Leaf_angle","Hotspot","Soil_brightness","Soil_moisture_mix",
              "LMA_PRO","Narea_from_protein")
sat <- read_csv("analysis_outputs/sentinel2_plot_features.csv", show_col_types = FALSE)
pro <- read_csv("analysis_outputs/prosail_pro_retrieved_parameters.csv", show_col_types = FALSE)
dat <- left_join(sat, pro, by = c("Field","FieldNo","Date"))

raw_formula <- as.formula(paste("Nitrate ~", paste(bands, collapse="+")))
pro_formula <- as.formula(paste("Nitrate ~", paste(c(bands,pro_cols), collapse="+")))
raw_model <- plsr(raw_formula, data=dat, ncomp=4, scale=TRUE, validation="none")
pro_model <- plsr(pro_formula, data=dat, ncomp=4, scale=TRUE, validation="none")
saveRDS(raw_model, file.path(pkg,"models","sentinel2_raw_pls.rds"))
saveRDS(pro_model, file.path(pkg,"models","sentinel2_prosail_pro_pls.rds"))
write_csv(data.frame(variable=bands), file.path(pkg,"models","sentinel2_raw_features.csv"))
write_csv(data.frame(variable=c(bands,pro_cols)),
          file.path(pkg,"models","sentinel2_prosail_pro_features.csv"))

files <- c(
  "fieldshp/final_dataset_indices_LMA_EWT_canopy.csv",
  "fieldshp/final_dataset_indices_LMA_EWT_leaves.csv",
  "analysis_outputs/sentinel2_plot_features.csv",
  "analysis_outputs/prosail_pro_retrieved_parameters.csv"
)
file.copy(files, file.path(pkg,"data",basename(files)), overwrite=TRUE)

oof <- read_csv("analysis_outputs/four_way_oof_predictions.csv", show_col_types=FALSE)
for (name in c("Sentinel-2 raw bands","Sentinel-2 + PROSAIL-PRO")) {
  z <- oof %>% filter(model==name) %>% select(observed,predicted)
  write_csv(z,file.path(pkg,"results",
    ifelse(name=="Sentinel-2 raw bands","sentinel2_raw_cv_predictions.csv",
           "sentinel2_prosail_pro_cv_predictions.csv")))
}
