# Four-model nitrate prediction package

## Citation

If you use this code or data, please cite:

Bai D., Li D., Mokhtari A., Xu X. & Yu K. (in press). A satellite based
physics-informed AI framework for optimizing winter wheat nitrogen
recommendations. *npj Sustainable Agriculture* (accepted 14 December 2026).

## Final model selection

1. **Leaf ASD:** user-selected H2O `GBM_3` model.
2. **Canopy ASD:** top-ranked H2O GLM.
3. **Sentinel-2 raw bands:** four-component PLS using B2, B3, B4, B5, B6,
   B7, B8, B8A, B11, and B12.
4. **Sentinel-2 + PROSAIL-PRO:** four-component PLS using the ten raw bands
   plus retrieved PROSAIL-PRO auxiliary parameters.

## Cross-validated performance

| Model | Validation | R² | RMSE | MAE |
|---|---|---:|---:|---:|
| Leaf ASD — GBM_3 | Random row-wise 5-fold CV | 0.588 | 0.563 | 0.466 |
| Canopy ASD — GLM | Random row-wise 5-fold CV | 0.075 | 0.843 | 0.708 |
| Sentinel-2 raw bands — PLS | Grouped CV by site-field | 0.292 | 0.738 | 0.639 |
| Sentinel-2 + PROSAIL-PRO — PLS | Grouped CV by site-field | 0.461 | 0.644 | 0.556 |

Machine-readable values are in `results/four_model_performance.csv`.

## 2025 field-scale agronomic validation

The Roggenstein comparison used six winter-wheat cultivars. Conventional
farmer practice applied 215.0 kg N ha-1, whereas the precision recommendation
applied 147-179 kg N ha-1 (mean 163.3 kg N ha-1). Mean N input was therefore
reduced by 51.7 kg N ha-1 (24.0%). Mean grain yield was 64.95 dt ha-1 under
farmer practice and 64.36 dt ha-1 under precision management (-0.9%).

The data, reproducible R script, PNG, and vector PDF are stored in
`实测验证/`. The comparison has one treatment observation per cultivar and no
within-cultivar treatment replication, so it is preliminary field evidence,
not a definitive equivalence trial. Grain protein was lower under precision
management (13.17% versus 14.58%).

The updated tracked-and-commented deliverables are:

- `D.2.3_FOUR_MODEL_AND_FIELD_VALIDATION_TRACKED_COMMENTED.docx`
- `D2.4_FOUR_MODEL_AND_FIELD_VALIDATION_TRACKED_COMMENTED.docx`

## Run predictions

From the project root:

```bash
Rscript four_model_nitrate_package/predict_four_models.R leaf INPUT.csv OUTPUT.csv
Rscript four_model_nitrate_package/predict_four_models.R canopy INPUT.csv OUTPUT.csv
Rscript four_model_nitrate_package/predict_four_models.R satellite INPUT.csv OUTPUT.csv
Rscript four_model_nitrate_package/predict_four_models.R satellite_prosail INPUT.csv OUTPUT.csv
```

Input columns must match the corresponding file in `models/*_features.csv`.
The output is the input table plus `Nitrate_prediction`.

## Recreate the four-panel figure

```bash
Rscript analysis/create_four_panel_figure.R four_model_nitrate_package
```

## Validation caveat

The ASD metrics use random row-wise five-fold H2O cross-validation of 144
point observations. The satellite metrics use 48 plot-date records with
site-field grouped folds. The four-panel chart is therefore a model summary,
not a strictly identical-fold comparison.
