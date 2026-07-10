# 在模型评估部分添加以下代码

# 方法1: 使用自定义交叉验证获取预测结果
set.seed(123)
folds <- createFolds(y_train, k = 10)

cv_predictions <- list()
for (i in 1:length(folds)) {
  # 划分训练集和验证集
  cv_train_idx <- unlist(folds[-i])
  cv_test_idx <- folds[[i]]
  
  X_cv_train <- X_train[cv_train_idx, ]
  y_cv_train <- y_train[cv_train_idx]
  X_cv_test <- X_train[cv_test_idx, ]
  y_cv_test <- y_train[cv_test_idx]
  
  # 使用最佳参数训练模型
  cv_model <- xgboost(
    data = as.matrix(X_cv_train),
    label = y_cv_train,
    nrounds = xgb_model$bestTune$nrounds,
    max_depth = xgb_model$bestTune$max_depth,
    eta = xgb_model$bestTune$eta,
    objective = "reg:squarederror",
    verbose = 0
  )
  
  # 预测并保存结果
  pred <- predict(cv_model, as.matrix(X_cv_test))
  cv_predictions[[i]] <- data.frame(
    Fold = paste0("Fold", i),
    Observed = y_cv_test,
    Predicted = pred,
    Type = "CV"
  )
}

# 合并所有预测结果
cv_results <- bind_rows(cv_predictions)
train_predictions <- predict(xgb_model, newdata = X_train)

all_results <- bind_rows(
  # 训练集结果
  data.frame(
    Type = "Training",
    Observed = y_train,
    Predicted = train_predictions,
    Fold = "Training"
  ),
  # 测试集结果
  data.frame(
    Type = "Test",
    Observed = y_test,
    Predicted = predictions,
    Fold = "Test"
  ),
  # 交叉验证结果
  cv_results
)

# 计算各数据集的性能指标
performance_metrics <- all_results %>%
  group_by(Type) %>%
  summarise(
    R2 = cor(Observed, Predicted)^2,
    RMSE = sqrt(mean((Observed - Predicted)^2)),
    MAE = mean(abs(Observed - Predicted)),
    .groups = 'drop'
  )

print(performance_metrics)

# 添加另一年数据
datafromanotheryear <- comparison_plot$data  # 确保这是你的另一年数据
# 为另一年数据添加必要的列
datafromanotheryear <- datafromanotheryear %>%
  mutate(
    Type = "Another Year",
    Fold = "Another_Year"
  )

# 合并所有数据（包括另一年数据）
all_results_with_another_year <- bind_rows(
  all_results,
  datafromanotheryear
)

# 计算包含另一年数据的性能指标
performance_metrics_full <- all_results_with_another_year %>%
  group_by(Type) %>%
  summarise(
    R2 = cor(Observed, Predicted)^2,
    RMSE = sqrt(mean((Observed - Predicted)^2)),
    MAE = mean(abs(Observed - Predicted)),
    .groups = 'drop'
  )

print(performance_metrics_full)

# 创建综合点图（包含另一年数据）
comprehensive_plot <- ggplot(all_results_with_another_year, 
                             aes(x = Observed, y = Predicted, color = Type, shape = Type)) +
  geom_point(alpha = 0.6, size = 4) +  # 增大点的大小
  geom_abline(intercept = 0, slope = 1, color = "red", linewidth = 1.5, linetype = "dashed") +
  geom_smooth(method = "lm", se = FALSE, aes(group = Type), linewidth = 1.2) +
  scale_color_manual(values = c("Training" = "#2E86AB", 
                                "Test" = "#A23B72", 
                                "CV" = "#F18F01",
                                "Another Year" = "#6A4C93")) +
  scale_shape_manual(values = c("Training" = 16, 
                                "Test" = 17, 
                                "CV" = 15,
                                "Another Year" = 18)) +
  labs(
       x = "Observed Biomass",
       y = "Predicted Biomass",
       color = "Dataset",
       shape = "Dataset") +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16.5),
    plot.subtitle = element_text(hjust = 0.5, size = 16.5),
    axis.title = element_text(size = 16.5),
    axis.text = element_text(size = 16.5),
    legend.title = element_text(size = 16.5),
    legend.text = element_text(size = 16.5),
    strip.text = element_text(size = 16.5),
    panel.grid = element_blank()
  )

# 添加性能指标标注（使用更大的字体）
performance_text_full <- performance_metrics_full %>%
  mutate(label = paste0(Type, ": R²=", round(R2, 3), ", RMSE=", round(RMSE, 3)))

comprehensive_plot <- comprehensive_plot +
  annotate("text", 
           x = min(all_results_with_another_year$Observed, na.rm = TRUE), 
           y = max(all_results_with_another_year$Predicted, na.rm = TRUE),
           label = paste(performance_text_full$label, collapse = "\n"),
           hjust = 0, vjust = 1, size = 5.5,  # 增大标注文字大小
           color = "black")

# 打印和保存图形
print(comprehensive_plot)

# 保存图形
ggsave('D:/N_needs/paper2_plot/reviseversion/comprehensive_validation_with_another_year26.png',
       plot = comprehensive_plot, dpi = 300, width = 12, height = 10, units = "in")
ggsave('D:/N_needs/paper2_plot/reviseversion/comprehensive_validation_with_another_year26.pdf',
       plot = comprehensive_plot, dpi = 300, width = 12, height = 10, units = "in")

# 创建分面版本（包含另一年数据）
faceted_plot <- ggplot(all_results_with_another_year, aes(x = Observed, y = Predicted, color = Type)) +
  geom_point(alpha = 0.6, size = 3) +
  geom_abline(intercept = 0, slope = 1, color = "red", linewidth = 1.2, linetype = "dashed") +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 1.1) +
  facet_wrap(~ Type, ncol = 2) +
  scale_color_manual(values = c("Training" = "#2E86AB", 
                                "Test" = "#A23B72", 
                                "CV" = "#F18F01",
                                "Another Year" = "#6A4C93")) +
  labs(title = "Model Performance by Dataset Type",
       x = "Observed Biomass",
       y = "Predicted Biomass") +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16.5),
    axis.title = element_text(size = 16.5),
    axis.text = element_text(size = 16.5),
    strip.text = element_text(size = 16.5),
    panel.grid = element_blank()
  )

print(faceted_plot)

# 保存分面图
# ggsave('D:/N_needs/paper2_plot/reviseversion/faceted_validation_with_another_year.png', 
#        plot = faceted_plot, dpi = 300, width = 14, height = 10, units = "in")