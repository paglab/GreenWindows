# ---------------------------
# 1. 加载必要的包
# ---------------------------
library(rjags)    # 贝叶斯建模
library(coda)     # MCMC诊断
library(ggplot2)  # 可视化
library(dplyr)    # 数据处理
library(readxl)

# ---------------------------
# 2. 读取你的新数据
# ---------------------------
# 修改为你的文件路径
data <- read_excel("D:/OneDrive - TUM/TUM_PA_group/N_monitoring/DATAPROCESSING/氮估算代码/3_prosessing_data/phenet_2026-05-09/phenet_2026-05-09.xlsx")

# 检查原始数据结构
cat("原始数据列名:", colnames(data), "\n")
cat("原始数据维度:", dim(data), "\n")
print(head(data))

# 清理列名 - 移除NA或空字符串
clean_colnames <- make.names(colnames(data))
colnames(data) <- clean_colnames
cat("清理后的列名:", colnames(data), "\n")

# 方法1：如果列名是 "Nc" 和 "Biomass"
if("Nc" %in% colnames(data) & "Biomass" %in% colnames(data)) {
  data <- data %>% 
    rename(N = Nc, W = Biomass) %>%
    select(N, W)
 
# 方法2：如果列名是其他名称，或者只有两列
}else if(ncol(data) == 2) {
  # 假设第一列是氮浓度，第二列是生物量
  colnames(data) <- c("N", "W")
 
# 方法3：如果列名包含NA或空字符串
}else {
  # 尝试根据位置重命名
  cat("尝试根据列位置重命名...\n")
  names(data)[1] <- "N"  # 第一列是氮浓度
  names(data)[2] <- "W"  # 第二列是生物量
  data <- data %>% select(N, W)
}

# 检查是否有非数值列
data$N <- as.numeric(as.character(data$N))
data$W <- as.numeric(as.character(data$W))

# 移除缺失值
data_clean <- data[complete.cases(data$N, data$W), ]
data_clean <- data_clean[!is.na(data_clean$N) & !is.na(data_clean$W), ]

# 检查数据
cat("\n清理后的数据:\n")
cat("数据点数量:", nrow(data_clean), "\n")
cat("生物量范围:", range(data_clean$W), "t/ha\n")
cat("氮浓度范围:", range(data_clean$N), "%\n")
print(head(data_clean))

# 如果数据太少，报错
if(nrow(data_clean) < 5) {
  stop("有效数据点太少（少于5个），无法进行可靠分析")
}

# 使用清理后的数据
data <- data_clean

# ---------------------------
# 3. 设置参数（使用中心CNDC值）
# ---------------------------
#中氮组
# A1a <- 5.2057113
# A1b <- 1.852395
# A2a <- 0.4522235
# A2b <- 205.3119
#高氮组
A1a <- 5.6740532
A1b <- 2.596443
A2a <- 0.6776666
A2b <- 328.8522
# 创建输出目录
output_dir <- "D:/OneDrive - TUM/TUM_PA_group/N_monitoring/DATAPROCESSING/氮估算代码/3_prosessing_data/phenet_2026-05-09/result_newdata"
if(!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# ---------------------------
# 4. 贝叶斯模型
# ---------------------------
model_string <- "
model {
  # 线性-平台函数
  for (i in 1:Q) {
    W[i] ~ dnorm(mu[i], tau_b)
    N[i] ~ dnorm(Nc, tau_n)
    mu[i] <- min(Bmax, Bmax + S * (N[i] - Nc))
  }
  
  # 稀释曲线关系
  Nc <- A1 * Bmax^(-A2)
  
  # 参数先验
  Bmax ~ dnorm(mu_Bmax, prec_Bmax)T(0,)
  S ~ dnorm(mu_S, prec_S)T(0,)
  A1 ~ dnorm(A1a, A1b)T(0, )
  A2 ~ dnorm(A2a, A2b)T(0, )
  mu_Bmax ~ dnorm(6, 0.1)
  mu_S ~ dnorm(1, 0.1)
  prec_Bmax ~ dgamma(0.001, 0.001)
  prec_S ~ dgamma(0.001, 0.001)
  tau_b ~ dgamma(0.001, 0.001)
  tau_n ~ dgamma(0.001, 0.001)
}
"

writeLines(model_string, file.path(output_dir, "model.txt"))

# JAGS输入数据
jags_data <- list(
  W = data$W,
  N = data$N,
  Q = nrow(data),
  A1a = A1a,
  A1b = A1b,
  A2a = A2a,
  A2b = A2b
)

# ---------------------------
# 5. 运行MCMC
# ---------------------------
cat("\n开始MCMC采样...\n")

model <- jags.model(
  file = file.path(output_dir, "model.txt"),
  data = jags_data,
  n.chains = 3,
  n.adapt = 10000
)

samples <- coda.samples(
  model,
  variable.names = c("A1", "A2", "Bmax", "S", "Nc"),
  n.iter = 50000,
  thin = 10
)

# 检查收敛性
gelman_result <- gelman.diag(samples)
print(gelman_result)

# ---------------------------
# 6. 提取后验分布
# ---------------------------
posterior_samples <- as.data.frame(do.call(rbind, samples))
params <- data.frame(
  A1 = posterior_samples[,1],
  A2 = posterior_samples[,2],
  Bmax = posterior_samples[,3],
  S = posterior_samples[,5],
  Nc = posterior_samples[,4]
)

# 打印关键参数
cat("\n========== 关键参数结果 ==========\n")
cat("临界生物量 (Bmax):\n")
cat("  中位数:", median(params$Bmax), "t/ha\n")
cat("  95% CI:", quantile(params$Bmax, 0.025), "-", quantile(params$Bmax, 0.975), "\n\n")

cat("临界氮浓度 (Nc):\n")
cat("  中位数:", median(params$Nc), "%\n")
cat("  95% CI:", quantile(params$Nc, 0.025), "-", quantile(params$Nc, 0.975), "\n\n")

cat("稀释曲线参数 A1:\n")
cat("  中位数:", median(params$A1), "\n")
cat("  95% CI:", quantile(params$A1, 0.025), "-", quantile(params$A1, 0.975), "\n\n")

cat("稀释曲线参数 A2:\n")
cat("  中位数:", median(params$A2), "\n")
cat("  95% CI:", quantile(params$A2, 0.025), "-", quantile(params$A2, 0.975), "\n\n")

cat("线性平台斜率 S:\n")
cat("  中位数:", median(params$S), "\n")
cat("  95% CI:", quantile(params$S, 0.025), "-", quantile(params$S, 0.975), "\n")

# ---------------------------
# 7. 计算每个观测点的氮需求量
# ---------------------------
# 氮需求量计算公式: N_requirement = (Nc * Bmax - N_obs * W_obs) * 10 (kg/ha)

nitrogen_requirement <- lapply(1:nrow(data), function(i) {
  N_obs <- data$N[i]
  W_obs <- data$W[i]
  
  # 计算所有后验样本的氮需求量
  req <- (params$Nc * params$Bmax - N_obs * W_obs) * 10
  
  # 返回统计摘要
  data.frame(
    Observation = i,
    N_observed = N_obs,
    W_observed = W_obs,
    Requirement_median = median(req),
    Requirement_mean = mean(req),
    Requirement_sd = sd(req),
    Requirement_min = min(req),
    Requirement_max = max(req),
    Requirement_q25 = quantile(req, 0.25),
    Requirement_q75 = quantile(req, 0.75),
    Requirement_q2.5 = quantile(req, 0.025),
    Requirement_q97.5 = quantile(req, 0.975)
  )
}) %>% bind_rows()

# 添加正负需求标识
nitrogen_requirement <- nitrogen_requirement %>%
  mutate(
    Status = ifelse(Requirement_median > 0, "Deficient", "Excess"),
    Requirement_adj = pmax(Requirement_median, 0)
  )

# 保存氮需求结果
nameN <- file.path(output_dir, "Nitrogen_Requirement_Results_PHENET20260421.csv")
write.csv(nitrogen_requirement, nameN, row.names = FALSE)
cat("\n氮需求结果已保存至:", nameN, "\n")

# 打印氮需求摘要
cat("\n========== 氮需求计算结果 ==========\n")
cat("总观测点数:", nrow(nitrogen_requirement), "\n")
cat("氮缺乏的点数:", sum(nitrogen_requirement$Requirement_median > 0), "\n")
cat("氮过量的点数:", sum(nitrogen_requirement$Requirement_median < 0), "\n")
cat("\n氮需求量统计 (kg/ha):\n")
cat("  中位数:", median(nitrogen_requirement$Requirement_median), "\n")
cat("  平均值:", mean(nitrogen_requirement$Requirement_median), "\n")
cat("  范围:", min(nitrogen_requirement$Requirement_median), "-", 
    max(nitrogen_requirement$Requirement_median), "\n")

# ---------------------------
# 8. 可视化
# ---------------------------

# 8.1 稀释曲线 + 线性平台模型
W_range <- seq(min(data$W), max(data$W), length.out = 100)
dilution_surface <- data.frame(
  W = W_range,
  Nc_median = median(params$A1) * W_range^(-median(params$A2)),
  Nc_lower = quantile(params$A1, 0.025) * W_range^(-quantile(params$A2, 0.975)),
  Nc_upper = quantile(params$A1, 0.975) * W_range^(-quantile(params$A2, 0.025))
)

N_range <- seq(min(data$N), max(data$N), length.out = 50)
linear_plateau <- data.frame(
  N = N_range,
  W_median = ifelse(N_range < median(params$Nc), 
                    median(params$Bmax) + median(params$S) * (N_range - median(params$Nc)),
                    median(params$Bmax)),
  W_lower = ifelse(N_range < quantile(params$Nc, 0.025),
                   quantile(params$Bmax, 0.025) + quantile(params$S, 0.025) * (N_range - quantile(params$Nc, 0.025)),
                   quantile(params$Bmax, 0.025)),
  W_upper = ifelse(N_range < quantile(params$Nc, 0.975),
                   quantile(params$Bmax, 0.975) + quantile(params$S, 0.975) * (N_range - quantile(params$Nc, 0.975)),
                   quantile(params$Bmax, 0.975))
)

# 主图
p1 <- ggplot() +
  # 稀释曲线
  geom_ribbon(data = dilution_surface,
              aes(x = W, ymin = Nc_lower, ymax = Nc_upper),
              fill = "#2E5C8A", alpha = 0.2) +
  geom_line(data = dilution_surface,
            aes(x = W, y = Nc_median),
            color = "#2E5C8A", size = 1.2, linetype = "solid") +
  
  # 线性平台模型
  geom_ribbon(data = linear_plateau,
              aes(y = N, xmin = W_lower, xmax = W_upper),
              fill = "#E15759", alpha = 0.3, color = NA) +
  geom_line(data = linear_plateau,
            aes(y = N, x = W_median),
            color = "#C93312", size = 1.2, linetype = "dashed") +
  
  # 临界点
  geom_point(aes(x = median(params$Bmax), y = median(params$Nc)),
             fill = "#F28E2B", size = 6, shape = 23, stroke = 1.5) +
  
  # 原始数据点（按氮需求着色）
  geom_point(data = nitrogen_requirement,
             aes(x = W_observed, y = N_observed, 
                 color = Requirement_median),
             size = 4, alpha = 0.9) +
  
  scale_color_gradient2(
    name = "N Requirement\n(kg/ha)",
    low = "#2C7BB6",   # 蓝色 - 氮过量
    mid = "white",     # 白色 - 临界
    high = "#D7191C",  # 红色 - 氮缺乏
    midpoint = 0,
    guide = guide_colorbar(title.position = "top")
  ) +
  
  labs(
    x = expression("Biomass (t ha"^{-1}*")"),
    y = "Nitrogen Concentration (%)",
    title = "Nitrogen Dilution Curve and Critical Point Analysis",
    subtitle = paste0("Critical Biomass: ", round(median(params$Bmax), 2), 
                      " t/ha | Critical N: ", round(median(params$Nc), 2), "%"),
    caption = paste0("Points colored by estimated nitrogen requirement | n = ", nrow(data))
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "gray40"),
    axis.title = element_text(face = "bold", size = 20),
    axis.text = element_text(color = "gray30", size = 20),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 10)
  )

# 保存主图
ggsave(file.path(output_dir, "Dilution_Curve_Analysis.png"), 
       plot = p1, dpi = 300, width = 10, height = 8, units = "in")
ggsave(file.path(output_dir, "Dilution_Curve_Analysis.pdf"), 
       plot = p1, dpi = 300, width = 10, height = 8, units = "in")

# 8.2 氮需求分布图
p2 <- ggplot(nitrogen_requirement, aes(x = Requirement_median)) +
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 30, fill = "#4E79A7", alpha = 0.7, color = "black") +
  geom_density(color = "#E15759", size = 1.2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  geom_vline(xintercept = median(nitrogen_requirement$Requirement_median), 
             linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = median(nitrogen_requirement$Requirement_median), 
           y = max(density(nitrogen_requirement$Requirement_median)$y) * 0.9, 
           label = paste0("Median: ", 
                          round(median(nitrogen_requirement$Requirement_median), 1), " kg/ha"),
           hjust = -0.1, color = "blue") +
  labs(
    x = "Nitrogen Requirement (kg/ha)",
    y = "Density",
    title = "Distribution of Estimated Nitrogen Requirements",
    subtitle = paste0("Positive values indicate N deficiency | n = ", nrow(nitrogen_requirement))
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.title = element_text(face = "bold", size = 20),
    axis.text = element_text(size = 20)
  )

ggsave(file.path(output_dir, "N_Requirement_Distribution.png"), 
       plot = p2, dpi = 300, width = 8, height = 6, units = "in")

# ---------------------------
# 9. 生成报告
# ---------------------------
report <- data.frame(
  Parameter = c(
    "Number of observations",
    "Critical biomass (Bmax) - median",
    "Critical biomass (Bmax) - 95% CI lower",
    "Critical biomass (Bmax) - 95% CI upper",
    "Critical N concentration (Nc) - median",
    "Critical N concentration (Nc) - 95% CI lower",
    "Critical N concentration (Nc) - 95% CI upper",
    "Dilution parameter A1 - median",
    "Dilution parameter A2 - median",
    "Linear-plateau slope S - median",
    "Median N requirement (kg/ha)",
    "Mean N requirement (kg/ha)",
    "Proportion of N deficient samples (%)"
  ),
  Value = c(
    nrow(data),
    round(median(params$Bmax), 2),
    round(quantile(params$Bmax, 0.025), 2),
    round(quantile(params$Bmax, 0.975), 2),
    round(median(params$Nc), 3),
    round(quantile(params$Nc, 0.025), 3),
    round(quantile(params$Nc, 0.975), 3),
    round(median(params$A1), 3),
    round(median(params$A2), 3),
    round(median(params$S), 3),
    round(median(nitrogen_requirement$Requirement_median), 1),
    round(mean(nitrogen_requirement$Requirement_median), 1),
    round(mean(nitrogen_requirement$Requirement_median > 0) * 100, 1)
  )
)

report_file <- file.path(output_dir, "Analysis_Report.csv")
write.csv(report, report_file, row.names = FALSE)

# 打印报告
cat("\n========== 分析报告 ==========\n")
print(report)

cat("\n\n所有分析完成！")
cat("\n结果保存在:", output_dir)
cat("\n生成的文件包括:")
cat("\n  - Dilution_Curve_Analysis.png/pdf (稀释曲线和临界点分析)")
cat("\n  - N_Requirement_Distribution.png (氮需求分布)")
cat("\n  - Nitrogen_Requirement_Results_PHENET20260421.csv (每个观测点的氮需求)")
cat("\n  - Analysis_Report.csv (分析报告)\n")