# Load required libraries (removed duplicates)
library(tidyverse)
library(rjags)
library(cowplot)
library(ggsci)
library(RColorBrewer)
library(viridis)
library(ggmcmc)
library(coda)
library(readxl)
library(doParallel)
library(foreach)
library(doSNOW)

color_mapping <- c(
  "N1" = "#1E93AB",  # 蓝色
  "N2" = "#7ADAA5",  # 橙色
  "N3" = "#FF9B2F",  
  "N4" = "#E62727"
)

# Bayesian model definition
model_string <- "
model {
  for (i in 1:n_obs) {
    biomass[i] ~ dnorm(mu[i], tau_biomass)
    nitrogen_content[i] ~ dnorm(critical_n[date_id[i]], tau_nitrogen)
    mu[i] <- min(max_biomass[date_id[i]], 
                max_biomass[date_id[i]] + slope[date_id[i]] * (nitrogen_content[i] - critical_n[date_id[i]]))
  }
  
  for (j in 1:n_dates) {
    critical_n[j] = param_a1 * max_biomass[j]^(-param_a2)
    max_biomass[j] ~ dnorm(mean_max_biomass, prec_max_biomass) T(0, )
    slope[j] ~ dnorm(mean_slope, prec_slope) T(0, )
  }
  
  # Priors
  mean_max_biomass ~ dnorm(7, 0.1)
  mean_slope ~ dnorm(1, 0.1)
  param_a1 ~ dunif(4, 7)
  param_a2 ~ dunif(0.25, 0.7)
  
  prec_max_biomass ~ dgamma(0.001, 0.001)
  prec_slope ~ dgamma(0.001, 0.001)  
  tau_biomass ~ dgamma(0.001, 0.001)
  tau_nitrogen ~ dgamma(0.001, 0.001)
}
"
writeLines(model_string, con = "critical_nitrogen_model.txt")
# Load and prepare data
plant_data <- read.csv("CNDCcurvelastversion.csv") %>%
  mutate(sample_id = paste(Id, Year, Sites, sep = "_")) %>%
  rename(
    biomass = W_ton_ha, 
    nitrogen_content = Npred., 
    sampling_time = Sampling_time
  ) %>%
  filter(biomass <= 20)
# 1. 首先标记数据点属于哪组
plant_data <- plant_data %>%
  mutate(
    site_group = if_else(str_detect(Sites, "U3_4|D13"), "U3_4/D13 sites", "Other sites")
  )

# 1. 首先分割数据为U3_4和非U3_4两组
u34_data <- plant_data %>% filter(str_detect(site_group, "U3_4/D13 sites"))
non_u34_data <- plant_data %>% filter(str_detect(site_group, "Other sites"))

# 2. 为每组数据创建独立的模型函数
fit_model <- function(data) {
  date_id <- as.numeric(as.factor(paste(data$sample_id, "_", data$sampling_time, sep = "")))
  biomass <- data$biomass
  nitrogen <- data$nitrogen_content
  n_obs <- length(date_id)
  n_dates <- length(unique(date_id))
  
  model <- jags.model(
    'critical_nitrogen_model.txt',
    data = list(
      biomass = biomass,
      nitrogen_content = nitrogen,
      date_id = date_id,
      n_obs = n_obs,
      n_dates = n_dates
    ),
    n.chains = 3,
    n.adapt = 50000
  )
  
  update(model, n.iter = 100000)
  samples <- coda.samples(
    model, 
    variable.names = c("param_a1", "param_a2"), 
    n.iter = 100000, 
    thin = 10
  )
  
  return(samples)
}

# # 3. 拟合三个模型：全数据、U3_4、非U3_4
full_model <- fit_model(plant_data)
u34_model <- fit_model(u34_data)
non_u34_model <- fit_model(non_u34_data)


##多核加速
# 设置并行集群
# cl <- makeCluster(detectCores() - 1)

# 关键步骤：在工作节点加载rjags包
# clusterEvalQ(cl, {
#   library(rjags)  # 确保每个节点都加载rjags
#   NULL  # 返回NULL避免不必要输出
# })

# 创建进度条
# pb <- txtProgressBar(max = 3, style = 3)
# progress <- function(n) setTxtProgressBar(pb, n)
# opts <- list(progress = progress)

# 导出所有必要对象到工作节点
# clusterExport(cl, c("fit_model", "plant_data", "u34_data", "non_u34_data"))

# 并行执行(带进度条)
# models <- foreach(i = 1:3, 
#                   .packages = "rjags",
#                   .options.snow = opts) %dopar% {
#                     data_list <- switch(i,
#                                         "1" = plant_data,
#                                         "2" = u34_data,
#                                         "3" = non_u34_data)
#                     fit_model(data_list)
#                   }
# 
# # 停止集群
# stopCluster(cl)
# close(pb)

# 提取结果
# full_model <- models[[1]]
# u34_model <- models[[2]]
# non_u34_model <- models[[3]]
##结束


# 4. 提取参数并计算曲线
extract_curves <- function(model, label) {
  a1 <- c(model[[1]][, "param_a1"], model[[2]][, "param_a1"], model[[3]][, "param_a1"])
  a2 <- c(model[[1]][, "param_a2"], model[[2]][, "param_a2"], model[[3]][, "param_a2"])
  
  biomass_seq <- seq(1, max(plant_data$biomass, na.rm = TRUE), 0.1)
  curve_matrix <- sapply(1:length(a1), function(i) a1[i] * biomass_seq^(-a2[i]))
  
  data.frame(
    biomass = biomass_seq,
    median_n = apply(curve_matrix, 1, median),
    lower_n = apply(curve_matrix, 1, quantile, 0.025),
    upper_n = apply(curve_matrix, 1, quantile, 0.975),
    group = label
  )
}

# 生成四条曲线
full_curve <- extract_curves(full_model, "Full data")
u34_curve <- extract_curves(u34_model, "U3_4 sites")
non_u34_curve <- extract_curves(non_u34_model, "Non-U3_4 sites")

# 添加参考曲线（带模拟的"置信区间"）
reference_curves <- expand.grid(
  biomass = seq(min(plant_data$biomass), max(plant_data$biomass), 0.01)
) %>%
  mutate(
    median_n = 5.35 * (biomass^(-0.442)),
    lower_n = 5.35 * (biomass^(-0.442)) * 0.95,  # 假设±5%波动
    upper_n = 5.35 * (biomass^(-0.442)) * 1.05,
    group = "Reference (Justes 1994)"
  )
all_curves <- rbind(full_curve,u34_curve,non_u34_curve,reference_curves)
# 合并所有曲线
all_curves <- all_curves %>%
  mutate(
    group = factor(
      case_when(
        group == "Full data" ~ "Overall CNDC",
        group == "U3_4 sites" ~ "Low-N CNDC", 
        group == "Non-U3_4 sites" ~ "High-N CNDC",
        TRUE ~ as.character(group)  # 保持其他值不变（如Reference）
      ),
      levels = c("Overall CNDC", "High-N CNDC", "Low-N CNDC", "Reference (Justes 1994)")  # 更新后的因子顺序
    )
  )
#########估算的点######
pointestimate <- read_excel("D:/OneDrive - TUM/TUM_PA_group/N_monitoring/DATAPROCESSING/N_Biomass_estimated_index.xlsx",4)

pointestimate <- read_excel("D:/OneDrive - TUM/TUM_PA_group/N_monitoring/DATAPROCESSING/N_Biomass_estimated_index.xlsx",4) %>%
  filter(biomass100 <= 20) %>% filter(Field == 'Grafenfeld')


# 2. 创建最终图形（按Treatment着色点）
final_plot_treatment <- ggplot() +
  # 绘制所有数据点，按Treatment着色
  # geom_point(
  #   data = u34_data,
  #   aes(x = biomass, y = nitrogen_content, color = Treatment),
  #   alpha = 0.7, size = 3, shape = 16
  # ) +
  
  # 绘制所有数据点，按Treatment着色
  # geom_point(
  #   data = non_u34_data,
  #   aes(x = biomass, y = nitrogen_content, color = Treatment),
  #   alpha = 0.7, size = 3, shape = 16
  # ) +
  # geom_point(
  #   data = plant_data,
  #   aes(x = biomass, y = nitrogen_content, color = Treatment),
  #   alpha = 0.7, size = 3, shape = 16
  # ) +
  geom_point(
    data = pointestimate,
    aes(x = Predictedbiomass, y = outcacuPNC, color = Fertilizer, shape = Site),
    alpha = 0.7, size = 3
  ) +
  # 全数据曲线（带置信区间）
  geom_ribbon(
    data = filter(all_curves, group == "Overall CNDC"),
    aes(x = biomass, ymin = lower_n, ymax = upper_n),
    fill = "gray50", alpha = 0.2
  ) +
  geom_line(
    data = filter(all_curves, group == "Overall CNDC"),
    aes(x = biomass, y = median_n, linetype = group),
    color = "black", size = 1.2
  ) +
  # U3_4曲线
  # geom_ribbon(
  #   data = filter(all_curves, group == "Low-N CNDC"),
  #   aes(x = biomass, ymin = lower_n, ymax = upper_n),
  #   fill = "gray50", alpha = 0.2
  # ) +
  geom_line(
    data = filter(all_curves, group == "Low-N CNDC"),
    aes(x = biomass, y = median_n, linetype = group),
    color = "black", size = 1.2
  ) +
  # 非U3_4曲线
  # geom_ribbon(
  #   data = filter(all_curves, group == "High-N CNDC"),
  #   aes(x = biomass, ymin = lower_n, ymax = upper_n),
  #   fill = "gray50", alpha = 0.2
  # ) +
  geom_line(
    data = filter(all_curves, group == "High-N CNDC"),
    aes(x = biomass, y = median_n, linetype = group),
    color = "black", size = 1.2
  ) +
  # 参考曲线（带置信区间）
  geom_ribbon(
    data = filter(all_curves, group == "Reference (Justes 1994)"),
    aes(x = biomass, ymin = lower_n, ymax = upper_n),
    fill = "#E64B35", alpha = 0.1
  ) +
  geom_line(
    data = filter(all_curves, group == "Reference (Justes 1994)"),
    aes(x = biomass, y = median_n, linetype = group),
    color = "#E64B35", size = 1.2
  ) +

  # 调整颜色和线型标度
  scale_color_manual(values = color_mapping) +
  scale_linetype_manual(
    name = "Curves",
    values = c("Overall CNDC" = "solid", 
               "Low-N CNDC" = "dashed",
               "High-N CNDC" = "dotted",
               "Reference (Justes 1994)" = "solid"),
    guide = guide_legend(override.aes = list(color = c("black", "black", "black", "#E64B35")))
  ) +
  # 图形标签和主题
  labs(
    x = expression(paste("Biomass (Mg DM ha"^"-1", ")")),
    y = "Nitrogen concentration (%)"
  ) +
  theme_bw(base_size = 14) +
  theme(
    legend.position = c(0.75, 0.85),
    legend.background = element_rect(fill = "white", color = "black"),
    panel.grid.minor = element_blank(),
    legend.box = "horizontal",
    legend.spacing.y = unit(0.2, "cm"),
    axis.title = element_text(size = 16.5),
    axis.text = element_text(size = 16.5),
    legend.text = element_text(size = 16.5),
    panel.grid = element_blank()
      )
final_plot_treatment
# # 保存图形
# 
ggsave('D:/N_needs/paper2_plot/reviseversion/CNDC_treatment_alldatas3.png', plot = final_plot_treatment, dpi = dpi_value, width = 10, height = 8, units = "in")
ggsave('D:/N_needs/paper2_plot/reviseversion/CNDC_treatment_alldatas3.pdf', plot = final_plot_treatment, dpi = dpi_value, width = 10, height = 8, units = "in")



###############

# 定义提取参数的函数
extract_parameters <- function(model) {
  a1_samples <- c(model[[1]][, "param_a1"], model[[2]][, "param_a1"], model[[3]][, "param_a1"])
  a2_samples <- c(model[[1]][, "param_a2"], model[[2]][, "param_a2"], model[[3]][, "param_a2"])
  
  data.frame(
    Parameter = c("A1", "A2"),
    Median = c(median(a1_samples), median(a2_samples)),
    CI_lower = c(quantile(a1_samples, 0.025), quantile(a2_samples, 0.025)),
    CI_upper = c(quantile(a1_samples, 0.975), quantile(a2_samples, 0.975))
  )
}

# 1. 首先确保参数数据框结构正确
full_params <- extract_parameters(full_model) %>% mutate(Group = "Full data")
u34_params <- extract_parameters(u34_model) %>% mutate(Group = "U3_4 sites")
non_u34_params <- extract_parameters(non_u34_model) %>% mutate(Group = "Non-U3_4 sites")

# 2. 修正合并和公式生成方式
all_params <- bind_rows(full_params, u34_params, non_u34_params) %>%
  group_by(Group) %>%
  mutate(
    Formula = case_when(
      Parameter == "A1" ~ glue::glue("{round(Median, 3)} * W^(-{round(Median[Parameter == 'A2'], 3)})")
    )
  ) %>%
  ungroup() %>%
  filter(Parameter == "A1") %>%  # 只需要保留A1行的公式
  select(Group, Formula, everything())

# 3. 添加参考曲线公式
ref_formula <- data.frame(
  Group = "Reference (Justes 1994)",
  Formula = "5.35 * W^(-0.442)",
  Parameter = "Reference",
  Median = NA,
  CI_lower = NA,
  CI_upper = NA
)

all_params <- bind_rows(all_params, ref_formula)

# 查看结果
print(all_params)

ref_formula <- "5.35 * W^(-0.442)"

# 创建公式标签数据框
formula_labels <- data.frame(
  x = rep(2, 4),
  y = c(5.35*2^(-0.442), 5.35*2^(-0.442)*0.9, 5.35*2^(-0.442)*0.8, 5.35*2^(-0.442)*0.7),
  label = c(
    glue::glue("Full: N = {round(full_params$Median[1], 3)} * W^(-{round(full_params$Median[2], 3)})"),
    glue::glue("U3_4: N = {round(u34_params$Median[1], 3)} * W^(-{round(u34_params$Median[2], 3)})"),
    glue::glue("Non-U3_4: N = {round(non_u34_params$Median[1], 3)} * W^(-{round(non_u34_params$Median[2], 3)})"),
    "Ref: N = 5.35 * W^(-0.442)"
  ),
  group = levels(all_curves$group)
)

# 在绘图中使用
final_plot_treatmentr <- final_plot_treatment +
  geom_text(
    data = formula_labels,
    aes(x = x, y = y, label = label),
    hjust = 0, vjust = 0, size = 4, fontface = "italic", color = "black"
  )
final_plot_treatmentr

# #######保存点######
ggsave('D:/N_needs/paper2_plot/newresult/CNDC_treatment_alldatas_formula.png', plot = final_plot_treatmentr, dpi = dpi_value, width = 8, height = 8, units = "in")
ggsave('D:/N_needs/paper2_plot/newresult/CNDC_treatment_alldatas_formula.pdf', plot = final_plot_treatmentr, dpi = dpi_value, width = 8, height = 8, units = "in")


