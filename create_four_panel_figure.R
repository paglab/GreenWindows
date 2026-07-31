args <- commandArgs(trailingOnly=TRUE)
pkg <- if(length(args)) args[1] else "four_model_nitrate_package"

items <- list(
  list("Leaf ASD - GBM",
       file.path(pkg,"results","leaf_asd_cv_predictions.csv")),
  list("Canopy ASD - GLM",
       file.path(pkg,"results","canopy_asd_cv_predictions.csv")),
  list("S2 raw bands - PLS",
       file.path(pkg,"results","sentinel2_raw_cv_predictions.csv")),
  list("S2 + PROSAIL-PRO - PLS",
       file.path(pkg,"results","sentinel2_prosail_pro_cv_predictions.csv"))
)

all_data <- lapply(items, function(it){
  d <- read.csv(it[[2]])
  names(d)[1:2] <- c("observed", "predicted")
  d
})

# 计算全局坐标范围，并在顶部留出 15% 空间给超大号文本
raw_lim <- range(unlist(lapply(all_data, function(d) c(d$observed, d$predicted))))
x_lim   <- raw_lim
y_lim   <- c(raw_lim[1], raw_lim[2] + diff(raw_lim) * 0.15) 

# --- 1. 高分辨率图片导出 ---
png(file.path(pkg,"figures","four_model_observed_vs_predicted_A4.png"),
    width=3200, height=2400, res=300, type="quartz")

# --- 2. 边距与字号再放大 ---
par(mfrow=c(2,2), 
    mar=c(5.8, 5.8, 3.8, 1.5), # 大幅增加边距，防止大字号被裁剪
    oma=c(0.5, 0.5, 0.5, 0.5),
    cex.axis=1.5,              # 刻度数字特大号
    cex.lab=1.7,               # Observed/Predicted 轴标题超大号
    font.lab=2) 

palette_cols <- c("#1E78B4", "#33A02C", "#E66101", "#5E3C99")

for(i in seq_along(items)){
  it <- items[[i]]
  d  <- all_data[[i]]
  
  # 计算 R² 和 RMSE
  r2   <- 1 - sum((d$observed - d$predicted)^2) / sum((d$observed - mean(d$observed))^2)
  rmse <- sqrt(mean((d$observed - d$predicted)^2))
  
  # 建立基础图表（使用微调后的 y_lim）
  plot(d$observed, d$predicted, type="n",
       xlim=x_lim, ylim=y_lim,
       xlab="Observed nitrate", ylab="Predicted nitrate",
       bty="n")
  
  # 浅灰背景 + 白色网格
  rect(par("usr")[1], par("usr")[3], par("usr")[2], par("usr")[4], col="#F8F9FA", border=NA)
  grid(nx=NULL, ny=NULL, col="#FFFFFF", lty=1, lwd=1.8)
  
  # 补上边框
  box(col="#777777", lwd=1.5)
  
  # 1:1 理想参考线
  abline(0, 1, lty=2, lwd=2.0, col="#666666")
  
  # 拟合回归线
  fit <- lm(predicted ~ observed, data=d)
  abline(fit, col=palette_cols[i], lwd=3.2)
  
  # --- 3. 散点放至 1.8（特大且高清） ---
  points(d$observed, d$predicted, pch=21, bg=paste0(palette_cols[i], "EE"), 
         col="white", cex=1.8, lwd=1.0)
  
  # --- 4. 超大号子图标题 ---
  title_text <- sprintf("(%s) %s", letters[i], it[[1]])
  title(main=title_text, cex.main=1.6, col.main="#111111", font.main=2)
  
  # --- 5. 超大号 R² 与 RMSE（利用顶部的多余空间，防止贴数据点） ---
  r2_text   <- bquote(italic(R)^2 == .(sprintf("%.3f", r2)))
  rmse_text <- sprintf("RMSE = %.3f", rmse)
  
  x_pos  <- x_lim[1] + diff(x_lim) * 0.04
  y_pos1 <- y_lim[2] - diff(y_lim) * 0.07
  y_pos2 <- y_lim[2] - diff(y_lim) * 0.17
  
  text(x=x_pos, y=y_pos1, labels=r2_text, adj=0, cex=1.5, font=2, col="#111111")
  text(x=x_pos, y=y_pos2, labels=rmse_text, adj=0, cex=1.4, font=2, col="#111111")
}

dev.off()