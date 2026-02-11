# ==================== PLS-PM 完整分析代码（方案B：部分中介模型）====================
# 加载必要的包
library(plspm)
library(tidyverse)

# ==================== 第一部分：数据载入和预处理 ====================
# 读取CSV数据文件
dat_raw <- read.csv('PhaseI.csv', header = TRUE)

# 查看原始数据结构
cat("========== Original Data Structure ==========\n")
print(names(dat_raw))
print(str(dat_raw))
cat(paste("Data dimension:", nrow(dat_raw), "rows", ncol(dat_raw), "columns\n\n"))

# 检查前两列是否为City_ID和Year
cat("First two column names:", names(dat_raw)[1:2], "\n\n")

# 保存标识符列
identifiers <- dat_raw[, 1:2]
names(identifiers) <- c("City_ID", "Year")

# 提取特征列（去掉City_ID和Year）
dat_features <- dat_raw[, 3:ncol(dat_raw)]
cat("========== Feature Variables After Removing Identifiers ==========\n")
print(names(dat_features))
cat(paste("Number of feature variables:", ncol(dat_features), "\n\n"))

# 检查缺失值
cat("========== Missing Value Check ==========\n")
missing_count <- colSums(is.na(dat_features))
if(sum(missing_count) > 0) {
  cat("Variables with missing values:\n")
  print(missing_count[missing_count > 0])
} else {
  cat("No missing values\n")
}
cat("\n")

# Z-score标准化（仅对特征变量）
dat_scaled <- as.data.frame(scale(dat_features))
cat("========== Z-score Standardization Completed ==========\n")
cat("Standardized data summary:\n")
print(summary(dat_scaled))
cat("\n")

# 验证标准化结果（均值应接近0，标准差应为1）
cat("========== Standardization Verification ==========\n")
cat("Mean of each variable (should be close to 0):\n")
print(round(colMeans(dat_scaled), 6))
cat("\nStandard deviation of each variable (should be 1):\n")
print(round(apply(dat_scaled, 2, sd), 6))
cat("\n")

# ==================== 第二部分：模型设定（方案B：部分中介模型）====================
cat("========== Model Structure Configuration (Partial Mediation Model) ==========\n")

# 指定潜变量块
dat_blocks = list(
  Inf_investment = c("Input1", "Input2"),           # 基础设施投资（外生）
  Eco_dev_investment = c("Input3", "Input4"),       # 经济发展投资（外生）
  Pub_Ser_investment = c("Input5", "Input6"),       # 公共服务投资（外生）
  BENV = "BENV",                                    # 建成环境（中介）
  ECO = "ECO",                                      # 经济（中介）
  SOC = "SOC",                                      # 社会（中介）
  Carbon = "Carbon"                                 # 碳排放（结果）
)

cat("Latent variable structure:\n")
print(dat_blocks)
cat("\n")

# 路径矩阵（方案B：部分中介模型）
# 注意：path_matrix[i,j] = 1 表示从第j列到第i行的路径
# 必须是下三角矩阵（行索引 > 列索引时才能为1）

Inf_investment     <- c(0, 0, 0, 0, 0, 0, 0)  # 外生变量，不被其他变量影响
Eco_dev_investment <- c(0, 0, 0, 0, 0, 0, 0)  # 外生变量
Pub_Ser_investment <- c(0, 0, 0, 0, 0, 0, 0)  # 外生变量
BENV               <- c(1, 1, 1, 0, 0, 0, 0)  # 被3个投资影响
ECO                <- c(1, 1, 1, 0, 0, 0, 0)  # 被3个投资影响
SOC                <- c(1, 1, 1, 0, 0, 0, 0)  # 被3个投资影响
Carbon             <- c(1, 1, 1, 1, 1, 1, 0)  # 被3个投资+3个中介影响

dat_path <- rbind(Inf_investment, 
                  Eco_dev_investment, 
                  Pub_Ser_investment, 
                  BENV, 
                  ECO, 
                  SOC, 
                  Carbon)
colnames(dat_path) <- rownames(dat_path)

cat("Path matrix (Partial Mediation Model - Corrected):\n")
cat("Total paths:", sum(dat_path), "\n")
cat("Model structure:\n")
cat("- Inf_investment, Eco_dev_investment, Pub_Ser_investment → BENV, ECO, SOC (9 paths)\n")
cat("- Inf_investment, Eco_dev_investment, Pub_Ser_investment → Carbon (3 direct paths)\n")
cat("- BENV, ECO, SOC → Carbon (3 mediation paths)\n")
cat("Total: 15 paths\n\n")
print(dat_path)
cat("\n")

# 测量模式（A=反射模式，B=形成模式）
dat_modes <- c(
  'B',  # Inf_investment
  'B',  # Eco_dev_investment  
  'B',  # Pub_Ser_investment
  'A',  # BENV
  'A',  # ECO
  'A',  # SOC
  'A'   # Carbon
)
names(dat_modes) <- rownames(dat_path)

cat("Measurement modes:\n")
print(dat_modes)
cat("\n")

# ==================== 第三部分：PLS-PM 模型估计（含Bootstrap）====================
cat("========== Starting PLS-PM Analysis with Bootstrap ==========\n")
cat("Bootstrap iterations: 1000\n")
cat("This may take a few minutes...\n\n")

# 运行PLS-PM模型（添加Bootstrap显著性检验）
dat_pls <- plspm(dat_scaled, dat_path, dat_blocks, modes = dat_modes, 
                 scheme = "centroid", scaled = FALSE,
                 boot.val = TRUE,   # 启用Bootstrap
                 br = 5000)         # Bootstrap重复次数

cat("\nModel estimation completed!\n")
cat("Bootstrap validation completed!\n\n")

# ==================== 第四部分：所有分析任务 ====================
cat("========== Model Quality Diagnostics ==========\n\n")

# 1. 拟合优度（GoF）
cat("1. Goodness of Fit (GoF):\n")
gof_value <- dat_pls$gof
cat(paste("GoF =", round(gof_value, 4), "\n"))
cat("Evaluation criteria: GoF > 0.36 (good), 0.25-0.36 (moderate), < 0.25 (weak)\n\n")

# 2. 内部模型评估（R²）
cat("2. Inner Model R² (Variance Explained):\n")
inner_summary <- dat_pls$inner_summary
print(inner_summary)
cat("Evaluation criteria: R² > 0.67 (strong), 0.33-0.67 (moderate), 0.19-0.33 (weak)\n\n")

# 3. 单维性检查（仅对多指标潜变量）
cat("3. Unidimensionality Check (Multi-indicator Constructs Only):\n")
unidim_results <- dat_pls$unidim
if(!is.null(unidim_results)) {
  print(unidim_results)
  cat("Evaluation criteria: Cronbach's Alpha > 0.7, DG.rho > 0.7, eig.1st/eig.2nd > 1\n\n")
} else {
  cat("Note: No unidimensionality check for single-indicator latent variables\n\n")
}

# 4. 外部模型载荷
cat("4. Outer Model Loadings:\n")
outer_model <- dat_pls$outer_model
print(outer_model)
cat("Evaluation criteria: Loading > 0.7 (good), 0.6-0.7 (acceptable)\n\n")

# 5. 路径系数
cat("5. Path Coefficients:\n")
path_coefs <- dat_pls$path_coefs
print(path_coefs)
cat("\n")

# 6. Bootstrap结果（显著性检验）
cat("6. Bootstrap Results (Significance Test):\n")
if(!is.null(dat_pls$boot)) {
  boot_results <- dat_pls$boot
  print(boot_results)
  cat("\nInterpretation:\n")
  cat("- Original: Original path coefficient estimate\n")
  cat("- Mean.Boot: Mean of bootstrap estimates\n")
  cat("- Std.Error: Standard error from bootstrap\n")
  cat("- perc.025 & perc.975: 95% confidence interval\n")
  cat("- If CI does not include 0, the path is significant at p < 0.05\n\n")
} else {
  cat("No bootstrap results available\n\n")
}

# 7. 效应分解
cat("7. Effects Decomposition (Direct, Indirect, Total Effects):\n")
effects_results <- dat_pls$effects
if(!is.null(effects_results)) {
  print(effects_results)
  cat("\n")
} else {
  cat("No effects decomposition available\n\n")
}

# 8. 交叉载荷检查（判别效度）
cat("8. Cross-Loadings Matrix (Discriminant Validity):\n")
crossloadings <- dat_pls$crossloadings
if(!is.null(crossloadings)) {
  crossload_data <- crossloadings
  numeric_cols <- sapply(crossload_data, is.numeric)
  crossload_data[, numeric_cols] <- round(crossload_data[, numeric_cols], 3)
  print(crossload_data)
  cat("Evaluation criteria: Indicator loadings on their own construct should be greater than on other constructs\n\n")
} else {
  cat("No cross-loadings available\n\n")
}

# 9. 内部模型详细回归结果
cat("9. Inner Model Detailed Regression Results:\n")
inner_model_results <- dat_pls$inner_model
for(i in seq_along(inner_model_results)) {
  var_name <- names(inner_model_results)[i]
  cat("$", var_name, "\n", sep = "")
  print(inner_model_results[[i]])
  cat("\n")
}

# ==================== 第五部分：保存所有结果 ====================
# 创建结果目录
if (!dir.exists("PLS_Results")) {
  dir.create("PLS_Results")
}

cat("========== Saving Analysis Results ==========\n")

# 1. 保存基本信息
basic_info <- data.frame(
  Item = c("Sample Size", "Number of Latent Variables", "Number of Observed Variables", 
           "Total Paths", "Goodness of Fit (GoF)", "Model Type"),
  Value = c(nrow(dat_scaled), 
            length(dat_blocks), 
            sum(sapply(dat_blocks, length)),
            sum(dat_path),
            round(gof_value, 4),
            "Partial Mediation Model"),
  stringsAsFactors = FALSE
)
write.csv(basic_info, "PLS_Results/01_basic_info.csv", row.names = FALSE)

# 2. 保存路径系数
path_coef_df <- as.data.frame(as.matrix(path_coefs))
write.csv(path_coef_df, "PLS_Results/02_path_coefficients.csv", row.names = TRUE)

# 3. 保存内部模型摘要（R²等）
inner_summary_df <- as.data.frame(inner_summary)
write.csv(inner_summary_df, "PLS_Results/03_inner_summary.csv", row.names = TRUE)

# 4. 保存Bootstrap结果（重要！）
# 4. 保存Bootstrap结果（重要！修正版）
if(!is.null(dat_pls$boot)) {
  
  cat("Saving Bootstrap results...\n")
  
  # 4.1 保存路径系数的Bootstrap结果（最重要！）
  if(!is.null(dat_pls$boot$paths)) {
    boot_paths <- as.data.frame(dat_pls$boot$paths)
    write.csv(boot_paths, "PLS_Results/04_bootstrap_paths.csv", row.names = TRUE)
    
    # 创建带显著性标记的版本
    boot_paths_sig <- boot_paths
    boot_paths_sig$Significant <- ifelse(
      (boot_paths_sig$perc.025 > 0 & boot_paths_sig$perc.975 > 0) | 
        (boot_paths_sig$perc.025 < 0 & boot_paths_sig$perc.975 < 0),
      "Yes (p < 0.05)", "No"
    )
    write.csv(boot_paths_sig, "PLS_Results/04_bootstrap_paths_with_significance.csv", row.names = TRUE)
  }
  
  # 4.2 保存外部载荷的Bootstrap结果
  if(!is.null(dat_pls$boot$loadings)) {
    boot_loadings <- as.data.frame(dat_pls$boot$loadings)
    write.csv(boot_loadings, "PLS_Results/04_bootstrap_loadings.csv", row.names = TRUE)
  }
  
  # 4.3 保存权重的Bootstrap结果
  if(!is.null(dat_pls$boot$weights)) {
    boot_weights <- as.data.frame(dat_pls$boot$weights)
    write.csv(boot_weights, "PLS_Results/04_bootstrap_weights.csv", row.names = TRUE)
  }
  
  # 4.4 保存R²的Bootstrap结果
  if(!is.null(dat_pls$boot$rsq)) {
    boot_rsq <- as.data.frame(dat_pls$boot$rsq)
    write.csv(boot_rsq, "PLS_Results/04_bootstrap_rsq.csv", row.names = TRUE)
  }
  
  # 4.5 保存总效应的Bootstrap结果
  if(!is.null(dat_pls$boot$total.efs)) {
    boot_total_efs <- as.data.frame(dat_pls$boot$total.efs)
    write.csv(boot_total_efs, "PLS_Results/04_bootstrap_total_effects.csv", row.names = TRUE)
  }
  
  # 4.6 保存完整Bootstrap对象（RDS格式，供后续分析）
  saveRDS(dat_pls$boot, "PLS_Results/04_bootstrap_complete.rds")
  
  cat("Bootstrap results saved successfully!\n")
  cat("Key file: 04_bootstrap_paths_with_significance.csv\n\n")
}

# 5. 保存内部模型详细回归结果
cat("Saving detailed inner model regression results...\n")

all_regression_results <- data.frame()

for(i in seq_along(inner_model_results)) {
  var_name <- names(inner_model_results)[i]
  reg_result <- inner_model_results[[i]]
  
  reg_df <- as.data.frame(reg_result)
  reg_df$Dependent_Variable <- var_name
  reg_df$Predictor <- rownames(reg_df)
  
  reg_df <- reg_df[, c("Dependent_Variable", "Predictor", "Estimate", 
                       "Std. Error", "t value", "Pr(>|t|)")]
  
  all_regression_results <- rbind(all_regression_results, reg_df)
}

# 添加显著性标记
all_regression_results$Significance <- ifelse(
  all_regression_results$`Pr(>|t|)` < 0.001, "***",
  ifelse(all_regression_results$`Pr(>|t|)` < 0.01, "**",
         ifelse(all_regression_results$`Pr(>|t|)` < 0.05, "*",
                ifelse(all_regression_results$`Pr(>|t|)` < 0.1, ".", "")))
)

write.csv(all_regression_results, 
          "PLS_Results/05_inner_regression_all_combined.csv", 
          row.names = FALSE)

# 创建简化报告表格（仅显示非截距项）
regression_report <- all_regression_results[
  all_regression_results$Predictor != "Intercept", 
]

write.csv(regression_report, 
          "PLS_Results/05_inner_regression_report_clean.csv", 
          row.names = FALSE)

# 6. 保存外部模型（载荷）
outer_model_df <- as.data.frame(outer_model)
write.csv(outer_model_df, "PLS_Results/06_outer_model_loadings.csv", row.names = TRUE)

# 7. 保存效应分解
if(!is.null(effects_results)) {
  effects_df <- as.data.frame(effects_results)
  write.csv(effects_df, "PLS_Results/07_effects_decomposition.csv", row.names = TRUE)
}

# 8. 保存潜变量得分（可与原始标识符合并）
scores_df <- as.data.frame(dat_pls$scores)
scores_with_id <- cbind(identifiers, scores_df)
write.csv(scores_with_id, "PLS_Results/08_latent_variable_scores.csv", row.names = FALSE)

# 9. 保存单维性检查结果
if(!is.null(unidim_results)) {
  unidim_df <- as.data.frame(unidim_results)
  write.csv(unidim_df, "PLS_Results/09_unidimensionality.csv", row.names = TRUE)
}

# 10. 保存交叉载荷（判别效度）
if(!is.null(crossloadings)) {
  crossload_df <- as.data.frame(crossloadings)
  write.csv(crossload_df, "PLS_Results/10_cross_loadings.csv", row.names = TRUE)
}

# 11. 保存完整模型对象（RDS格式）
saveRDS(dat_pls, "PLS_Results/11_complete_pls_model.rds")


# ==================== 第六部分：核心可视化（简化版）====================
cat("========== Generating Core Visualizations ==========\n")

# 设置图形参数
par(family = "sans")

# 1. R²柱状图（展示解释力）
png("PLS_Results/plot_01_r_squared.png", width = 1200, height = 700, res = 150)
par(mar = c(8, 4, 3, 2))
r2_values <- inner_summary$R2
r2_values <- r2_values[!is.na(r2_values)]

barplot(r2_values, 
        names.arg = names(r2_values),
        las = 2,
        col = "steelblue",
        border = "white",
        ylim = c(0, max(r2_values) * 1.2),
        main = "R-squared of Endogenous Variables (Variance Explained)",
        ylab = "R-squared",
        cex.names = 1.0)

abline(h = c(0.19, 0.33, 0.67), lty = 2, col = c("red", "orange", "green"))
legend("topright", 
       legend = c("Strong (>0.67)", "Moderate (0.33-0.67)", "Weak (0.19-0.33)"),
       lty = 2, col = c("green", "orange", "red"),
       cex = 0.9, bty = "n")

text(x = 1:length(r2_values), 
     y = r2_values + max(r2_values) * 0.05,
     labels = round(r2_values, 3),
     cex = 1.0)
dev.off()

# 2. Bootstrap显著性可视化（关键图）
if(!is.null(dat_pls$boot) && !is.null(dat_pls$boot$paths)) {
  png("PLS_Results/plot_02_bootstrap_significance.png", width = 1400, height = 900, res = 150)
  par(mar = c(12, 5, 4, 2))
  
  boot_data <- as.data.frame(dat_pls$boot$paths)  # 修改这里
  boot_data$Path <- rownames(boot_data)
  
  # 只显示非零路径
  boot_data <- boot_data[abs(boot_data$Original) > 0.001, ]
  
  # 计算是否显著
  boot_data$Significant <- ifelse(
    (boot_data$perc.025 > 0 & boot_data$perc.975 > 0) | 
      (boot_data$perc.025 < 0 & boot_data$perc.975 < 0),
    TRUE, FALSE
  )
  
  # 颜色设置
  colors <- ifelse(boot_data$Significant, "darkgreen", "gray60")
  
  # 绘制路径系数及置信区间
  plot(1:nrow(boot_data), boot_data$Original,
       ylim = range(c(boot_data$perc.025, boot_data$perc.975)),
       pch = 19, col = colors, cex = 1.5,
       xlab = "", ylab = "Path Coefficient",
       main = "Path Coefficients with 95% Bootstrap Confidence Intervals",
       xaxt = "n")
  
  # 添加置信区间
  arrows(1:nrow(boot_data), boot_data$perc.025,
         1:nrow(boot_data), boot_data$perc.975,
         angle = 90, code = 3, length = 0.1, col = colors, lwd = 2)
  
  # 添加零线
  abline(h = 0, lty = 2, col = "red", lwd = 1.5)
  
  # X轴标签
  axis(1, at = 1:nrow(boot_data), labels = boot_data$Path, 
       las = 2, cex.axis = 0.8)
  
  # 图例
  legend("topright",
         legend = c("Significant (p < 0.05)", "Not Significant"),
         pch = 19, col = c("darkgreen", "gray60"),
         cex = 1.0, bty = "n")
  
  dev.off()
}

# 3. 外部载荷柱状图（仅多指标潜变量）
if(nrow(outer_model) > 7) {
  png("PLS_Results/plot_03_outer_loadings.png", width = 1200, height = 700, res = 150)
  par(mar = c(8, 4, 3, 2))
  
  loadings <- outer_model$loading
  names(loadings) <- outer_model$name
  
  colors <- ifelse(loadings >= 0.7, "darkgreen",
                   ifelse(loadings >= 0.6, "orange", "red"))
  
  barplot(loadings,
          las = 2,
          col = colors,
          border = "white",
          ylim = c(0, 1.2),
          main = "Outer Model Loadings (Measurement Quality)",
          ylab = "Loading Value",
          cex.names = 0.9)
  
  abline(h = c(0.6, 0.7), lty = 2, col = c("orange", "darkgreen"))
  legend("topright",
         legend = c("Good (>=0.7)", "Acceptable (0.6-0.7)", "Weak (<0.6)"),
         fill = c("darkgreen", "orange", "red"),
         cex = 0.9, bty = "n")
  
  text(x = 1:length(loadings),
       y = loadings + 0.05,
       labels = round(loadings, 3),
       cex = 0.8)
  
  dev.off()
}

# 4. 效应分解可视化（如果存在间接效应）
if(!is.null(effects_results)) {
  png("PLS_Results/plot_04_effects_decomposition.png", width = 1400, height = 800, res = 150)
  par(mar = c(12, 4, 3, 2))
  
  effects_df <- as.data.frame(effects_results)
  
  # 检查是否有必要的列
  if("direct" %in% colnames(effects_df) && "total" %in% colnames(effects_df)) {
    
    # 提取数值列
    effects_matrix <- cbind(
      Direct = as.numeric(effects_df$direct),
      Indirect = as.numeric(effects_df$indirect),
      Total = as.numeric(effects_df$total)
    )
    
    # 设置行名
    if("relationships" %in% colnames(effects_df)) {
      rownames(effects_matrix) <- effects_df$relationships
    } else {
      rownames(effects_matrix) <- rownames(effects_df)
    }
    
    # 只保留非全NA的行
    valid_rows <- rowSums(!is.na(effects_matrix)) > 0
    effects_matrix <- effects_matrix[valid_rows, , drop = FALSE]
    
    if(nrow(effects_matrix) > 0) {
      barplot(t(effects_matrix), 
              beside = TRUE,
              las = 2,
              col = c("steelblue", "coral", "darkgreen"),
              border = "white",
              main = "Direct, Indirect, and Total Effects",
              ylab = "Effect Size",
              legend.text = c("Direct", "Indirect", "Total"),
              args.legend = list(x = "topright", bty = "n", cex = 0.9),
              cex.names = 0.7)
    }
  }
  
  dev.off()
}

# 5. 模型质量汇总图
png("PLS_Results/plot_05_model_quality_summary.png", width = 1000, height = 600, res = 150)
par(mar = c(8, 4, 3, 2))

quality_metrics <- c(
  GoF = gof_value,
  Avg_R2 = mean(r2_values, na.rm = TRUE),
  Avg_Loading = mean(outer_model$loading, na.rm = TRUE)
)

barplot(quality_metrics,
        col = c("purple", "steelblue", "darkgreen"),
        border = "white",
        ylim = c(0, 1),
        main = "Model Quality Metrics Summary",
        ylab = "Value",
        las = 2)

text(x = seq(0.7, by = 1.2, length.out = length(quality_metrics)), 
     y = quality_metrics + 0.05,
     labels = round(quality_metrics, 3),
     cex = 1.1)

abline(h = 0.7, lty = 2, col = "red", lwd = 1.5)
text(0.5, 0.75, "Quality Threshold = 0.7", cex = 0.9, col = "red")

dev.off()

cat("Core visualizations saved to PLS_Results folder\n\n")
