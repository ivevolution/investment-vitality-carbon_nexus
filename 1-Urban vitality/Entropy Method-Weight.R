# 加载必要的包
library(dplyr)
library(tidyr)

# 读取数据
data <- read.csv("Weights.csv", stringsAsFactors = FALSE)

# 定义分组
pairs <- list(
  group1 = c("BENV1", "BENV2"),
  group2 = c("BENV5", "BENV6"),
  group3 = c("BENV3", "BENV7"),
  group4 = c("ECO1", "ECO2"),
  group5 = c("ECO3", "ECO4"),
  group6 = c("ECO6", "ECO7"),
  group7 = c("SOC2", "SOC3"),
  group8 = c("SOC4", "SOC5"),
  group9 = c("SOC6", "SOC7")
)

# 单独指标（只计算信息效用值）
single_indicators <- c("BENV4", "ECO5", "SOC1")

# 最值标准化函数
min_max_normalize <- function(x) {
  return((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
}

# 计算信息熵
calculate_entropy <- function(x) {
  n <- length(x)
  # 标准化到[0,1]
  x_norm <- min_max_normalize(x)
  # 避免对数运算中的0值
  x_norm[x_norm == 0] <- 1e-10
  # 计算比重
  p <- x_norm / sum(x_norm, na.rm = TRUE)
  # 计算熵值
  k <- 1 / log(n)
  e <- -k * sum(p * log(p), na.rm = TRUE)
  return(e)
}

# 计算信息效用值
calculate_utility <- function(e) {
  return(1 - e)
}

# 存储所有标准化结果
normalized_data <- data %>% select(City_ID, Year)

# 获取所有需要处理的指标
all_indicators <- unique(unlist(c(pairs, single_indicators)))

# 对所有指标进行最值标准化并保存
for(indicator in all_indicators) {
  if(indicator %in% colnames(data)) {
    normalized_data[[paste0(indicator, "_normalized")]] <- min_max_normalize(data[[indicator]])
  }
}

# 保存标准化结果
write.csv(normalized_data, "normalized_indicators.csv", 
          row.names = FALSE, fileEncoding = "UTF-8")

# 初始化结果数据框
results <- data.frame(
  Group = character(),
  Indicator = character(),
  Entropy = numeric(),
  Information_Utility = numeric(),
  Normalized_Weight = numeric(),
  stringsAsFactors = FALSE
)

# 处理两两分组的指标
for(i in 1:length(pairs)) {
  group_name <- names(pairs)[i]
  indicators <- pairs[[i]]
  
  # 计算每个指标的熵值和信息效用值
  group_results <- data.frame(
    Group = group_name,
    Indicator = indicators,
    Entropy = numeric(2),
    Information_Utility = numeric(2),
    Normalized_Weight = numeric(2)
  )
  
  for(j in 1:2) {
    ind <- indicators[j]
    if(ind %in% colnames(data)) {
      e <- calculate_entropy(data[[ind]])
      u <- calculate_utility(e)
      group_results$Entropy[j] <- e
      group_results$Information_Utility[j] <- u
    }
  }
  
  # 计算归一化权重（组内）
  total_utility <- sum(group_results$Information_Utility)
  group_results$Normalized_Weight <- group_results$Information_Utility / total_utility
  
  # 添加到总结果
  results <- rbind(results, group_results)
}

# 处理单独指标（只计算信息效用值）
for(ind in single_indicators) {
  if(ind %in% colnames(data)) {
    e <- calculate_entropy(data[[ind]])
    u <- calculate_utility(e)
    
    single_result <- data.frame(
      Group = "Single",
      Indicator = ind,
      Entropy = e,
      Information_Utility = u,
      Normalized_Weight = NA  # 单独指标不需要归一化权重
    )
    
    results <- rbind(results, single_result)
  }
}

# 保存结果
write.csv(results, "information_utility_weights.csv", 
          row.names = FALSE, fileEncoding = "UTF-8")

# 打印结果概览
print("Information Utility and Normalized Weights Calculation Completed!")
print(results)