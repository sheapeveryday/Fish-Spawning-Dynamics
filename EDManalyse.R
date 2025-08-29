library(rEDM)
library(ggplot2)
library(dplyr)
library(parallel)
library(patchwork)


################# 2013~2022 年 #################
# 2013(1-71), 2014(72-142), 2015(143 213), 2017(214 284)
# 2018(285 355), 2019(356 426), 2020(427 497), 2022(498 568)
Year = read.csv("D:/LYK file/EDMpaper/EDM/Spawning season2013-2022.csv") # 2016,2021 no data


# Testing for endogenous dynamics
rho_E <- EmbedDimension(dataFrame = Year, lib = "1 355", pred = "370 390",
                        columns = "Fp", target = "Fp", Tp=3, maxE = 10)
p1 <- ggplot(rho_E, aes(x = E, y = rho)) +
  geom_line(color = "black", linewidth = 1) +  
  geom_point(color = "darkgrey", size = 3) +  
  scale_x_continuous(breaks = c(2, 4, 6, 8, 10)) +  
  labs(title = "(a)",
       x = "Embedding Dimension",
       y = "Prediction skill (ρ)"
  ) +
  theme_minimal() 



rho_theta <- PredictNonlinear(dataFrame = Year, lib = "1 284", pred = "305 355",
                              target = "Fp", columns = "Fp", Tp=1, E = 5)




spx_year <- Simplex(dataFrame = Year, lib = "1 355", pred = "385 388", E = 5, 
                    columns = "Q_n	dQ_n1	dT_n	dT_n1	Fp1",
                    target = "Fp", Tp = 0, showPlot = T)




smap_year <- SMap(dataFrame = Year, lib = "1 355", pred = "380 420", E = 5, theta = 7,
                  columns = "Q_n1	dQ_n1	dT_n	dT_n1	Fp1",
                  target = "Fp", Tp=0, embedded = T, parameterList = T)
ggplot(smap_year[["predictions"]], aes(x = Time)) +
  geom_col(aes(y = Observations), fill= "lightblue") + 
  geom_line(aes(y = Predictions), color = "red", linewidth=1) +
  theme_minimal()






##########################   Training set fitting  ####################
vec <- c("Q_n", "Q_n1", 
         "T_n", "T_n1", 
         "dQ_n", "dQ_n1",
         "dT_n", "dT_n1")


combinations <- combn(vec, 4)
n_com <- ncol(combinations)
combination_list <- list()

for (i in 1:n_com) {
  combination_list[[i]] <- c(combinations[, i], "Fp1")
}


results_list <- list()

# Smap analysis
for (i in seq_along(combination_list)) {
  current_vars <- combination_list[[i]]

  smap_result <- tryCatch({
    SMap(dataFrame = Year,
         lib = "1 284",
         pred = "285 355",
         E = 5,
         theta = 8,
         columns = paste(current_vars, collapse = " "),
         target = "Fp",
         Tp = 0,
         embedded = TRUE)
  }, error = function(e) {
    message(paste("处理组合", i, "时出错:", e$message))
    return(NULL)
  })
  error = ComputeError(smap_result[["predictions"]]$Observations, smap_result[["predictions"]]$Predictions)$rho
  
  results_list[[i]] <- list(
    variables = current_vars,
    result = smap_result,
    error = error
  )
}


all_predictions <- data.frame()

for (i in seq_along(results_list)) {
  if (!is.null(results_list[[i]]) && !is.null(results_list[[i]]$result) &&
      !is.null(results_list[[i]]$result[["predictions"]])) {

    pred_data <- results_list[[i]]$result[["predictions"]]
    pred_data$error <- results_list[[i]]$error
    pred_data$combination <- i
    all_predictions <- rbind(all_predictions, pred_data)
  }
}


max_combinations <- 495
n_valid <- min(length(results_list), max_combinations)
gray_levels <- seq(0.2, 0.8, length.out = n_valid)
gray_colors <- sapply(gray_levels, function(g) {
  rgb(g, g, g, alpha = 0.6)  
})


all_predictions$combination <- factor(all_predictions$combination)

# 
ggplot() +
  geom_col(data = all_predictions %>% filter(combination == 1),
           aes(x = Time, y = Observations), fill = "lightblue", alpha = 0.7) +

  geom_line(data = all_predictions,
            aes(x = Time, y = Predictions, group = combination, color = combination),
            linewidth = 0.8) +

  scale_color_manual(values = gray_colors) +

  labs(title = "不同变量组合的SMap预测结果比较",
       x = "时间",
       y = "值") +

  theme_minimal() +
  theme(legend.position = "none",  
        plot.title = element_text(hjust = 0.5, size = 14),
        axis.title = element_text(size = 12),
        axis.text = element_text(size = 10))

#  sorted error
error_df <- data.frame(
  combination = 1:length(results_list),
  error = sapply(results_list, function(x) x$error)
)
# top 10 error
top10_errors <- head(error_df[order(-error_df$error), ], 10)
top10_errors$combination <- factor(top10_errors$combination, levels = top10_errors$combination)

p2 <- ggplot(top10_errors, aes(x = combination, y = error)) +
  geom_col(fill = "darkgrey", color = "black", alpha = 0.7, width = 0.3) +
  labs(title = "(b)",
       x = "Combination",
       y = "Prediction skill (ρ)") +
  theme_minimal() +
  theme(axis.text.x = element_text(hjust = 1, size = 10),  
        axis.title = element_text(size = 12))

p1 | p2




##########################   testing   ####################

selected_indices <- c(55, 35, 44)
selected_combinations <- combination_list[selected_indices]

results_list <- list()

for (i in seq_along(selected_combinations)) {
  current_vars <- selected_combinations[[i]]
  original_index <- selected_indices[i]  # 保存原始索引

  smap_result <- tryCatch({
    SMap(dataFrame = Year, 
         lib = "1 355", 
         pred = "360 420", 
         E = 5, 
         theta = 7,
         columns = paste(current_vars, collapse = " "), 
         target = "Fp", 
         Tp = 0, 
         embedded = TRUE)
  }, error = function(e) {
    message(paste("处理组合", original_index, "时出错:", e$message))
    return(NULL)
  })
  
  # 计算误差
  error <- if (!is.null(smap_result)) {
    ComputeError(smap_result[["predictions"]]$Observations, 
                 smap_result[["predictions"]]$Predictions)$rho
  } else {
    NA
  }
  
  results_list[[i]] <- list(
    original_index = original_index,
    variables = current_vars,
    result = smap_result,
    error = error
  )
}



all_predictions <- data.frame()
  
for (i in seq_along(results_list)) {
  if (!is.null(results_list[[i]]$result)) {
    pred_data <- results_list[[i]]$result[["predictions"]]
    pred_data$combination <- results_list[[i]]$original_index
    pred_data$error <- results_list[[i]]$error
    all_predictions <- rbind(all_predictions, pred_data)
  }
}
  

custom_colors <- c("#DD8452", "#4C72B0", "#55A868")


colors_to_use <- rep(custom_colors, length.out = length(selected_indices))

pred1 <- ggplot() +
  geom_col(data = all_predictions %>% filter(combination == selected_indices[1]), 
           aes(x = Time, y = Observations, fill = "Observation"), alpha = 0.7) +
  
  geom_line(data = all_predictions, 
            aes(x = Time, y = Predictions, 
                group = factor(combination), 
                color = factor(combination),
                linetype = factor(combination)),  # 添加线型映射
                linewidth = 1) +
  
  scale_color_manual(
    values = colors_to_use, 
    labels = c("Q(t-1), dQ(t-1), dT(t), dT(t-1)", 
                   "Q(t), dQ(t-1), dT(t), dT(t-1)",
                   "Q(t-1), dQ(t-1), T(t), dT(t-1)"),
    name = NULL  
  ) +
  
  scale_linetype_manual(
    values = c("solid", "dashed", "twodash"),  
    labels = c("Q(t-1), dQ(t-1), dT(t), dT(t-1)",
                   "Q(t), dQ(t-1), dT(t), dT(t-1)",
                   "Q(t-1), dQ(t-1), T(t), dT(t-1)"),
    name = NULL
  ) +
  
  scale_fill_manual(
    values = "grey",
    labels = "Observation",
    name = NULL 
  ) +
  
  labs(title = "(a)",
       x = "Day",
       y = "Abundance proportion") +
  
  scale_x_continuous(
    breaks = c(360, 380, 400, 420),
    labels = c(0, 20, 40, 60)
  ) +
  
  
  theme_minimal() +
  theme(
    legend.position = c(0, 1),  
    legend.direction = "vertical",    
    legend.justification = c(0, 1),   
    axis.text.x = element_text(hjust = 1, size = 10),
    legend.key.width = unit(1, "cm"),
    legend.spacing.y = unit(0.1, "pt"),  
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")
  )





################# 2013~2024 年 #################
# 2013:1-71, 2014:72-142, 2015:143:213, 2017:214:284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695
dir <- "D:/LYK file/EDMpaper/EDM/Spawn2013-2024.csv"
spawn <- read.csv(dir)
spawn_std <- spawn %>%
  mutate(Time = 1:nrow(spawn)) %>%
  select(Time, Fp, Fp1, Fp2, Q, Q1, Q2, dQ, dQ1, dQ2, Temp, T1, T2, dT, dT1, dT2) %>%
  mutate(
    across(c(Q, Q1, Q2, dQ, dQ1, dQ2, Temp, T1, T2, dT, dT1, dT2),  # 对选中的列
           ~ as.numeric(scale(.x)), # 标准化并转换为向量
           .names = "{.col}n")      # 新列名后缀为"n"
  )  

# Testing for endogenous dynamics
rho_E19 <- EmbedDimension(dataFrame = spawn_std, lib = "1 355", pred = "370 390",
                          columns = "Fp", target = "Fp", Tp=3, maxE = 10)
rho_E24 <- EmbedDimension(dataFrame = spawn_std, lib = "427 568", pred = "601 620",
                        columns = "Fp", target = "Fp", Tp=1, maxE = 10)


rE19 <- ggplot(rho_E19, aes(x = E, y = rho)) +
  geom_line(color = "black", linewidth = 1) +  
  geom_point(color = "darkgrey", size = 3) +  
  scale_x_continuous(breaks = c(2, 4, 6, 8, 10)) +  
  labs(title = "Model 3",
       x = "Embedding Dimension",
       y = "Prediction skill (ρ)"
  ) +
  theme_minimal() 

rE24 <- ggplot(rho_E24, aes(x = E, y = rho)) +
  geom_line(color = "black", linewidth = 1) +  
  geom_point(color = "darkgrey", size = 3) +  
  scale_x_continuous(breaks = c(2, 4, 6, 8, 10)) +  
  labs(title = "Model 4",
       x = "Embedding Dimension",
       y = "Prediction skill (ρ)"
  ) +
  theme_minimal() 

rE19 | rE24


smap_year <- SMap(dataFrame = spawn_std, lib = "497 642", pred = "643 695", E = 6, theta = 3,
                  columns = "Qn Tempn dQn dQ1n Fp1",
                  target = "Fp", Tp=0, embedded = T)
ggplot(smap_year[["predictions"]], aes(x = Time)) +
  geom_col(aes(y = Observations), fill= "lightblue") + 
  geom_line(aes(y = Predictions), color = "red", linewidth=1) +
  theme_minimal()



##########################   Testing   ####################
# 2013:1-71, 2014:72-142, 2015:143:213, 2017:214:284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695  

vec <- c("Qn", "Q1n", "Q2n",
         "Tempn", "T1n", "T2n",
         "dQn", "dQ1n", "dQ2n",
         "dTn", "dT1n", "dT2n")


combinations <- combn(vec, 5)
n_com <- ncol(combinations)
combination_list <- list()

for (i in 1:n_com) {
  combination_list[[i]] <- c(combinations[, i], "Fp1")
}

results_list <- list()


for (i in seq_along(combination_list)) {
  current_vars <- combination_list[[i]]

  smap_result <- tryCatch({
    SMap(dataFrame = spawn_std,
         lib = "427 568", 
         pred = "625 642", 
         E = 6,
         theta = 7,
         columns = paste(current_vars, collapse = " "),
         target = "Fp",
         Tp = 0,
         embedded = TRUE)
  }, error = function(e) {
    message(paste("处理组合", i, "时出错:", e$message))
    return(NULL)
  })
  error = ComputeError(smap_result[["predictions"]]$Observations, smap_result[["predictions"]]$Predictions)$rho

  results_list[[i]] <- list(
    variables = current_vars,
    result = smap_result,
    error = error
  )
}



all_predictions <- data.frame()


for (i in seq_along(results_list)) {
  if (!is.null(results_list[[i]]) && !is.null(results_list[[i]]$result) &&
      !is.null(results_list[[i]]$result[["predictions"]])) {

    pred_data <- results_list[[i]]$result[["predictions"]]
    pred_data$error <- results_list[[i]]$error
    pred_data$combination <- i
    
    all_predictions <- rbind(all_predictions, pred_data)
  }
}

write.csv(all_predictions, "D:/Desktop/pred.csv")


error_df <- data.frame(
  combination = 1:length(results_list),
  error = sapply(results_list, function(x) x$error)
)

top10_errors <- head(error_df[order(-error_df$error), ], 10)
top10_errors$combination <- factor(top10_errors$combination, levels = top10_errors$combination)


ggplot(top10_errors, aes(x = combination, y = error)) +
  geom_col(fill = "darkgrey", color = "black", alpha = 0.7, width = 0.3) +
  labs(title = "(b)",
       x = "Combination",
       y = "Prediction skill (ρ)") +
  theme_minimal() +
  theme(axis.text.x = element_text(hjust = 1, size = 10),  
        axis.title = element_text(size = 12))





##########################   Prediction  ####################

selected_indices <- c(243, 453, 250)
selected_combinations <- combination_list[selected_indices]
results_list <- list()

for (i in seq_along(selected_combinations)) {
  current_vars <- selected_combinations[[i]]
  original_index <- selected_indices[i]  
  
  smap_result <- tryCatch({
    SMap(dataFrame = spawn_std, 
         lib = "497 642", 
         pred = "643 695", 
         E = 6, 
         theta = 4,
         columns = paste(current_vars, collapse = " "), 
         target = "Fp", 
         Tp = 0, 
         embedded = TRUE)
  }, error = function(e) {
    message(paste("处理组合", original_index, "时出错:", e$message))
    return(NULL)
  })
  
  # 计算误差
  error <- if (!is.null(smap_result)) {
    ComputeError(smap_result[["predictions"]]$Observations, 
                 smap_result[["predictions"]]$Predictions)$rho
  } else {
    NA
  }
  
  results_list[[i]] <- list(
    original_index = original_index,
    variables = current_vars,
    result = smap_result,
    error = error
  )
}



all_predictions <- data.frame()

for (i in seq_along(results_list)) {
  if (!is.null(results_list[[i]]$result)) {
    pred_data <- results_list[[i]]$result[["predictions"]]
    pred_data$combination <- results_list[[i]]$original_index
    pred_data$error <- results_list[[i]]$error
    all_predictions <- rbind(all_predictions, pred_data)
  }
}


custom_colors <- c("#DD8452", "#4C72B0", "#55A868")

colors_to_use <- rep(custom_colors, length.out = length(selected_indices))

pred2 <- ggplot() +
  geom_col(data = all_predictions %>% filter(combination == selected_indices[1]), 
           aes(x = Time, y = Observations, fill = "Observation"), alpha = 0.7) +
  
  geom_line(data = all_predictions, 
            aes(x = Time, y = Predictions, 
                group = factor(combination), 
                color = factor(combination),
                linetype = factor(combination)), 
            linewidth = 1) +

  scale_color_manual(
    values = colors_to_use, 
    labels = c("Q(t), T(t), dQ(t), dQ(t-1), dT(t-1)", 
               "Q(t-1), T(t), dQ(t), dQ(t), dT(t-1)",
               "Q(t), T(t), dQ(t), dT(t-1), dT(t-1)"),
    name = NULL 
  ) +
  
  scale_linetype_manual(
    values = c("solid", "dashed", "twodash"),  
    labels = c("Q(t), T(t), dQ(t), dQ(t-1), dT(t-1)", 
               "Q(t-1), T(t), dQ(t), dQ(t), dT(t-1)",
               "Q(t), T(t), dQ(t), dT(t-1), dT(t-1)"),
    name = NULL
  ) +
  
  scale_fill_manual(
    values = "grey",
    labels = "Observation",
    name = NULL  
  ) +
  

  labs(title = "(b)",
       x = "Day",
       y = "Abundance proportion") +

  scale_x_continuous(
    breaks = c(643, 663, 683),
    labels = c(0, 20, 40)
  ) +
  
  
  theme_minimal() +
  theme(
    legend.position = c(0, 1),  
    legend.direction = "vertical",    
    legend.justification = c(0, 1),   
    axis.text.x = element_text(hjust = 1, size = 10),
    legend.key.width = unit(1, "cm"),
    legend.spacing.y = unit(0.1, "pt"),  
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")
  )


pred1 / pred2

