library(brms)
library(dplyr)
library(ggplot2)
library(tidyr)
library(tidybayes)
library(loo)
library(broom)
library(broom.mixed)
library(marginaleffects)
library(patchwork) 
library(pROC)
library(scales)
library(rstanarm)
library(tidyverse)



############### Data Preprocessing ###############
dir <- "D:/LYK file/EDMpaper/ZeroInflated/Data/Spawn2013-2024.csv"
spawn <- read.csv(dir, colClasses = c(Year="factor"))
# 2013:1-71, 2014:72-142, 2015:143:213, 2017:214:284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695

fitdata <- spawn[1:355, ] # 2013-2018
# fitdata <- spawn[498:642, ] # 2022-2023
fitdata_std <- fitdata %>%
  select(Year, Month, Fp, Q, Q1, Q2, dQ, dQ1, dQ2,
         RISE, RISE1, RISE2, Temp, T1, T2, dT, dT1, dT2) %>%
  mutate(
    Time = 1:nrow(fitdata),
    # RISEn := cut(RISE, breaks = c(-Inf,1,4,Inf), labels = c("Low","Medium","High")),
    # RISE1n := cut(RISE1, breaks = c(-Inf,1,4,Inf), labels = c("Low","Medium","High")),
    across(c(Q, Q1, Q2, dQ, dQ1, dQ2, Temp, T1, T2, dT, dT1, dT2),  
           ~ as.numeric(scale(.x)), 
           .names = "{.col}n")     
  )  

stats <- fitdata %>%
  summarise(
    across(c(Q, Q1, Q2, dQ, dQ1, dQ2, Temp, T1, T2, dT, dT1, dT2), 
           list(mean = mean, sd = sd), 
           na.rm = TRUE)
  )




############### Model 2 ###############
model2 <- brm(
  brmsformula(Fp ~ s(Q2n) + s(dQ1n) + s(Tempn)+ s(dT2n) + (1|Year),
              zi ~ s(Q2n) + s(dQ1n) + s(Tempn)+ s(dT2n),
              phi ~ dQ1n + Tempn,
              family = zero_inflated_beta()
  ),
  data=fitdata_std, 
  control = list(adapt_delta = 0.99,  
                 max_treedepth = 15   
  ),
  warmup = 500,
  iter=3000,
  chains = 4,
  cores = 4
)

# saveRDS(model2, "D:/LYK file/EDMpaper/ZeroInflated/model/model2_s22to23.rds")
model2 <- readRDS("D:/LYK file/EDMpaper/ZeroInflated/model/model2_s13to18.rds")
# model2 <- readRDS("D:/LYK file/EDMpaper/ZeroInflated/model/model2_s22to23.rds")
summary(model2)


m2rep <- plot_pred(model2, fitdata_std)
print(m2rep$plot)





############### Test dataset ###############
####
# 2013:1-71, 2014:72-142, 2015:143-213, 2017:214-284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695
test <- spawn[356:426, ] # 2018
# test <- spawn[643:695, ] # 2024
cols_to_standardize <- c("Q", "Q1", "Q2", "dQ", "dQ1", "dQ2", "Temp","T1","T2","dT","dT1","dT2")
test_std <- test %>%
  select(Year, Month, Fp, Q, Q1, Q2, dQ, dQ1, dQ2, dT, dT1, dT2, Temp, T1, T2) %>%
  mutate(
    Time = 1:nrow(test),
    across(
      all_of(cols_to_standardize),
      ~ (.x - stats[[paste0(cur_column(), "_mean")]]) / 
        stats[[paste0(cur_column(), "_sd")]],
      .names = "{.col}n"
    ))

#######################  Discharge, Water temperature ############################

p_T <- ggplot(test_std, aes(x = Time, y = Temp)) + 
  geom_line(color = "#DD8452", linewidth = 0.8) +
  geom_hline(yintercept = 18, linetype = "dashed", color = "black") + 
  labs(x = "Day", y = "T (℃)", title = "(b)")+  
  theme_minimal() + 
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")
  ) 



baseline_Q <- 15000 
max_Q <- 35000       
dQ1_range <- range(test_std$dQ1, na.rm = TRUE) 
scale_factor <- (max_Q - baseline_Q) / max(abs(dQ1_range))

p_Q <- ggplot(test_std, aes(x = Time)) +
  # Q 
  geom_line(aes(y = Q, color = "Q"), linewidth = 0.8) + 
  # dQ1 
  geom_rect(
    aes(xmin = Time - 0.4,  
        xmax = Time + 0.4,
        ymin = baseline_Q,   
        ymax = baseline_Q + dQ1 * scale_factor, 
        fill = "dQ(t-1)"
    ),
    alpha = 0.3
  ) + 
  
  scale_color_manual(
    name = NULL,
    values = c("Q" = "#4C72B0"),
    labels = "Q"
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("dQ(t-1)" = "#4C72B0"),
    labels = "dQ(t-1)"
  ) +
  

  scale_y_continuous(
    name = expression(paste("Q (m"^"3", "/s)")),
    limits = c(0, max_Q),
    sec.axis = sec_axis(
      ~ (. - baseline_Q) / scale_factor,  
      name = expression(paste("dQ(t-1) (m"^"3", "/s)")),
      breaks = c(-4000, 0, 4000)
    )) + 
  labs(
    title = "(a)",
    x = "Day"
  ) +
  theme_minimal() +
  theme(
    axis.title.y.right = element_text(margin = margin(l = 10)),
    legend.position = c(0.25,0.85),  
    legend.box = "horizontal",  
    legend.spacing.x = unit(0.5, "cm"),  
    legend.key = element_blank(), 
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm"),
    legend.key.width = unit(1, "cm")
  )  


hydro <- p_Q | p_T



#################  ROC curve #####################
# 1. Posterior Probability (Fp < 0.5)
low_probs <- posterior_predict(model2) %>%
  as.data.frame() %>% 
  map_dbl(~ mean(.x < 0.05))  

# 2. label（uneffective spawning =1，effective spawning =0）
low_labels <- ifelse(fitdata_std$Fp < 0.05, 1, 0)

# 3. ROC analyze
roc_low <- roc(response = low_labels,
               predictor = low_probs,
               direction = "<")

# 4. Performance Metrics
threshold_df <- coords(
  roc_low, 
  x = "all", 
  ret = c("threshold", "specificity", "sensitivity")
) %>% 
  as_tibble() %>% 
  mutate(
    youden = sensitivity + specificity - 1,  # Youden index
    dist_to_top_left = sqrt((1-sensitivity)^2 + (1-specificity)^2) 
  )

# 5. Max Youden index
optimal_threshold <- threshold_df %>% 
  filter(youden == max(youden)) %>% 
  pull(threshold) %>% 
  mean() 

cat(sprintf("最优阈值: %.4f\n敏感度: %.2f%%\n特异度: %.2f%%",
            optimal_threshold,
            threshold_df$sensitivity[which.max(threshold_df$youden)] * 100,
            threshold_df$specificity[which.max(threshold_df$youden)] * 100))

#  ROC curve
roc_lowdf <- data.frame(
  FPR = 1 - roc_low$specificities,  # FPR 
  TPR = roc_low$sensitivities       # TPR
)
# AUC
auc_lval <- auc(roc_low)
auc_lci <- ci(roc_low)

r2 <- ggplot(roc_lowdf, aes(x = FPR, y = TPR)) +
  geom_path(color = "#1F77B4", size = 1.2) +
  geom_segment(aes(x = 0, xend = 1, y = 0, yend = 1), 
               color = "darkgray", linetype = "dashed") +
  annotate("text", x = 0.7, y = 0.3, 
           label = sprintf("AUC = %.3f (95%% CI: %.3f-%.3f)",
                           auc_lval, auc_lci[1], auc_lci[3]),
           size = 4) +
  labs(title = "(b)",
       x = "False positive rate",
       y = "True positive rate") +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")  
  )

# r1: (2013-2018 -> 2019); r2: (2022-2023 -> 2024)
r1 | r2





###### Predicted Probability Curve,
####### Observed Bar,
####### Binary Classification Confusion Matrix  ###################


post_pred_new <- posterior_predict(model2, newdata = test_std, re_formula = NA)

# probability that Fp < 0.05
pred_prob_low <- apply(post_pred_new, 2, function(x) mean(x < 0.05))

# binary classification predictions 
Pred_Status = ifelse(pred_prob_low > optimal_threshold, 
                     "Predicted ineffective", 
                     "Predicted effective")

Prediction_Diff = ifelse(Pred_Status == "Predicted ineffective" & test_std$Fp >= 0.05,
                         "FNR",
                          ifelse(Pred_Status == "Predicted effective" & test_std$Fp < 0.05,
                                 "FPR", "Correct predictions"))


plot_data <- data.frame(
  Date = test_std$Time,  
  Fp = test_std$Fp,
  pred_prob_low = pred_prob_low,
  Pred_Status = Pred_Status,
  Prediction_Diff = Prediction_Diff,
  Fp_Color = ifelse(test_std$Fp < 0.05, "Ineffective spawning", "Effective spawning")
)



p1 <- ggplot(plot_data, aes(x = Date)) +
  geom_line(aes(y = pred_prob_low, color = "Prediction probability"), size = 1.2) +

  geom_col(aes(y = Fp/(max(Fp)/0.7), fill = Fp_Color), 
           alpha = 0.4, width = 1) +
  
  geom_point(aes(y = ifelse(Pred_Status == "Predicted ineffective", 
                            0, NA), 
                 shape = "Predicted ineffective"), 
             color = "black", size = 1.5, stroke = 1) +
  geom_point(aes(y = ifelse(Pred_Status == "Predicted effective", 
                            1, NA), 
                 shape = "Predicted effective"), 
             color = "blue", size = 1.5, fill = NA, stroke = 1) +
  
  geom_hline(yintercept = optimal_threshold, linetype = "dashed", 
             color = "gray50", size = 0.8) +
  
  scale_y_continuous(
    name = "Prediction probability",
    limits = c(0, 1), 
    breaks = seq(0, 1, 0.2),
    sec.axis = sec_axis(
      ~ . * (max(plot_data$Fp)/0.7),  
      name = "Spawning proportion",
      breaks = seq(0, 0.3, 0.1), 
      labels = seq(0, 0.3, 0.1)  
    )
  ) +
  
  scale_color_manual(values = c("Prediction probability" = "#1F77B4")) +
  scale_fill_manual(values = c("Ineffective spawning" = "gray50", "Effective spawning" = "#FF7F0E")) +
  scale_shape_manual(values = c("Predicted ineffective" = 4, "Predicted effective" = 21)) +
  
  labs(x = "Day",
       title = "(c)") +

  theme_minimal(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")
  ) +
  guides(
    color = guide_legend(title = ""),
    shape = guide_legend(title = ""),
    fill = guide_legend(title = "")
  )



### Binary Classification Metrics and Confusion Matrix
Actual_Status = ifelse(test_std$Fp < 0.05, "Ineffective", "Effective")
Pred_Status = ifelse(pred_prob_low > optimal_threshold, 
                     "Ineffective", 
                     "Effective")

Pred_Status <- factor(Pred_Status, levels = c("Ineffective", "Effective"))
Actual_Status <- factor(Actual_Status, levels = c("Ineffective", "Effective"))


conf_matrix <- table(Pred_Status, Actual_Status)

print("混淆矩阵:")
print(conf_matrix)

accuracy <- sum(diag(conf_matrix)) / sum(conf_matrix)
precision <- conf_matrix[1,1] / sum(conf_matrix[1,])
recall <- conf_matrix[1,1] / sum(conf_matrix[,1])
f1_score <- 2 * (precision * recall) / (precision + recall)

cat("\n模型评估指标:\n")
cat("准确率:", round(accuracy, 4), "\n")
cat("精确率:", round(precision, 4), "\n")
cat("召回率:", round(recall, 4), "\n")
cat("F1分数:", round(f1_score, 4), "\n")

conf_matrix_df <- as.data.frame(conf_matrix)
colnames(conf_matrix_df) <- c("预测", "实际", "频数")


conf_matrix_df$百分比 <- paste0(round(conf_matrix_df$频数/sum(conf_matrix_df$频数)*100, 1), "%")

p2 <- ggplot(conf_matrix_df, aes(x = 实际, y = 预测)) +
  geom_tile(aes(fill = 频数), color = "white") +
  geom_text(aes(label = paste(频数, "\n", 百分比)), color = "black") +
  scale_fill_gradient(low = "lightblue", high = "#1F77B4") +
  theme_minimal() +
  theme(
    axis.title = element_text(size = 12),
    axis.text.x = element_text(size = 10),  
    axis.text.y = element_text(size = 10, angle = 90, hjust = 0.5, vjust = 0.5),  
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    plot.title = element_text(size = 14, hjust = 0)
  ) +
  labs(
    title = "(d)",
    fill = "Predicted count",
    x = "Actual class",
    y = "Predicted class"
  )



pred2019 <- p1 + plot_spacer() + p2 + plot_layout(widths = c(2, 0.2, 1))  
hydro / pred2019 + plot_layout(heights = c(1, 3))  
