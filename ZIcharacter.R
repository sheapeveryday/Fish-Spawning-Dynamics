library(brms)
library(dplyr)
library(ggplot2)
library(marginaleffects)
library(broom)
library(broom.mixed)
library(extraDistr)
library(modelsummary)
library(tidybayes)
library(ordbetareg)
library(rlang)
library(patchwork)
## ------------------- Input data  ------------------- ##

dir <- "D:/LYK file/EDMpaper/ZeroInflated/Data/Abundance proportion.csv"
spawn <- read.csv(dir)
obs_id <- 1:nrow(spawn)

custom_theme <- theme_bw() +
  theme(
    panel.border = element_blank(), 
  )  

calculate_flood_days <- function(flow_data) {
  n <- length(flow_data)
  flood_days <- rep(0, n)      
  rising_flow <- rep(0, n)      
  total_rising_flow <- rep(0, n) 
  
  current_flood_day <- 0
  current_period_start <- 0     
  
  for (i in 2:n) {
    if (flow_data[i] > flow_data[i-1]) {
      current_flood_day <- current_flood_day + 1
      flood_days[i] <- current_flood_day
      rising_flow[i] <- flow_data[i] - flow_data[i-1]
      
      if (current_flood_day == 1) {
        current_period_start <- i-1
      }

      total_rising_flow[i] <- sum(rising_flow[(current_period_start+1):i])
    } else {
      current_flood_day <- 0
      flood_days[i] <- 0
      rising_flow[i] <- 0
      total_rising_flow[i] <- 0
      current_period_start <- 0
    }
  }
  
  return(list(
    flood_days = flood_days,          
    total_rising_flow = total_rising_flow  
  ))
}




############## ZI characteristic）############################
## Zero-Inflation Marker Histogram
Fp <- spawn$Fp
Fp_zero <- ifelse(Fp == 0, -0.01, Fp)
Fp_nonzero <- Fp[Fp != 0]
p1 <- ggplot(data.frame(Fp = Fp_zero), aes(x=Fp)) + 
  geom_histogram(
    aes(fill = Fp < 0),
    binwidth = 0.05,
    boundary = 0, 
    color = "white",
    show.legend = T) + 
  geom_vline(xintercept = 0, linewidth = 1) + 
  scale_fill_viridis_d(
    option = "plasma",
    end = 0.5,
  ) + 
  labs(x = "Fish egg abundance proportions",
       y = "Count", fill = "Is zero?") + 
  custom_theme + 
  theme(legend.position = c(0.8, 0.8))


## 2：Non-Zero Component Histogram
p2 <- ggplot(data.frame(Fp = Fp_nonzero), aes(x=Fp)) + 
  geom_histogram(
    aes(y = after_stat(density), fill = Fp<0),
    binwidth = 0.05,
    boundary = 0, 
    color = "white",
    show.legend = FALSE
  ) + 
  scale_fill_viridis_d(
    option = "plasma",
    end = 0.5,
  ) + 

  geom_density(
    aes(color = Fp > 0),
    linewidth = 1.2,
    adjust = 0.5,  
    show.legend = FALSE
  ) +
  labs(x = "Non-zero abundance proportions",
       y = "Density") +
  custom_theme




# ## 3：Zero Values Proportion
grouped_data <- spawn %>%
  group_by(Year) %>%
  summarise(total_count = n(), zero_count = sum(Fp == 0))

grouped_data$zero_ratio <- grouped_data$zero_count / grouped_data$total_count
library(viridis)
p3 <- ggplot(grouped_data, aes(x = factor(Year), y = zero_ratio)) +
  geom_bar(stat = "identity",  
           fill = viridis(1, option = "plasma", begin = 0, end = 1)[1],
           width = 0.5) +
  xlab("Year") +
  ylab("Zero Value Proportion") +
  custom_theme





wrap_plots(p3, p1, ncol = 2) +
  plot_annotation(
    tag_levels = 'a',       
    tag_suffix = ')',       
    tag_prefix = '(',      
    tag_sep = ', '          
  ) &
  theme(
    plot.tag = element_text(
      size = 10,            
      face = "bold",        
      margin = margin(b = 5) 
    )
  )









