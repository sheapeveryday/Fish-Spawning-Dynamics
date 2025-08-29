library(nonlinearTseries)
library(tseriesChaos)
library(dplyr)
library(ggplot2)
library(zoo)
library(patchwork)

dir <- "D:/LYK file/EDMpaper/绘图/相平面图/phaseplane.csv"
data <- read.csv(dir)
# 2013:1-71, 2014:72-142, 2015:143:213, 2017:214:284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695

###########  Cumulative spawning proportion curves  ############

cumulative_df <- data %>%
  mutate(Time = 1:nrow(data)) %>%
  arrange(Year) %>%
  group_by(Year) %>%
  mutate(CumFp = cumsum(Fp)) 

custom_breaks <- c(0, 72, 143, 214, 285, 356, 427, 498, 569, 643)  
custom_labels <- c("2013", "2014", "2015", "2017", "2018", "2019", "2020", "2022", "2023", "2024") 

non_zero_points <- cumulative_df[cumulative_df$Fp != 0, ]

p1 <- ggplot(cumulative_df, aes(x = Time, y = CumFp, group = Year, color = Year)) +
  geom_line(linewidth = 0.5, color="black") +
  geom_point(
    data = non_zero_points,  
    shape = 21, size = 3, fill = "white", color="black"
  ) +
  labs(x = "Year", 
       y = "Cumulative spawning proportion") +
  scale_x_continuous(
    breaks = custom_breaks,
    labels = custom_labels
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")
  )


#######Contribution of top 5 days to annual total spawning biomass ###########

calculate_top_n_days <- function(data, n_days = 5) {
  result <- data %>%
    group_by(Year) %>%
    arrange(Year, desc(Fp)) %>%
    mutate(rank = row_number()) %>%
    filter(rank <= n_days) %>%
    summarise(top_n_sum = sum(Fp),
              total_sum = sum(data$Fp[data$Year == first(Year)]),
              proportion = top_n_sum / total_sum)
  return(result)
}


top_5_days <- calculate_top_n_days(data, 5)


p2 <- ggplot(top_5_days, aes(x = Year, y = proportion)) +
  geom_line(color = "grey25", size = 1) +
  geom_point(color = "grey25", size = 3) + 
  scale_x_continuous(breaks = top_5_days$Year) + 
  labs(x = "Year",
       y = "Spawning concentration ratio") +
  scale_y_continuous(
      limits = c(0,1)
  ) +
  
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") + 
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.ticks = element_line(color = "black"),
    axis.ticks.length = unit(0.2, "cm")
    # panel.grid = element_blank()  
  )


p1|p2



