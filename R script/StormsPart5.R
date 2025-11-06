#Part 5
# Load required libraries
library(readr)
library(fitdistrplus)
library(nortest)
library(agop)
library(grid)
library(vcd)
library(EnvStats)
library(goft)
library(MASS)
library(survival)
library(sn)
library(stats4)
library(lmomco)
library(evd)
library(fGarch)
library(fExtremes)
library(data.table)
library(ggplot2)
library(dplyr)
library(lubridate)
library(maps)
library(ggimage)
library(png)
library(ggrepel)
library(tm)
library(knitr)
library(kableExtra)
library(fitdistrplus)

# Change path here
file_path <- "~/Desktop/Work in R/events-US-1980-2024.csv"
storm_data <- fread(file_path, sep = ",", fill = TRUE, header = TRUE, skip = 2)

# Process storm data
storm_data$Year <- as.numeric(substr(storm_data$`Begin Date`, 1, 4))
storm_data$`Begin Date` <- as.Date(as.character(storm_data$`Begin Date`), format = "%Y%m%d")
storm_data$`End Date` <- as.Date(as.character(storm_data$`End Date`), format = "%Y%m%d")

# Calculate the inter-event duration
storm_data <- storm_data[order(`Begin Date`)]  # Sort by Begin Date
storm_data[, `Time` := c(NA, as.numeric(difftime(`Begin Date`[-1], `End Date`[-.N], units = "days") + 1))]

print(storm_data[, .(Name, `Begin Date`, `End Date`, `Time`)])








# PLOT 1 Logarithmic scale histogram
inter_arrival_times <- na.omit(storm_data$Time)
inter_arrival_df <- data.frame(Time = inter_arrival_times)

ggplot(inter_arrival_df, aes(x = Time)) +
  geom_histogram(aes(y = after_stat(density)),  
                 bins = 40, color = "black", fill = "gray") +  
  geom_density(color = "red", size = 1.2) + 
  scale_x_log10(
    breaks = c(1, 10, 100, 1000, 10000),  
    labels = c("1", "10", "100", "1,000", "10,000")  
  ) +
  labs(
    x = "Interarrival Time (days, log10 spacing)",  
    y = "Density"  
  ) +
  theme_classic(base_size = 15) +  
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.x = element_text(size = 12, margin = margin(t = 10)),  
    axis.title.y = element_text(size = 12, margin = margin(r = 10)),  
    plot.title = element_blank(),  
    axis.ticks = element_line(color = "black"),
    axis.line = element_line(color = "black"),
    panel.grid = element_blank(),  
    panel.border = element_blank(),  
    legend.position = "none"  
  )





# PLOT 2 Linear scale histogram
ggplot(inter_arrival_df, aes(x = Time)) +
  geom_histogram(aes(y = after_stat(density)),  
                 bins = 100, color = "black", fill = "gray") +  
  geom_density(color = "red", size = 1.2) +  
  labs(
    x = "Interarrival Time (days)",  
    y = "Density"  
  ) +
  ylim(0, 0.03) +  
  theme_classic(base_size = 15) +  
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.x = element_text(size = 12, margin = margin(t = 10)), 
    axis.title.y = element_text(size = 12, margin = margin(r = 10)), 
    plot.title = element_blank(),  
    axis.ticks = element_line(color = "black"),
    axis.line = element_line(color = "black"),
    panel.grid = element_blank(),  
    panel.border = element_blank(),  
    legend.position = "none"  
  )
