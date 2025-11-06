#Part 6
# Load necessary libraries
library(knitr)
library(data.table)
library(kableExtra)
library(readr)
library(ltmix)
library(ggplot2)
library(fitdistrplus)
library(nortest)
library(goftest)
library(MASS)
library(survival)
#help(ltmix)
library(gridExtra)
library(dplyr)
library(survival)
library(ggsurvfit)
library(gtsummary)
library(cardx)
library( cowplot)
#Change path here
file_path <- "~/Desktop/Work in R/events-US-1980-2024.csv"
storm_data <- fread(file_path, sep = ",", fill = TRUE, header = TRUE, skip = 2)
set.seed(123)
storm_data$Year <- as.numeric(substr(storm_data$`Begin Date`, 1, 4))
storm_data$`Begin Date` <- as.Date(as.character(storm_data$`Begin Date`), format = "%Y%m%d")
storm_data$`End Date` <- as.Date(as.character(storm_data$`End Date`), format = "%Y%m%d")

# Calculate the inter-event duration
storm_data <- storm_data[order(`Begin Date`)]  # Sort by Begin Date
storm_data[, `Time` := c(NA, as.numeric(difftime(`Begin Date`[-1], `End Date`[-.N], units = "days") + 1))]
x <- na.omit(storm_data$Time)
LL_fit <- ltmm(x, G = 2, distributions = c('lognormal','lognormal'), trunc = NULL)
summary(LL_fit)
#plot(LL_fit)
#LL_fit$Pars
#LL_fit$Pi
meanlog1<-LL_fit$Pars[[1]]["meanlog"]
sdlog1<-LL_fit$Pars[[1]]["sdlog"]
meanlog2<-LL_fit$Pars[[2]]["meanlog"]
sdlog2<-LL_fit$Pars[[2]]["sdlog"]
weight1<-LL_fit$Pi[1]
weight2<-LL_fit$Pi[2]
inter_arrival_times <- na.omit(storm_data$Time)
data <- data.frame(Time = inter_arrival_times)

ggplot(data, aes(x = Time)) +
  geom_histogram(aes(y = ..density..), bins = 100, color = "black", fill = "gray", alpha = 0.6) +
  stat_function(
    fun = function(x) {
      weight1 * dlnorm(x, meanlog = meanlog1, sdlog = sdlog1) + 
        weight2 * dlnorm(x, meanlog = meanlog2, sdlog = sdlog2)
    },
    color = "red",
    size = 1
  ) +
  labs(x = "Days", y = "Density", title = "") +
  ylim(0, 0.03) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 15),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 14),
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    legend.position = "none",            
    axis.line = element_line(color = "black")  
  )