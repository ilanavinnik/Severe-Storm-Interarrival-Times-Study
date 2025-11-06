#Part 7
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

meanlog1<-5.526537
sdlog1<-0.5045152
meanlog2<-2.641743
sdlog2<-0.9431209
weight1<-0.2040161
weight2<-0.7959839
ll_mixture_cdf <- function(x) {
  cdf1 <- plnorm(x, meanlog = meanlog1, sdlog = sdlog1)
  cdf2 <- plnorm(x, meanlog = meanlog2, sdlog = sdlog2)
  return(weight1 * cdf1 + weight2 * cdf2)
}
observed_data <- na.omit(storm_data$Time)  
empirical_cdf <- ecdf(observed_data)
empirical_probs <- empirical_cdf(observed_data)

theoretical_probs <- sapply(observed_data, ll_mixture_cdf)
pp_data <- data.frame(Empirical = empirical_probs, Theoretical = theoretical_probs)
ggplot(pp_data, aes(x = Theoretical, y = Empirical)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  labs(title = "",
       x = "Theoretical CDF",
       y = "Empirical CDF") +
  theme_minimal() +
  theme(
    panel.background = element_blank(),  
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    axis.line = element_line(color = "black"), 
    plot.background = element_blank(),   
    axis.title = element_text(size = 10),  
    axis.text = element_text(size = 8),  
    legend.text = element_text(size = 8), 
    legend.title = element_text(size = 10) 
  )