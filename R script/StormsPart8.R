#Part 8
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

# LL CDF
LL_fit <- ltmm(x, G = 2, distributions = c('lognormal','lognormal'), trunc = NULL)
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

summary_stats <- summary(x)
sd_interarrival <- sd(x)
mean_value<-mean(x)

# Theorerical Probability Values Based on CDF
time_thresholds <- sort(c(10,30,60,90,180,365))
LL_weights <- LL_fit$Pi
LL_cdf<- LL_fit$fitted_cdf
probabilities_LL <- LL_cdf(time_thresholds)
time_prob_df <- data.frame(Time = time_thresholds, Probability = round(probabilities_LL, 4))
print(time_prob_df)  
time_values <- time_prob_df$Time
probability_values <- time_prob_df$Probability
time_prob_df <- na.omit(time_prob_df)
specific_points <- data.frame(
  Time = c(30, 60, 90, 180),
  Probability = approx(time_prob_df$Time, time_prob_df$Probability, xout = c(30, 60, 90, 180))$y
)
# Simulation for computing the probabilities and confidence intervals

B <- 1000 
n <- 1000 
t0_range <- 10:365
# Function to simulate one set of inter-arrival times 
simulate_interarrival_times <- function(n, meanlog1, sdlog1, meanlog2, sdlog2, weight1, weight2) {
  samples1 <- rlnorm(n, meanlog1, sdlog1)
  samples2 <- rlnorm(n, meanlog2, sdlog2)
  mixture_samples <- c(
    sample(samples1, size = round(weight1 * n), replace = TRUE),
    sample(samples2, size = round(weight2 * n), replace = TRUE)
  )
  return(mixture_samples)
}

probs_matrix <- matrix(NA, nrow = B, ncol = length(t0_range))
for (b in 1:B) {
  sample_times <- simulate_interarrival_times(n, meanlog1, sdlog1, meanlog2, sdlog2, weight1, weight2)
  for (i in 1:length(t0_range)) {
    t0 <- t0_range[i]
    probs_matrix[b, i] <- mean(sample_times < t0)
  }
}
mean_prob <- apply(probs_matrix, 2, mean)
lower_bound_95 <- apply(probs_matrix, 2, function(x) quantile(x, probs = 0.025))
upper_bound_95 <- apply(probs_matrix, 2, function(x) quantile(x, probs = 0.975))

results_df <- data.frame(
  Days = t0_range,
  Simulation_Probability = mean_prob,
  Lower_95_CI = lower_bound_95,
  Upper_95_CI = upper_bound_95
)
# Kaplan-Meier Analysis
storm_data <- storm_data %>%
  mutate(
    event = ifelse(!is.na(`End Date`), 1, 0)  
  )
surv_data <- storm_data %>%
  dplyr::filter(!is.na(Time)) %>%
  dplyr::mutate(Time = as.numeric(Time))  
surv_obj <- Surv(time = surv_data$Time, event = surv_data$event)
# Fit the Kaplan-Meier estimator
km_fit <- survfit(surv_obj ~ 1, data = surv_data)
# Plot the Kaplan-Meier survival curve with confidence intervals and adjust risk table
p<-ggsurvfit(km_fit) +
  labs(
    title = "",
    x = "Time",
    y = "Survival Probability"
  ) +
  theme_minimal() +
  add_confidence_interval() +
  theme(
    panel.background = element_blank(),     
    panel.grid.major = element_blank(),     
    panel.grid.minor = element_blank(),      
    axis.line = element_line(color = "black"), 
    plot.background = element_blank()       
  )
p
storm_data <- fread(file_path, sep = ",", fill = TRUE, header = TRUE, skip = 2)
summary_km <- summary(km_fit, times = 365.25)


surv_data <- surv_data %>%
  filter(!is.na(Time)) %>%
  mutate(Time = as.numeric(Time))
km_fit <- survfit(Surv(Time, event) ~ 1, data = surv_data)
km_summary <- summary(km_fit)
times <- km_summary$time          
n_risk <- km_summary$n.risk        
n_event <- km_summary$n.event       
survival_probs <- numeric(length(times))
survival_probs[1] <- 1 - (n_event[1] / n_risk[1])
for (i in 2:length(times)) {
  survival_probs[i] <- survival_probs[i - 1] * (1 - (n_event[i] / n_risk[i]))
}
km_manual <- data.frame(Time = times, Survival = survival_probs)


km_summary <- summary(km_fit)
times <- km_summary$time                  
survival_probs <- km_summary$surv          
lower_ci <- km_summary$lower              
upper_ci <- km_summary$upper              
# Calculate the cumulative event probability (1 - S(t)) and its confidence bounds
cumulative_event_prob <- 1 - survival_probs
cumulative_event_lower <- 1 - upper_ci     
cumulative_event_upper <- 1 - lower_ci     
km_inverted <- data.frame(
  Time = times,
  Event_Probability = cumulative_event_prob,
  Lower_CI = cumulative_event_lower,
  Upper_CI = cumulative_event_upper
)

k<-ggplot(km_inverted, aes(x = Time, y = Event_Probability)) +
  geom_step(color = "black", size = 1) +  
  geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI), fill = "gray", alpha = 0.2) +  
  labs(
    title = "",
    x = "Time",
    y = "Cumulative Probability"
  ) +
  theme_minimal()+
  theme(
    panel.background = element_blank(),    
    panel.grid.major = element_blank(),     
    panel.grid.minor = element_blank(),      
    axis.line = element_line(color = "black"), 
    plot.background = element_blank()        
  )
plot(k)
plot(p)