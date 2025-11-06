#Part 9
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


# Simulation Plot Figure
time_prob_df$Label <- "Theoratical Probability"
mean_prob_df <- data.frame(t0_range = t0_range, mean_prob = mean_prob, Label = "Simulated Probability")
km_inverted$Label <- "Inverse Kaplan-Meier"
zoomed_combined_plot <- ggplot() +
  geom_line(data = time_prob_df, aes(x = Time, y = Probability, color = Label), size = 1, linetype=5) +
  geom_line(data = mean_prob_df, aes(x = t0_range, y = mean_prob, color = Label), size = 1, linetype = 10) +
  geom_step(data = km_inverted, aes(x = Time, y = Event_Probability, color = Label), size = 1) +
  geom_ribbon(data = data.frame(t0_range = t0_range, lower_bound_95 = lower_bound_95, upper_bound_95 = upper_bound_95),
              aes(x = t0_range, ymin = lower_bound_95, ymax = upper_bound_95),
              fill = "gray60", alpha = 0.3) +
  geom_ribbon(data = km_inverted, aes(x = Time, ymin = Lower_CI, ymax = Upper_CI),
              fill = "gray60", alpha = 0.2) +
  geom_vline(xintercept = mean_value, linetype = "dashed", color = "red", size = 1) +
  geom_vline(xintercept = mean_value + sd_interarrival, linetype = "dashed", color = "blue", size = 1) +
  geom_vline(xintercept = mean_value + 2 * sd_interarrival, linetype = "dashed", color = "blue", size = 1) +
  geom_text(aes(x = mean_value, y = 0.4, label = "Mean"), color = "red", size = 3, vjust = 2, angle = 90) +
  geom_text(aes(x = mean_value + sd_interarrival, y = 0.4, label = "Mean + 1 SD"), color = "blue", size = 3, vjust = 1, angle = 60) +
  geom_text(aes(x = mean_value + 2 * sd_interarrival, y = 0.4, label = "Mean + 2 SD"), color = "blue", size = 3, vjust = 1, angle = 60) +
  labs(x = "", y = "", title = "") +
  ylim(0, 1) + 
  scale_x_continuous(
    breaks = seq(0, 90, by = 10) 
  ) +
  scale_color_manual(
    name = "",
    values = c(
      "Theoratical Probability" = "black",
      "Simulated Probability" = "purple",
      "Inverse Kaplan-Meier" = "green"
    ),
    guide = guide_legend(nrow = 1, byrow = TRUE)
  ) +
  
  coord_cartesian(xlim = c(0, 90)) +
  theme_minimal() +
  theme(
    panel.grid.major = element_blank(),      
    panel.grid.minor = element_blank(),      
    axis.line = element_line(color = "black"), 
    axis.text.x = element_text(angle = 0, hjust = 1, size = 10),
    plot.title = element_text(hjust = 0.5),  
    plot.margin = margin(1, 1, 2, 1, "cm")  
  )

zoomed_plot <- zoomed_combined_plot + 
  theme(legend.position = "none")

main_plot <- ggplot() +
  geom_line(data = time_prob_df, aes(x = Time, y = Probability, color = Label), size = 1, linetype = 5) +
  geom_line(data = mean_prob_df, aes(x = t0_range, y = mean_prob, color = Label), size = 1, linetype = 10) +
  geom_step(data = km_inverted, aes(x = Time, y = Event_Probability, color = Label), size = 1) +
  geom_ribbon(data = data.frame(t0_range = t0_range, lower_bound_95 = lower_bound_95, upper_bound_95 = upper_bound_95),
              aes(x = t0_range, ymin = lower_bound_95, ymax = upper_bound_95),
              fill = "gray60", alpha = 0.3) +
  geom_ribbon(data = km_inverted, aes(x = Time, ymin = Lower_CI, ymax = Upper_CI),
              fill = "gray60", alpha = 0.2) +
  geom_rect(aes(xmin = 10, xmax = 60, ymin = 0.3, ymax = 0.75),
            color = "red", linejoin = "round", fill = NA, linetype = 2, size = 0.4) +
  geom_segment(aes(x = 10, xend = 140, y = 0.75, yend = 0.67), 
               color = "red", linetype = 2, size = 0.4) +
  geom_segment(aes(x = 60, xend = 140, y = 0.30, yend = 0.2), 
               color = "red", linetype = 2, size = 0.4) +
  labs(x = "Time (Days)", y = "Probability", title = "") +
  scale_color_manual(
    name = "Legend",
    values = c("Theoratical Probability" = "black",
               "Simulated Probability" = "purple",
               "Inverse Kaplan-Meier" = "green")
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",  
    panel.grid.major.x = element_blank(),  
    panel.grid.minor.x = element_blank(),  
    panel.grid.major.y = element_line(color = "lightgray", linetype = "dotted"),  
    panel.grid.minor.y = element_blank(),  
    axis.line = element_line(color = "black"),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11),
    plot.title = element_text(size = 14, hjust = 0.5)
  )
combined_plot <- ggdraw() +
  draw_plot(main_plot) +
  draw_plot(
    zoomed_plot +
      labs(x = "", y = "") +  
      theme(
        axis.title = element_text(size = 10),  
        axis.text = element_text(size = 8)  
      ),
    x = 0.15,  
    y = 0.01,   
    width = 0.9, 
    height = 0.85   
  )
print(combined_plot)
# Save the plot with white background
ggsave("combinedplot.png", bg = "white", width = 10, height = 8, dpi = 300)