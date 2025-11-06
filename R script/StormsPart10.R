#Part 10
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



# PML

storm_data <- storm_data %>%
  arrange(desc(`CPI-Adjusted Cost`)) %>%
  mutate(
    Rank = row_number(),
    EP = Rank / (n() + 1),
    Return_Period = 1 / EP,
    Loss_Billions = `CPI-Adjusted Cost` / 1000
  )
annotation_data <- storm_data %>%
  slice(which.min(abs(Return_Period - 203.0)),
        which.min(abs(Return_Period - 101.5)),
        which.min(abs(Return_Period - 50.75)),
        which.min(abs(Return_Period - 20.3))) %>%
  mutate(
    Labels = paste0("TR ", round(Return_Period, 1), "\nPML(", round(1 / Return_Period * 100, 2), "%)")
  )

ggplot(storm_data, aes(x = Return_Period, y = Loss_Billions)) +
  geom_line(color = "red", size = 2) + 
  geom_point(data = annotation_data, aes(x = Return_Period, y = Loss_Billions), color = "blue", size = 3) +
  geom_text(
    data = annotation_data, 
    aes(x = Return_Period, y = Loss_Billions, label = Labels), 
    vjust = -1.5, hjust = 0.5, 
    size = 4, color = "black"
  ) +
  labs(
    title = "",
    x = "Return Period (Days)",  # x-axis title
    y = "Losses (Billions, CPI-Adjusted Cost)"  # y-axis title
  ) +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 14, color = "black"),  
    axis.title.y = element_text(size = 14, color = "black"),  
    axis.text.x = element_text(size = 12, color = "black"),  
    axis.text.y = element_text(size = 12, color = "black"), 
    axis.ticks.length = unit(0.25, "cm"), 
    axis.ticks = element_line(color = "black", size = 0.5),  
    axis.line = element_line(color = "black", size = 0.5), 
    panel.grid.major.x = element_blank(),  
    panel.grid.minor = element_blank(),    
    panel.grid.major.y = element_line(color = "grey", linetype = "dotted"),
    
  ) +
  scale_x_continuous(
    breaks = seq(0, max(storm_data$Return_Period) + 30, by = 20),
    limits = c(0, 230)  
  ) +
  scale_y_continuous(
    breaks = seq(0, 18, by = 2),  
    limits = c(0, 18)  
  )
storm_data <- data.frame(
  Return_Period = c(10, 20.3, 50.75, 101.5, 203),
  Loss_Billions = c(1, 3, 5, 7, 10)
)
annotation_data <- data.frame(
  Return_Period = c(20.3, 50.75, 101.5, 203),
  Loss_Billions = c(3, 5, 7, 10),
  Labels = c("TR 20.3\nPML(4.93%)", "TR 50.75\nPML(1.97%)", "TR 101.5\nPML(0.99%)", "TR 203\nPML(0.49%)")
)

# Save the plot with white background
ggsave("PML.png", bg = "white", width = 15, height = 10, dpi = 300)
