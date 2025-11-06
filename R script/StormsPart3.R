#Part 3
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

library(gridExtra)

# Barplot for number of storms with a table
setDT(storm_data)
storm_counts_by_year <- storm_data[, .N, by = Year]
setnames(storm_counts_by_year, "N", "Frequency")
all_years <- data.table(Year = seq(min(storm_data$Year), max(storm_data$Year)))
complete_storm_counts <- merge(all_years, storm_counts_by_year, by = "Year", all.x = TRUE)
complete_storm_counts[is.na(Frequency), Frequency := 0]

# Bar plot
storm_plot <- ggplot(complete_storm_counts, aes(x = Year, y = Frequency)) +
  geom_bar(stat = "identity", fill = "gray", color = "black") +  
  geom_text(aes(label = Frequency), vjust = -0.5, size = 4) +  
  labs(
    x = "",
    y = "Frequency"
  ) +
  scale_x_continuous(breaks = complete_storm_counts$Year, expand = expansion(mult = c(0.02, 0.02))) +  
  ylim(0, 25) +  
  theme_classic(base_size = 15) +  
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 12),  
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 14, margin = margin(r = 10)), 
    plot.title = element_blank(), 
    axis.ticks = element_line(color = "black"),
    axis.line = element_line(color = "black"),
    panel.grid = element_blank(), 
    panel.border = element_blank() 
  )

# Summary statistics table
summary_stats <- data.table(
  Statistic = c(
    "Minimum", 
    "Maximum", 
    "Range", 
    "Median", 
    "Mean", 
    "Mode", 
    "1st Quartile (Q1)", 
    "3rd Quartile (Q3)"
  ),
  Value = round(c(
    min(complete_storm_counts$Frequency),
    max(complete_storm_counts$Frequency),
    max(complete_storm_counts$Frequency) - min(complete_storm_counts$Frequency),
    median(complete_storm_counts$Frequency),
    mean(complete_storm_counts$Frequency),
    as.numeric(names(sort(table(complete_storm_counts$Frequency), decreasing = TRUE)[1])), 
    quantile(complete_storm_counts$Frequency, 0.25),
    quantile(complete_storm_counts$Frequency, 0.75)
  ), 2)
)

# Combine plot with table
storm_plot_with_table <- storm_plot +
  annotation_custom(
    grob = gridExtra::tableGrob(summary_stats, rows = NULL),
    xmin = min(complete_storm_counts$Year) + 10,  # Adjusted to fit table horizontally
    xmax = min(complete_storm_counts$Year) + 20,
    ymin = 10,  # Adjusted table position vertically
    ymax = 20
  )

# Print plot
print(storm_plot_with_table)

# Save with specified dimensions
ggsave("storm_plot_with_table.png", plot = storm_plot_with_table, width = 15, height = 10, dpi = 300)

