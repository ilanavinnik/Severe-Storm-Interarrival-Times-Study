#Part 2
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

# Change the path here
file_path <- "~/Desktop/Work in R/events-US-1980-2024.csv"
storm_data <- fread(file_path, sep = ",", fill = TRUE, header = TRUE, skip = 2)

# Change the path here too
file_path1 <- "~/Desktop/Work in R/state-freq-data.csv"
state_freq_data <- fread(file_path1, sep = ",", fill = TRUE, header = TRUE, skip = 1)
state_freq <- state_freq_data %>%
  dplyr::select(state, year, `severe storm`)
state_freq$state <- state.abb[match(state_freq$state, state.abb)]
state_freq$state <- tolower(state.name[match(state_freq$state, state.abb)])
state_freq <- state_freq %>%
  filter(year >= 1981)
state_storm_summary <- state_freq %>%
  group_by(state) %>%
  summarize(count = sum(`severe storm`, na.rm = TRUE))

# Process storm data
storm_data$Year <- as.numeric(substr(storm_data$`Begin Date`, 1, 4))
storm_data$`Begin Date` <- as.Date(as.character(storm_data$`Begin Date`), format = "%Y%m%d")
storm_data$`End Date` <- as.Date(as.character(storm_data$`End Date`), format = "%Y%m%d")

# Calculate inter-event duration
storm_data <- storm_data[order(`Begin Date`)]  # Sort by Begin Date
storm_data[, `Time` := c(NA, as.numeric(difftime(`Begin Date`[-1], `End Date`[-.N], units = "days") + 1))]

print(storm_data[, .(Name, `Begin Date`, `End Date`, `Time`)])

# Bar Plot
storm_data[, Year := year(`Begin Date`)]
storm_data[, Month := format(`Begin Date`, "%B")]
storm_data[, Month := factor(Month, levels = month.name)]
monthly_yearly_counts <- storm_data[, .N, by = .(Year, Month)]
all_years_months <- CJ(Year = 1981:2024, Month = month.name)
monthly_yearly_counts <- merge(all_years_months, monthly_yearly_counts, by = c("Year", "Month"), all.x = TRUE)
monthly_yearly_counts[is.na(N), N := 0]
monthly_totals <- monthly_yearly_counts[, .(TotalEvents = sum(N)), by = Month]
monthly_totals <- monthly_totals[order(TotalEvents)]
monthly_totals[, Month := factor(Month, levels = Month)]

ggplot(data = monthly_totals, aes(x = TotalEvents, y = Month, fill = TotalEvents)) +
  geom_bar(stat = "identity", color = "black", width = 0.8) +
  geom_text(aes(label = TotalEvents), hjust = 1.2, color = "black", size = 3) +
  scale_fill_gradient(low = "#FFB6C1", high = "#FF0000") +
  labs(x = "Total Number of Events") +
  theme_minimal(base_size = 15) +
  theme(
    axis.title.x = element_text(size = 13),
    axis.title.y = element_blank(),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    plot.title = element_blank(),
    legend.position = "none",
    panel.background = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.ticks = element_blank(),
    axis.line = element_line(color = "black"),
    plot.background = element_blank()
  )+
  coord_fixed(ratio = 1.8) 
