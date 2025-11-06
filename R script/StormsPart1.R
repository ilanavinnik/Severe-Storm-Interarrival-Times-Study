#Part 1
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

# US map
usa_map <- map_data("state")
map_data_affected <- left_join(usa_map, state_storm_summary, by = c("region" = "state"))
state_labels <- data.frame(
  state = state.abb,
  region = tolower(state.name),
  long = state.center$x,
  lat = state.center$y
) %>%
  filter(region != "alaska" & region != "hawaii")

ggplot(map_data_affected, aes(x = long, y = lat, group = group, fill = count)) +
  geom_polygon(color = "black") +
  scale_fill_gradient(low = "pink", high = "red", na.value = "white", name = "Count") +
  coord_fixed(ratio = 1.3)+
  theme_void() +
  labs(title = "") +
  theme(legend.position = "right") +
  geom_text(data = state_labels, aes(x = long, y = lat, label = state), size = 3, color = "black", inherit.aes = FALSE)
