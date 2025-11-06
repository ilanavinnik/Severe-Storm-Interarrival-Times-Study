#Part 4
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

# Temporal independence plot
storm_data_2023 <- storm_data[Year == 2023]
storm_data_2023 <- storm_data_2023 %>%
  mutate(
    Simplified_Name = Name %>%
      gsub("\\bSevere Weather\\b", "SW", ., ignore.case = TRUE) %>%  
      gsub("\\bHail Storms\\b", "HS", ., ignore.case = TRUE) %>%     
      gsub("\\s*\\([^\\)]+\\)", "", .)                              
  )
storm_data_adjusted <- storm_data_2023 %>%
  arrange(`Begin Date`) %>% 
  mutate(
    Row = row_number(),  
    Duration_Days = as.numeric(difftime(`End Date`, `Begin Date`, units = "days")),
    Event_Type = case_when(  # Example categorization of events
      grepl("Severe Weather", Name, ignore.case = TRUE) ~ "Severe Weather (SW)",
      grepl("Tornado", Name, ignore.case = TRUE) ~ "Tornado",
      grepl("Hail", Name, ignore.case = TRUE) ~ "Hail Storms (HS)",
      TRUE ~ "Other"
    )
  )

ggplot(storm_data_adjusted) +
  geom_segment(
    aes(
      x = `Begin Date`,
      xend = `End Date`,
      y = Row,
      yend = Row
    ),
    size = 5,  
    lineend = "round"  
  ) +
  scale_x_date(
    date_labels = "%b",  
    date_breaks = "1 month",  
    expand = c(0.05, 0.05)  
  ) +
  scale_y_continuous(
    breaks = storm_data_adjusted$Row,
    labels = storm_data_adjusted$Simplified_Name, 
    limits = c(0, max(storm_data_adjusted$Row) + 1),
    expand = c(0, 0)
  ) +
  labs(
    title = "",
    x = "",
    y = ""
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.text.x = element_text(size = 14, angle = 0, hjust = 0.5),  
    axis.text.y = element_text(size = 12, hjust = 1),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    legend.position = "none",  
    panel.grid.major.x = element_line(color = "white", size = 0.5, linetype = "dotted"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "white", color = "white"),  # Set panel background to white
    plot.background = element_rect(fill = "white", color = "white"),
    axis.line = element_line(color = "black", size = 1)
  ) 
# Save the plot with specific dimensions
ggsave("storm_duration_plot.png", width = 15, height = 10, dpi = 300)