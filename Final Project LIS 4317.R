
library(ggplot2)
library(tidyverse)

fuel_data <- read.csv("vehicles.csv")

str(fuel_data)

colnames(fuel_data)

# Visualization 1: Scatter plot showing average MPG comparison between City and Highway MPG

scatter_matrix <- ggplot(fuel_data, aes(x = city08, y = highway08)) +
  geom_point() +
  labs(x = "City MPG", y = "Highway MPG") +
  theme_minimal()

print(scatter_matrix)


# Visualization 2: Bar plot showing average CO2 emissions by vehicle drive type

barplot_co2 <- fuel_data %>%
  group_by(drive) %>%
  summarise(avg_co2 = mean(co2TailpipeGpm)) %>%
  ggplot(aes(x = reorder(drive, -avg_co2), y = avg_co2)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(x = "Drive Type", y = "Average CO2 Emissions (g/mile)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels for better readability

barplot_co2 <- barplot_co2 + ggtitle("Average CO2 Emissions by Vehicle Drive Type")

print(barplot_co2)


# Visualization 3: Bar plot showing the distribution of vehicle types

barplot_vehicle_types <- fuel_data %>%
  count(VClass) %>%
  ggplot(aes(x = reorder(VClass, n), y = n)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(x = "Vehicle Class", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +  # Rotate x-axis labels for better readability
  ggtitle("Distribution of Vehicle Types")

# Plot the bar plot
print(barplot_vehicle_types)