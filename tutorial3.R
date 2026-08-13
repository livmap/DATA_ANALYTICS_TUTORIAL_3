library(tidyverse)

data <- read_csv("Predictive_Maintenance_Data.csv")

glimpse(data)

missing_summary <- data |> 
    summarise(across(everything(), ~ sum(is.na(.)))) |>
    pivot_longer(everything(), names_to = "variable", values_to = "MissingCount") |>
    mutate(MissingPercent = round((MissingCount / nrow(data)) * 100, 2)) |>
    arrange(desc(MissingCount))

print(missing_summary)

missing_data <- data |> 
    mutate(across(everything(), function(x) as.integer(is.na(x)))) |>
    mutate(MissingTotal = rowSums(across(everything()))) |>
    filter(MissingTotal > 0)

glimpse(missing_data)

missing_data %>%
  select(-MissingTotal) %>%
  mutate(Observation = row_number()) %>%
  pivot_longer(-Observation, names_to = "Feature", values_to = "Missing") %>%
  ggplot(aes(x = Feature, y = Observation, fill = factor(Missing))) +
  geom_tile(color = "white", linewidth = 0.1) +
  scale_fill_manual(values = c("0" = "grey85", "1" = "firebrick"),
                     labels = c("Present", "Missing"),
                     name = "Value") +
  labs(title = "Pattern of Missing Values",
       x = "Feature", y = "Observation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank())

ggsave("MissingnessHeatmap.pdf", width = 8, height = 6)

Q1 <- quantile(data$Torque, 0.25, na.rm = TRUE)
Q3 <- quantile(data$Torque, 0.75, na.rm = TRUE)
IQR_Torque <- Q3 - Q1

lower_limit <- Q1 - 1.5 * IQR_Torque
upper_limit <- Q3 + 1.5 * IQR_Torque

print(paste("Lower Limit for Torque:", lower_limit))
print(paste("Upper Limit for Torque:", upper_limit))  

torque_outliers <- data %>%
  filter(Torque < lower_limit | Torque > upper_limit)

noOutliers <- nrow(torque_outliers)

print(paste("Number of Torque Outliers:", noOutliers))