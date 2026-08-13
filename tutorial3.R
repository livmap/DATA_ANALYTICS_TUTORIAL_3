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

data <- data %>%
  mutate(TorqueClamped = case_when(
    Torque < lower_limit ~ lower_limit,
    Torque > upper_limit ~ upper_limit,
    TRUE ~ Torque
  ))

duplicate_ids <- data |>
  count(ProductID) |>
  filter(n > 1)

glimpse(duplicate_ids)

print(nrow(duplicate_ids))

duplicate_records <- data %>%
  filter(ProductID %in% (data %>% count(ProductID) %>% filter(n > 1) %>% pull(ProductID))) %>%
  arrange(ProductID)

print(duplicate_records)

data_clean <- data %>%
  distinct()

n_before <- nrow(data)
n_after <- nrow(data_clean)

print(paste("Number of records before removing duplicates:", n_before))
print(paste("Number of records after removing duplicates:", n_after))



data <- data %>%
  mutate(Type = case_when(
    Type == "Low" ~ "L",
    Type == "Medium" ~ "M",
    Type == "High" ~ "H",
    Type == "low" ~ "L",
    Type == "medium" ~ "M",
    Type == "high" ~ "H",
    TRUE ~ Type
  ))

result <- data %>%
  count(Type, sort = TRUE)

print(result)

result <- data %>%
  count(MachineFailure) %>%
  mutate(Percentage = round(100 * n / sum(n), 2))

print(result)

data %>%
  count(MachineFailure) %>%
  ggplot(aes(x = factor(MachineFailure), y = n)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(
    title = "Distribution of MachineFailure",
    x = "MachineFailure (0 = No Failure, 1 = Failure)",
    y = "Number of Observations"
  ) +
  theme_minimal()

ggsave("MachineFailureBarChart.pdf", width = 7, height = 5)

set.seed(123)  # for reproducibility

majority_class <- data %>%
  filter(MachineFailure == 0)

minority_class <- data %>%
  filter(MachineFailure == 1)

minority_oversampled <- minority_class %>%
  slice_sample(n = nrow(majority_class), replace = TRUE)

data_balanced <- bind_rows(majority_class, minority_oversampled)

result <-data_balanced %>%
  count(MachineFailure) %>%
  mutate(Percentage = round(100 * n / sum(n), 2))

print(result)

validation_clean <- validation %>%
  mutate(Type = case_when(
    Type %in% c("Low", "low")   ~ "L",
    Type %in% c("Medium", "medium") ~ "M",
    Type %in% c("High", "high") ~ "H",
    TRUE ~ Type
  )) %>%
  distinct() %>%
  mutate(TorqueClamped = case_when(
    Torque < lower_limit ~ lower_limit,
    Torque > upper_limit ~ upper_limit,
    TRUE ~ Torque
  ))