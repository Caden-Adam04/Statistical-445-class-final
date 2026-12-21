data.batting <- read.csv("Batting.csv", header = TRUE)


library(dplyr)

data.batting <- read.csv("Batting.csv", header = TRUE)

set.seed(123)

sampled_data <- data.batting %>%
  filter(yearID >= 1977, yearID <= 2015) %>%
  group_by(playerID, yearID) %>%
  summarise(
    HR = sum(HR),
    AB = sum(AB),
    .groups = "drop"
  ) %>%
  filter(AB >= 300) %>%
  slice_sample(n = 2000)

View(sampled_data)

#- Includes seasons from 1977 through 2015.
#- Combines statistics for players who played for multiple teams in the same season.
#- Only includes players with at least 300 at-bats that season.
#- Randomly selects 2,000 observations.
#- Uses set.seed(123) to ensure you get the same sample every time.


mean(sampled_data$HR)

library(dplyr)
library(ggplot2)

yearly_data <- sampled_data %>%
  group_by(yearID) %>%
  summarise(Avg_HR = mean(HR))

ggplot(yearly_data, aes(x = yearID, y = Avg_HR)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Average Home Runs per Player (1977-2015)",
    x = "Year",
    y = "Average Home Runs"
  ) +
  theme_minimal()




yearly_rate <- sampled_data %>%
  group_by(yearID) %>%
  summarise(HR_Rate = 300 * sum(HR) / sum(AB))

ggplot(yearly_rate, aes(x = yearID, y = HR_Rate)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point() +
  labs(
    title = "Home Runs per 300 At-Bats",
    x = "Year",
    y = "HR per 100 AB"
  ) +
  theme_minimal()

#In 2016-2020 MLB went to a rawlings ball aka the modern juiced era






sampled_data <- sampled_data %>%
  mutate(Decade = floor(yearID / 10) * 10)

ggplot(sampled_data,
       aes(x = factor(Decade), y = HR)) +
  geom_boxplot(fill = "lightblue") +
  labs(
    title = "Home Run Distribution by Decade",
    x = "Decade",
    y = "Home Runs"
  ) +
  theme_minimal()





power_hitters <- sampled_data %>%
  group_by(yearID) %>%
  summarise(Percentage = mean(HR >= 30) * 100)

ggplot(power_hitters,
       aes(x = yearID, y = Percentage)) +
  geom_line(color = "darkred", linewidth = 1) +
  geom_point() +
  labs(
    title = "Percentage of 30+ Home Run Hitters",
    x = "Year",
    y = "Percentage of Player-Seasons"
  ) +
  theme_minimal()





sampled_data %>%
  group_by(Decade) %>%
  summarise(
    Sample_Size = n(),
    Mean = mean(HR),
    Median = median(HR),
    SD = sd(HR),
    Max = max(HR)
  )
