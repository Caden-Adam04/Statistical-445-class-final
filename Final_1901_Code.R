library(dplyr)
library(leaps)
data.batting = read.csv("Batting.csv")
set.seed(123)

sampled_data <- data.batting %>%
  filter(AB>=300) %>%
  mutate(
    Era = case_when(
      yearID <= 1900 ~ "1871-1900",
      yearID <= 1920 ~ "1901-1920",
      yearID <= 1941 ~ "1921-1941",
      yearID <= 1976 ~ "1942-1976",
      yearID <= 2015 ~ "1977-2015"
    )
  ) %>%
  mutate(HRRate = HR/AB*100) %>%
  group_by(Era) %>%
  slice_sample(n=2000) %>%
  ungroup()

sampled1901 = sampled_data %>%
  filter(Era=="1901-1920") %>% 
  select(-c(CS,IBB,SF,GIDP,SO))

attach(sampled1901)

simpleStats = data.frame(AverageHR = mean(HR),
Median = median(HR),
StandardDeviation = sd(HR),
Minimum = min(HR),
Maximum = max(HR), #Babe Ruth 1920
AverageAB = mean(AB),
AverageHRRate = mean(HRRate))

simpleStats

model = lm(HR ~ yearID)
summary(model)
confint(model)

residuals = model$residuals
MSE = summary(model)$sigma^2
semistdz.residuals = residuals / sqrt(MSE)
outliers = (which(abs(semistdz.residuals) > 4))
outs <- sampled1901[outliers,]

library(ggplot2)

ggplot(sampled1901, aes(x = HR)) +
  geom_histogram(
    bins = 50,
    fill = "#3977A8",
    color = "white",
    linewidth = 0.4
  ) +
  coord_cartesian(xlim = c(0, 20)) +
  labs(
    title = "Distribution of Home Runs (1901-1920)",
    x = "Home Runs",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


ggplot(sampled1901, aes(y = HR)) +
  geom_boxplot(
    fill = "#3977A8",
    color = "#1D3B55",
    width = 0.35,
    outlier.color = "red",
    outlier.alpha = 0.5
  ) +
  labs(
    title = "Distribution of Home Runs (1901-1920)",
    y = "Home Runs"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    axis.title.x = element_blank(),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid.minor = element_blank()
  )


ggplot(sampled1901, aes(x = yearID, y = HRRate)) +
  geom_point(
    color = "#3977A8",
    alpha = 0.35,
    size = 1.5
  ) +
  geom_point(
    data = outs,
    color = "red",
    alpha = 0.75,
    size = 1.5
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = "red",
    linewidth = 1,
    se = TRUE
  ) +
  labs(
    title = "Home Run Rate Over Time",
    x = "Year",
    y = "Home Runs per 100 At-Bats"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


