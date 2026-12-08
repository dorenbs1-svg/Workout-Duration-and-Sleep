
library(readr)
library(ggplot2)

data <- read_csv("data.csv")

dim(data)
names(data)
summary(data)


# Step 1: Rename variables

names(data)[10] <- "sleep_hours"
names(data)[12] <- "workout_duration"


# Step 2: Convert variables to numeric

data$sleep_hours <- as.numeric(data$sleep_hours)
data$workout_duration <- as.numeric(data$workout_duration)


# Step 3: Remove missing responses

data <- data[complete.cases(data$sleep_hours,
                            data$workout_duration), ]

nrow(data)


# Step 4: Examine the data

summary(data$sleep_hours)
summary(data$workout_duration)

hist(data$sleep_hours)
hist(data$workout_duration)

mean(data$sleep_hours)
sd(data$sleep_hours)

mean(data$workout_duration)
sd(data$workout_duration)


# Step 5: Create a scatterplot

plot1 <- ggplot(data, aes(x = workout_duration, y = sleep_hours)) +
  geom_point(size = 3, color = "steelblue") +
  labs(title = "Workout Duration and Hours of Sleep",
       x = "Workout Duration (Minutes)",
       y = "Hours of Sleep per Night") +
  theme_minimal()

print(plot1)


# Step 6: Calculate correlation

cor(data$workout_duration, data$sleep_hours)


# Step 7: Perform linear regression

regression <- lm(sleep_hours ~ workout_duration, data = data)

summary(regression)


# Step 8: Calculate statistical results

# P-value
summary(regression)$coefficients[2, 4]

# R-squared
summary(regression)$r.squared

# Regression coefficient
coef(regression)


# Step 9: Scatterplot with regression line

plot2 <- ggplot(data, aes(x = workout_duration, y = sleep_hours)) +
  geom_point(size = 3, color = "steelblue") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Relationship Between Workout Duration and Sleep",
       x = "Workout Duration (Minutes)",
       y = "Hours of Sleep per Night") +
  theme_minimal()

print(plot2)


# Step 10: Check regression assumptions

plot(regression, which = 1)
plot(regression, which = 2)


# Step 11: Save graph for final poster

ggsave("workout_sleep.png",
       plot = plot2,
       width = 8,
       height = 5,
       dpi = 300)
