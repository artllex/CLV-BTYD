# Load necessary libraries
library(dplyr)
library(ggplot2)
library(splines)  # For natural cubic splines
abc <- 0.6
# Data preparation
data <- data.frame(
  r = c(1.235089, 0.540854, 1.140364, 1.192273, 1.308453, 1.9001, 2.455726, 2.34488, 1.953891, 1.538795, 1.921093, 1.171012, 1.295928, 0.839147, 1.168962, 1.305767, 2.406849, 0.956847, 1.311967, 1.450138, 1.030354, 0.572548, 0.376542, 0.135292, 0.359251, 0.485165, 0.451615, 0.465146, 1.341792, 1.801559, 2.157558, 1.043752, 1.266466, 1.686723, 2.878631, 0.990746),
  Actual = c(50, 168, 123, 272, 481, 224, 333, 644, 372, 623, 1143, 634, 732, 1445, 582, 827, 1806, 927, 1393, 2430, 1738, 2354, 3285, 2073, 2585, 3638, 1540, 411, 910, 677, 926, 5624, 2923, 4064, 7739, 4245),
  Pct_error = c(30, 33, 11, 30, 26, 19, 11, 24, 19, 8, 24, 5, -1, 3, -8, -3, -3, -27, 1, -14, -137, -2, 64, 99, -32, -20, -20, -10, 6, -16, 0, 17, -3, 22, 42, -26)
)

# Normalize error percentages for weighting (lower absolute error gives higher weight)
data <- data %>%
  mutate(
    weight_error = (1 / (1 + abs(Pct_error)))^abc,  # Higher weight for lower errors, squared to increase impact
    weight_combined = weight_error * (Actual)^(1.4)       # Combine weight by error and sample size
  )

# Define the natural cubic spline model
spline_model <- lm(r ~ ns(seq_along(r), df = 13), data = data, weights = weight_combined)

# Predict smoothed values using the spline model
data$smoothed_r <- predict(spline_model, newdata = data.frame(r = data$r, seq_along_r = seq_along(data$r)))

# Plotting the original and smoothed values while keeping the original order
ggplot(data, aes(x = seq_along(r))) +
  geom_point(aes(y = r, size = weight_combined), color = "red", alpha = 0.5) +  # Original values
  geom_line(aes(y = r), color = "red", linetype = "dashed") +  # Original line
  geom_line(aes(y = smoothed_r), color = "blue", size = 1) +   # Smoothed line
  labs(title = "Porównanie oryginalnych i wygładzonych wartości r przy użyciu natural cubic spline", x = "Indeks", y = "r") +
  theme_minimal() +
  scale_size_continuous(name = "Waga")
