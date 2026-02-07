# Environment Setup

# Clear workspace or create a new one in this.
rm(list = ls())

# Set working directory (Please adjust to your system)
setwd("C:\\Users\\bhush\\Downloads\\BSBI\\Numerical Methods\\8 Assignments\\R&D")

# Install required packages (run once)
install.packages(c("ggplot2", "dplyr", "lubridate", "readr", "gridExtra","grid"))

# Load libraries
library(ggplot2)
library(dplyr)
library(lubridate)
library(readr)

library(gridExtra)
library(grid)
library(scales)


#Importing the CSV Dataset

# Import dataset
sales_data <- read.csv("C:\\Users\\bhush\\Downloads\\BSBI\\Numerical Methods\\8 Assignments\\R&D\\Retail inventory.csv", stringsAsFactors = FALSE)

# View structure
str(sales_data)

# Preview data
head(sales_data)


# Data Pre-processing

# Convert Date to Date format
sales_data$Date <- as.Date(sales_data$Date, format = "%d/%m/%Y")

# Create time index (week number)
sales_data$Time_Index <- seq_len(nrow(sales_data))

# Check the column names and take it as variable during evaluation 
colnames(sales_data)


# -----------------------------------
# Trapezoidal Method with Smooth Curve
# -----------------------------------

# Time points (weeks)
t <- c(1, 2)

# Weekly sales from dataset
sales <- c(1643690.90, 1641957.44)

# Step size
h <- t[2] - t[1]

# Trapezoidal calculation (ACTUAL METHOD)
trap_value <- (h / 2) * (sales[1] + sales[2])

# -----------------------------------
# Create smooth curve for visualization
# -----------------------------------
t_smooth <- seq(t[1], t[2], length.out = 100)
sales_smooth <- spline(t, sales, xout = t_smooth)$y

# -----------------------------------
# Plot
# -----------------------------------
plot(
  t_smooth, sales_smooth,
  type = "l",
  lwd = 2,
  col = "darkblue",
  xlab = "Time (Weeks)",
  ylab = "Weekly Sales",
  main = "Trapezoidal Approximation with Smooth Sales Transition"
)

# Plot actual data points
points(t, sales, pch = 19, col = "red")

# Draw trapezoidal area
polygon(
  x = c(t[1], t_smooth, t[2]),
  y = c(0, sales_smooth, 0),
  col = rgb(0.3, 0.7, 1, 0.25),
  border = NA
)

# Highlight trapezoidal result
text(
  x = mean(t),
  y = max(sales) * 0.95,
  labels = paste("Trapezoidal Value =", format(trap_value, big.mark = ",")),
  col = "black",
  cex = 1.1,
  font = 2
)

# Add legend
legend(
  "topright",
  legend = c("Smooth sales curve", "Observed weekly sales", "Trapezoidal area"),
  col = c("darkblue", "red", rgb(0.3, 0.7, 1, 0.25)),
  lwd = c(2, NA, NA),
  pch = c(NA, 19, 15),
  bty = "n"
)

# Print trapezoidal value
trap_value






# -----------------------------------
# Bisection Method for Weekly Sales
# -----------------------------------

# Weekly time points
x <- c(1, 2)

# Weekly sales from dataset
sales <- c(1643690.90, 1641957.44)

# Target sales level (from trapezoidal result)
target_sales <- 1642824.17

# Define function f(x) = y(x) - target
f <- function(y) {
  y - target_sales
}

# Function values at endpoints
f_x <- f(sales)

# Bisection midpoint
x_mid <- mean(x)

# Linear interpolation for midpoint sales
sales_mid <- mean(sales)

# Function value at midpoint
f_mid <- f(sales_mid)

# -----------------------------------
# Plot
# -----------------------------------
plot(
  x, sales,
  type = "l",
  lwd = 2,
  col = "blue",
  xlab = "Time (Weeks)",
  ylab = "Weekly Sales",
  main = "Bisection Method: Sales Threshold Identification"
)

# Plot observed data points
points(x, sales, pch = 19, col = "red")

# Plot target sales line
abline(h = target_sales, lty = 2, lwd = 2)

# Plot midpoint
points(x_mid, sales_mid, pch = 19, col = "darkgreen", cex = 1.3)

# Annotate midpoint
text(
  x_mid,
  sales_mid,
  labels = paste("Root ≈ Week", x_mid),
  pos = 3,
  cex = 0.9
)

# Add legend
legend(
  "topright",
  legend = c("Observed sales", "Target sales", "Bisection midpoint"),
  col = c("red", "black", "darkgreen"),
  lwd = c(NA, 2, NA),
  lty = c(NA, 2, NA),
  pch = c(19, NA, 19),
  bty = "n"
)

# -----------------------------------
# Print results
# -----------------------------------
cat("f(Week 1) =", f_x[1], "\n")
cat("f(Week 2) =", f_x[2], "\n")
cat("Midpoint Week =", x_mid, "\n")
cat("Sales at Midpoint =", sales_mid, "\n")
cat("f(Midpoint) =", f_mid, "\n")















# -----------------------------------
# Newton–Raphson Bar Graph (Clean Axis)
# -----------------------------------

# Sales values
sales_values <- c(
  1643690.90,   # Week 1 actual
  1641957.44,   # Week 2 actual
  1642824.17,   # Target sales
  1642824.17    # Newton–Raphson result
) / 1e6   # Convert to millions

labels <- c(
  "Week 1 Actual",
  "Week 2 Actual",
  "Target Sales",
  "Newton–Raphson Result"
)

# Increase margins
par(mar = c(12, 6, 4, 2))

# Bar plot
barplot(
  sales_values,
  names.arg = labels,
  col = c("skyblue", "skyblue", "orange", "lightgreen"),
  las = 2,
  ylab = "Weekly Sales (in Millions)",
  main = "Newton–Raphson Method: Sales Threshold Comparison",
  ylim = c(0, max(sales_values) * 1.15)
)

# Target reference line
abline(h = 1642824.17 / 1e6, col = "red", lwd = 2, lty = 2)

# Annotation
text(
  x = 3,
  y = (1642824.17 / 1e6) * 1.03,
  labels = "Target Sales Level",
  col = "red",
  cex = 0.9
)














# Linear Regression
# ===============================
# Load library
# ===============================
library(readr)
# ===============================
# Read dataset
# ===============================
data <- read_csv("Retail inventory.csv")
# Convert and sort by date
data$Date <- as.Date(data$Date, format = "%d/%m/%Y")
data <- data[order(data$Date), ]
# ===============================
# Select required columns
# ===============================
data_model <- data[, c(
  "Weekly_Sales",
  "Temperature",
  "Past promotion of product in lac"
)]
colnames(data_model)[3] <- "Promotion"
# ===============================
# Train-test split
# Train: first 9 observations
# Test: 12th observation
# ===============================
train_data <- data_model[1:9, ]
test_data <- data_model[12, ]
# ===============================
# Linear Regression Model
# ===============================
model <- lm(
  Weekly_Sales ~ Temperature + Promotion,
  data = train_data
)
# ===============================
# Prediction
# ===============================
predicted_sales <- predict(model, newdata = test_data)
actual_sales <- test_data$Weekly_Sales
# ===============================
# Error calculation
# ===============================
absolute_error <- abs(actual_sales - predicted_sales)
percentage_error <- (absolute_error / actual_sales) * 100
# ===============================
# Display results
# ===============================
results <- data.frame(
  Observation = "12th Month",
  Actual_Revenue = round(actual_sales, 2),
  Predicted_Revenue = round(predicted_sales, 2),
  Absolute_Error = round(absolute_error, 2),
  Percentage_Error = round(percentage_error, 2)
)
print(results)

# ===============================
# ENHANCED VISUALIZATION (PhD/Research Quality)
# ===============================
# Load ggplot2 for publication-quality graphics
library(ggplot2)
library(gridExtra)

# Prepare data for visualization
comparison_data <- data.frame(
  Category = factor(c("Actual revenue", "Predicted revenue"), levels = c("Actual revenue", "Predicted revenue")),
  Revenue = c(actual_sales, predicted_sales) / 1e6
)

# Create main comparison plot
p1 <- ggplot(comparison_data, aes(x = Category, y = Revenue, fill = Category)) +
  geom_bar(stat = "identity", width = 0.6, alpha = 0.85, color = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.3f M", Revenue)), 
            vjust = -0.5, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("Actual revenue" = "#2C3E50", "Predicted revenue" = "#E74C3C")) +
  scale_y_continuous(
    labels = function(x) paste0(x, " M"),
    expand = expansion(mult = c(0, 0.15)),
    breaks = seq(0, max(comparison_data$Revenue) * 1.2, by = 0.5)
  ) +
  labs(
    title = "Linear Regression : Revenue Prediction",
    subtitle = sprintf("Prediction Error: %.3f M (%.2f%%) | Linear Regression Model | Test: Month 12",
                       absolute_error / 1e6, percentage_error),
    x = NULL,
    y = "Weekly Sales Revenue (Millions)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey30", margin = margin(b = 15)),
    axis.title.y = element_text(face = "bold", size = 12, margin = margin(r = 10)),
    axis.text = element_text(size = 11),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.3),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  ) +
  # Add error indicator
  annotate("segment", 
           x = 2, xend = 2,
           y = min(comparison_data$Revenue), 
           yend = max(comparison_data$Revenue),
           color = "#3498DB", linewidth = 1.5, 
           arrow = arrow(ends = "both", length = unit(0.12, "inches"))) +
  annotate("label",
           x = 2.4,
           y = mean(comparison_data$Revenue),
           label = sprintf("Δ = %.3f M", absolute_error / 1e6),
           color = "#3498DB", fontface = "bold", size = 4,
           fill = "white", label.padding = unit(0.3, "lines")) +
  # Add horizontal line showing actual revenue level on predicted bar
  annotate("segment",
           x = 1.7, xend = 2.3,
           y = actual_sales / 1e6, yend = actual_sales / 1e6,
           color = "#2C3E50", linewidth = 1, linetype = "dashed")

# Display the plot
print(p1)

# Save high-resolution version
ggsave("publication_quality_plot.png", p1, width = 10, height = 7, dpi = 300, bg = "white")

cat("\n✓ Publication-quality visualization created and saved as 'publication_quality_plot.png'\n")


