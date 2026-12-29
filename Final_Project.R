# Check that both required packages are installed
if (!requireNamespace("ggplot2", quietly = TRUE) ||
    !requireNamespace("dplyr", quietly = TRUE)) {
  stop('Run install.packages(c("ggplot2", "dplyr")) in the RStudio Console, then source the script again.')
}

library(ggplot2)
library(dplyr)

# (I) Basic Data Analysis
# 1. IMPORT CSV Data
csv_path <- "water_potability.csv"
water_raw <- read.csv(csv_path)
output_folder <- dirname(csv_path)

cat("\n--- Original data ---\n")
print(dim(water_raw))
print(names(water_raw))
print(head(water_raw))
str(water_raw)
colSums(is.na(water_raw))
summary(water_raw)

# 2. Data Cleaning
cat("\n--- Data Cleaning ---\n")

# Create a copy of the original data (not to change the original one)
water_clean <- water_raw

# Check duplicate rows
sum(duplicated(water_clean))

# Remove duplicates if they are confirmed to be redundant
water_clean <- unique(water_clean)

# Check invalid pH values
sum(water_clean$ph < 0 | water_clean$ph > 14)

# Check invalid Potability values
sum(!water_clean$Potability %in% c(0, 1))

# Check missing values before cleaning
colSums(is.na(water_clean))

# Replace missing values with median
water_clean$ph[is.na(water_clean$ph)] <-
  median(water_clean$ph, na.rm = TRUE)

water_clean$Sulfate[is.na(water_clean$Sulfate)] <-
  median(water_clean$Sulfate, na.rm = TRUE)

water_clean$Trihalomethanes[
  is.na(water_clean$Trihalomethanes)
] <- median(water_clean$Trihalomethanes, na.rm = TRUE)

# Check missing values after cleaning
colSums(is.na(water_clean))

# Save cleaned dataset
write.csv(
  water_clean,
  file.path(output_folder, "water_clean.csv"),
  row.names = FALSE
)


cat("\n--- Summary Statistics ---\n")

# Summary of cleaned dataset
summary(water_clean)

# Select numeric water-quality variables
numeric_data <- water_clean[
  , sapply(water_clean, is.numeric)
]

# Exclude binary target from continuous statistics
numeric_data <- numeric_data[
  , names(numeric_data) != "Potability"
]

# Calculate statistics
stats <- data.frame(
  Variable = names(numeric_data),
  Mean = sapply(numeric_data, mean),
  Median = sapply(numeric_data, median),
  SD = sapply(numeric_data, sd),
  Min = sapply(numeric_data, min),
  Max = sapply(numeric_data, max)
)

print(stats)

# Mode function
get_mode <- function(x) {
  freq <- table(x)
  if (max(freq) == 1) return(NA)
  names(freq)[which.max(freq)]
}

# Mode of water potability
get_mode(water_clean$Potability)

# Save statistics
write.csv(
  stats,
  file.path(output_folder, "summary_statistics.csv"),
  row.names = FALSE
)

# Summary statistics grouped by Potability
potability_stats <- water_clean %>%
  group_by(Potability) %>%
  summarise(
    Count = n(),
    across(
      where(is.numeric),
      list(
        Mean = ~mean(.x, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE)
      )
    ),
    .groups = "drop"
  )
print(potability_stats)

write.csv(
  potability_stats,
  file.path(output_folder, "potability_statistics.csv"),
  row.names = FALSE
)

# 3. Basic Visualizations
cat("\n--- Basic Visualizations ---\n")

# Histogram of pH
p1 <- ggplot(water_clean, aes(x = ph)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of pH",
    x = "pH",
    y = "Frequency"
  ) +
  theme_minimal()

print(p1)

ggsave(
  file.path(output_folder, "histogram_ph.png"),
  plot = p1,
  width = 8,
  height = 5
)


# Bar chart of water potability
p2 <- ggplot(
  water_clean,
  aes(x = factor(Potability))
) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Water Potability Distribution",
    x = "Potability (0 = Not Potable, 1 = Potable)",
    y = "Count"
  ) +
  theme_minimal()

print(p2)

ggsave(
  file.path(output_folder, "bar_potability.png"),
  plot = p2,
  width = 8,
  height = 5
)

# Histogram of Solids
p_solids <- ggplot(water_clean, aes(x = Solids)) +
  geom_histogram(bins = 20, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Solids",
    x = "Solids",
    y = "Number of samples"
  ) +
  theme_minimal()

print(p_solids)

ggsave(
  file.path(output_folder, "histogram_solids.png"),
  plot = p_solids,
  width = 8,
  height = 5
)

#===========================================================
# (II) Exploratory Data Analysis (EDA)
cat("\n--- Exploratory Data Analysis ---\n")

# Dataset structure
str(water_clean)

# First 6 observations
head(water_clean)

# Descriptive statistics
summary(water_clean)

# Potability counts
table(water_clean$Potability)

# Potability percentages
prop.table(table(water_clean$Potability)) * 100

# Correlation between numeric variables
correlation_matrix <- cor(numeric_data)

print(round(correlation_matrix, 2))

# Save correlation matrix
write.csv(
  correlation_matrix,
  file.path(output_folder, "correlation_matrix.csv")
)

cor_data <- as.data.frame(as.table(correlation_matrix))
p_heatmap <- ggplot(cor_data, aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0
  ) +
  labs(
    title = "Water Quality Correlation Heatmap",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_heatmap)

ggsave(
  file.path(output_folder, "correlation_heatmap.png"),
  p_heatmap, width = 10, height = 8
)

#Boxplot - pH by Potability
p3 <- ggplot(
  water_clean,
  aes(x = factor(Potability), y = ph)
) +
  geom_boxplot(fill = "lightblue") +
  labs(
    title = "pH Levels by Water Potability",
    x = "Potability (0 = Not Potable, 1 = Potable)",
    y = "pH"
  ) +
  theme_minimal()

print(p3)

ggsave(
  file.path(output_folder, "boxplot_ph.png"),
  plot = p3,
  width = 8,
  height = 5
)

p_hardness <- ggplot(
  water_clean,
  aes(x = factor(Potability), y = Hardness,
      fill = factor(Potability))
) +
  geom_boxplot() +
  labs(
    title = "Hardness by Water Potability",
    x = "Potability",
    y = "Hardness"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p_hardness)

ggsave(
  file.path(output_folder, "boxplot_hardness.png"),
  p_hardness, width = 8, height = 5
)

#Scatter Plot
p4 <- ggplot(
  water_clean,
  aes(x = ph, y = Hardness)
) +
  geom_point(alpha = 0.5, color = "steelblue") +
  labs(
    title = "ph vs Hardness",
    x = "ph",
    y = "Hardness"
  ) +
  theme_minimal()

print(p4)

ggsave(
  file.path(output_folder, "scatter_ph vs Hardness.png"),
  plot = p4,
  width = 8,
  height = 5
)

#Scatter Plot
p4 <- ggplot(
  water_clean,
  aes(x = Conductivity, y = Solids)
) +
  geom_point(alpha = 0.5, color = "steelblue") +
  labs(
    title = "Conductivity vs Solids",
    x = "Conductivity",
    y = "Solids"
  ) +
  theme_minimal()

print(p4)

ggsave(
  file.path(output_folder, "scatter_conductivity_solids.png"),
  plot = p4,
  width = 8,
  height = 5
)

#===========================================================
# (III) Simple Linear Regression
cat("\n--- Simple Linear Regression ---\n")

# Build linear regression model
model <- lm(Solids ~ Conductivity, data = water_clean)

# Display model summary
summary(model)

# Regression coefficients
coef(model)

# Evaluate the model
model_summary <- summary(model)

# Display R-squared
cat("R-squared:", model_summary$r.squared, "\n")

# Display Adjusted R-squared
cat("Adjusted R-squared:", model_summary$adj.r.squared, "\n")

# Display p-value
cat("P-value:", pf(
  model_summary$fstatistic[1],
  model_summary$fstatistic[2],
  model_summary$fstatistic[3],
  lower.tail = FALSE
), "\n")

# Display model summary
print(model_summary)

# Check residuals
residuals_model <- residuals(model)

# Residual plot
plot(
  fitted(model),
  residuals_model,
  main = "Residuals vs Fitted Values",
  xlab = "Fitted Values",
  ylab = "Residuals",
  pch = 19,
  col = "green"
)

# Add horizontal reference line
abline(h = 0, col = "red", lwd = 2)

# Normal Q-Q plot
qqnorm(residuals_model, main = "Normal Q-Q Plot")
qqline(residuals_model, col = "red")

# Visualize regression line
p5 <- ggplot(
  water_clean,
  aes(x = Conductivity, y = Solids)
) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Simple Linear Regression",
    subtitle = "Conductivity vs Solids",
    x = "Conductivity",
    y = "Solids"
  ) +
  theme_minimal()

print(p5)

# Save regression plot
ggsave(
  file.path(output_folder, "regression_plot.png"),
  plot = p5,
  width = 8,
  height = 5
)

# Save regression results
capture.output(
  summary(model),
  file = file.path(output_folder, "regression_results.txt")
)

# ----- Multiple Linear Regression -----
model2 <- lm(
  Solids ~ Conductivity + ph + Hardness + Chloramines +
    Sulfate + Organic_carbon + Trihalomethanes + Turbidity,
  data = water_clean
)

model_summary2 <- summary(model2)
print(model_summary2)

# Model evaluation
f_stat <- model_summary2$fstatistic
overall_p <- pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
rmse <- sqrt(mean(residuals(model2)^2))

# Use the same observations for both models so the comparison is fair.
model_data <- model.frame(model2)
simple_comparison <- lm(Solids ~ Conductivity, data = model_data)
simple_summary <- summary(simple_comparison)

comparison <- data.frame(
  Model = c("Simple", "Multiple"),
  R_squared = c(simple_summary$r.squared, model_summary2$r.squared),
  Adjusted_R_squared = c(
    simple_summary$adj.r.squared,
    model_summary2$adj.r.squared
  ),
  In_sample_RMSE = c(
    sqrt(mean(residuals(simple_comparison)^2)),
    rmse
  )
)

# Test whether the seven additional predictors improve model fit as a group.
model_test <- anova(simple_comparison, model2)

print(comparison, row.names = FALSE)
cat("\nMultiple regression overall p-value:", format.pval(overall_p), "\n")
print(model_test)

#Four Diagnostic Plots
draw_model2_diagnostics <- function() {
  old_par <- par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
  on.exit(par(old_par))
  
  # 1: Residuals vs Fitted    2: Q-Q Residuals
  # 3: Scale-Location       5: Residuals vs Leverage
  plot(
    model2,
    which = c(1, 2, 3, 5),
    ask = FALSE,
    id.n = 3,
    pch = 1,
    cex = 0.6,
    col = adjustcolor("steelblue4", alpha.f = 0.45)
  )
}

# Save the four-panel figure at report quality.
png(
  file.path(output_folder, "multiple_regression_diagnostics.png"),
  width = 11, height = 8, units = "in", res = 300
)
draw_model2_diagnostics()
invisible(dev.off())

# Display the figure in the RStudio Plots pane.
if (interactive()) {
  draw_model2_diagnostics()
}

# ----- Actual vs Fitted Values -----
regression_data2 <- data.frame(
  Actual = model.response(model_data),
  Fitted = unname(model2$fitted.values)
)

p6 <- ggplot(regression_data2, aes(x = Actual, y = Fitted)) +
  geom_point(alpha = 0.4, color = "steelblue") +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed"
  ) +
  coord_equal() +
  labs(
    title = "Multiple Linear Regression",
    subtitle = "Actual vs fitted Solids on the model-fitting data",
    x = "Actual Solids",
    y = "Fitted Solids"
  ) +
  theme_minimal()

print(p6)

ggsave(
  file.path(output_folder, "multiple_regression_plot.png"),
  plot = p6,
  width = 8,
  height = 6,
  dpi = 300
)

# ----- Save Regression Results -----
capture.output(
  {
    print(model_summary2)
    
    cat("\n95% confidence intervals for coefficients\n")
    print(confint(model2))
    
    cat("\nModel comparison on the same observations\n")
    print(comparison, row.names = FALSE)
    
    cat("\nNested F-test for the seven added predictors\n")
    print(model_test)
  },
  file = file.path(output_folder, "multiple_regression_results.txt")
)

#===========================================================
# (IV) Data Manipulation with dplyr
cat("\n--- Data Manipulation with dplyr ---\n")


# 1. Filter: Select potable water
potable_water <- water_clean %>%
  filter(Potability == 1)

# Filter: Select not potable water
not_potable_water <- water_clean %>%
  filter(Potability == 0)

# Display potable water data
head(potable_water)

# 2. Select: Choose specific columns
selected_data <- water_clean %>%
  select(ph, Hardness, Solids, Conductivity, Potability)

# Display selected columns
head(selected_data)


# 3. Mutate: Create a new column
water_mutated <- water_clean %>%
  mutate(
    Solids_per_1000 = Solids / 1000
  )

# Display new column
head(water_mutated)

# 4. Summarize: Calculate average values
water_summary <- water_clean %>%
  summarize(
    Average_pH = mean(ph, na.rm = TRUE),
    Average_Solids = mean(Solids, na.rm = TRUE),
    Average_Conductivity = mean(Conductivity, na.rm = TRUE)
  )

# Display summary
print(water_summary)


# 5. Arrange: Sort data by Solids
sorted_data <- water_clean %>%
  arrange(desc(Solids))

# Display highest Solids values
head(sorted_data)

# 6. Chaining: Combine multiple dplyr functions
chained_data <- water_clean %>%
  filter(Potability == 1) %>%
  select(ph, Hardness, Solids, Conductivity) %>%
  mutate(Solids_per_1000 = Solids / 1000) %>%
  arrange(desc(Solids))

# Display final manipulated data
head(chained_data)

# Save manipulated data
write.csv(
  chained_data,
  file.path(output_folder, "manipulated_water_data.csv"),
  row.names = FALSE
)

# Save summary report
capture.output(
  {
    cat("--- dplyr Manipulation Summary ---\n\n")
    
    cat("Number of potable water records:\n")
    print(nrow(potable_water))
    
    cat("\nSelected columns:\n")
    print(names(selected_data))
    
    cat("\nAverage water quality values:\n")
    print(water_summary)
    
    cat("\nTop 6 records with highest Solids:\n")
    print(head(sorted_data))
    
    cat("\nFirst 6 records after chained operations:\n")
    print(head(chained_data))
  },
  file = file.path(output_folder, "dplyr_summary_report.txt")
)

#=================================================================
# (V) Basic Data Visualization with ggplot2
cat("\n--- Basic Data Visualization ---\n")

# 1. Bar Chart: Water Potability
p6 <- ggplot(
  water_clean,
  aes(x = factor(Potability))
) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Water Potability Distribution",
    x = "Potability (0 = Not Potable, 1 = Potable)",
    y = "Number of Records"
  ) +
  theme_minimal()

print(p6)


# 2. Line Graph: Average pH by Potability
pH_summary <- water_clean %>%
  group_by(Potability) %>%
  summarize(
    Average_pH = mean(ph, na.rm = TRUE)
  )

p7 <- ggplot(
  pH_summary,
  aes(x = factor(Potability), y = Average_pH, group = 1)
) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(size = 3, color = "red") +
  labs(
    title = "Average pH by Water Potability",
    x = "Potability",
    y = "Average pH"
  ) +
  theme_minimal()

print(p7)


# 3. Scatter Plot: Conductivity vs Solids
p8 <- ggplot(
  water_clean,
  aes(x = Conductivity, y = Solids)
) +
  geom_point(color = "steelblue", alpha = 0.5) +
  labs(
    title = "Conductivity vs Solids",
    x = "Conductivity",
    y = "Solids"
  ) +
  theme_minimal()

print(p8)


# Save all visualizations
ggsave(
  file.path(output_folder, "bar_chart.png"),
  plot = p6,
  width = 8,
  height = 5
)

ggsave(
  file.path(output_folder, "line_graph.png"),
  plot = p7,
  width = 8,
  height = 5
)

ggsave(
  file.path(output_folder, "scatter_plot.png"),
  plot = p8,
  width = 8,
  height = 5
)


# 4. Customize plots using a common theme
p6 <- p6 + theme(
  plot.title = element_text(face = "bold", size = 14),
  axis.title = element_text(size = 11)
)

p7 <- p7 + theme(
  plot.title = element_text(face = "bold", size = 14),
  axis.title = element_text(size = 11)
)

p8 <- p8 + theme(
  plot.title = element_text(face = "bold", size = 14),
  axis.title = element_text(size = 11)
)


# 5. Combine visualizations into one PDF report
pdf(
  file.path(output_folder, "water_visualization_report.pdf"),
  width = 8,
  height = 6
)

print(p6)
print(p7)
print(p8)
print(p5)

dev.off()


cat("\n--- Project Completed Successfully ---\n")
cat("All results and visualizations saved in:", output_folder, "\n")

