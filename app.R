library(shiny)
library(ggplot2)
library(dplyr)

# Load data
csv_path <- "water_potability.csv"
water_raw <- read.csv(csv_path)

# Data cleaning
water_clean <- distinct(water_raw)
invalid_ph <- which(water_clean$ph < 0 | water_clean$ph > 14)
water_clean$ph[invalid_ph] <- NA_real_
valid_label <- water_clean$Potability %in% c(0, 1)
water_clean <- water_clean[valid_label, , drop = FALSE]
measurement_columns <- setdiff(names(water_clean), "Potability")

for (column in measurement_columns) {
  values <- water_clean[[column]]
  if (anyNA(values) && any(!is.na(values))) {
    water_clean[[column]][is.na(values)] <- median(values, na.rm = TRUE)
  }
}

water_clean$Potability_group <- factor(
  water_clean$Potability, levels = c(0, 1),
  labels = c("Not potable", "Potable")
)

# Prepare correlation matrix and group summaries
cor_matrix <- cor(water_clean[measurement_columns], use = "pairwise.complete.obs")
cor_data <- as.data.frame(as.table(cor_matrix))
ph_summary <- water_clean %>%
  group_by(Potability_group) %>%
  summarise(Average_pH = mean(ph, na.rm = TRUE), .groups = "drop")

# Fit simple and multiple linear regression models
model <- lm(Solids ~ Conductivity, data = water_clean)
model2 <- lm(
  Solids ~ Conductivity + ph + Hardness + Chloramines +
    Sulfate + Organic_carbon + Trihalomethanes + Turbidity,
  data = water_clean
)
regression_data <- data.frame(
  Actual = model.response(model.frame(model2)),
  Fitted = unname(fitted(model2))
)

theme_set(theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()))

# User interface
ui <- fluidPage(
  titlePanel("Water Quality and Potability Analysis"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "plot_type", "Choose Plot:",
        choices = list(
          "Basic Visualizations" = c(
            "pH Histogram", "Solids Histogram", "Potability Bar Chart"
          ),
          "Exploratory Data Analysis" = c(
            "Correlation Heatmap", "pH by Potability",
            "Hardness by Potability", "pH vs Hardness",
            "Conductivity vs Solids", "Conductivity vs Solids by Potability",
            "Average pH by Potability"
          ),
          "Simple Linear Regression" = c(
            "Simple Linear Regression", "Residual Plot", "Q-Q Plot"
          ),
          "Multiple Linear Regression" = c(
            "Multiple Regression: Actual vs Fitted",
            "Multiple Regression: All Diagnostics",
            "Multiple Regression: Residuals vs Fitted",
            "Multiple Regression: Q-Q Plot",
            "Multiple Regression: Scale-Location",
            "Multiple Regression: Residuals vs Leverage"
          )
        )
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Summary", tableOutput("summary_table")),
        tabPanel("Plot", plotOutput("main_plot", height = "650px")),
        tabPanel("Data", tableOutput("data_preview")),
        selected = "Plot"
      )
    )
  )
)

# Server
server <- function(input, output) {
  output$summary_table <- renderTable({
    data.frame(
      Variable = measurement_columns,
      Mean = sapply(water_clean[measurement_columns], mean, na.rm = TRUE),
      Median = sapply(water_clean[measurement_columns], median, na.rm = TRUE),
      SD = sapply(water_clean[measurement_columns], sd, na.rm = TRUE),
      Min = sapply(water_clean[measurement_columns], min, na.rm = TRUE),
      Max = sapply(water_clean[measurement_columns], max, na.rm = TRUE),
      row.names = NULL
    )
  }, digits = 2)

  output$data_preview <- renderTable({
    head(water_clean, 10)
  })

  output$main_plot <- renderPlot({
    req(input$plot_type)

    if (input$plot_type == "pH Histogram") {
      ggplot(water_clean, aes(x = ph)) +
        geom_histogram(bins = 30, fill = "steelblue", color = "white") +
        labs(title = "Distribution of pH", x = "pH", y = "Frequency")

    } else if (input$plot_type == "Solids Histogram") {
      ggplot(water_clean, aes(x = Solids)) +
        geom_histogram(bins = 30, fill = "steelblue", color = "white") +
        labs(title = "Distribution of Solids", x = "Solids", y = "Frequency")

    } else if (input$plot_type == "Potability Bar Chart") {
      ggplot(water_clean, aes(x = Potability_group)) +
        geom_bar(fill = "steelblue") +
        geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.4) +
        scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
        labs(title = "Water Potability Distribution", x = "Potability", y = "Count")

    } else if (input$plot_type == "Correlation Heatmap") {
      ggplot(cor_data, aes(Var1, Var2, fill = Freq)) +
        geom_tile(color = "white") +
        geom_text(aes(label = sprintf("%.2f", Freq)), size = 3) +
        scale_fill_gradient2(low = "blue", mid = "white", high = "red",
                             midpoint = 0, limits = c(-1, 1), name = "Correlation") +
        coord_equal() +
        labs(title = "Water Quality Correlation Heatmap", x = NULL, y = NULL) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              panel.grid = element_blank())

    } else if (input$plot_type == "pH by Potability") {
      ggplot(water_clean, aes(x = Potability_group, y = ph, fill = Potability_group)) +
        geom_boxplot(show.legend = FALSE) +
        labs(title = "pH by Potability", x = "Potability", y = "pH")

    } else if (input$plot_type == "Hardness by Potability") {
      ggplot(water_clean, aes(x = Potability_group, y = Hardness, fill = Potability_group)) +
        geom_boxplot(show.legend = FALSE) +
        labs(title = "Hardness by Potability", x = "Potability", y = "Hardness")

    } else if (input$plot_type == "pH vs Hardness") {
      ggplot(water_clean, aes(x = ph, y = Hardness)) +
        geom_point(alpha = 0.5, color = "steelblue") +
        labs(title = "pH vs Hardness", x = "pH", y = "Hardness")

    } else if (input$plot_type == "Conductivity vs Solids") {
      ggplot(water_clean, aes(x = Conductivity, y = Solids)) +
        geom_point(alpha = 0.5, color = "steelblue") +
        labs(title = "Conductivity vs Solids", x = "Conductivity", y = "Solids")

    } else if (input$plot_type == "Conductivity vs Solids by Potability") {
      ggplot(water_clean, aes(x = Conductivity, y = Solids, color = Potability_group)) +
        geom_point(alpha = 0.35) +
        labs(title = "Conductivity and Solids by Potability Group",
             x = "Conductivity", y = "Solids", color = "Potability")

    } else if (input$plot_type == "Average pH by Potability") {
      ggplot(ph_summary, aes(x = Potability_group, y = Average_pH, group = 1)) +
        geom_line(color = "steelblue", linewidth = 1) +
        geom_point(color = "red", size = 3) +
        labs(title = "Average pH by Water Potability", x = "Potability", y = "Average pH")

    } else if (input$plot_type == "Simple Linear Regression") {
      ggplot(water_clean, aes(x = Conductivity, y = Solids)) +
        geom_point(alpha = 0.4, color = "steelblue") +
        geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "red") +
        labs(title = "Simple Linear Regression", subtitle = "Conductivity vs Solids",
             x = "Conductivity", y = "Solids")

    } else if (input$plot_type == "Residual Plot") {
      plot(fitted(model), residuals(model),
           main = "Residuals vs Fitted Values (Simple Regression)",
           xlab = "Fitted Values", ylab = "Residuals", pch = 19,
           col = adjustcolor("steelblue", alpha.f = 0.4), cex = 0.6)
      abline(h = 0, col = "red", lwd = 2)

    } else if (input$plot_type == "Q-Q Plot") {
      qqnorm(residuals(model), main = "Normal Q-Q Plot (Simple Regression)",
             pch = 19, cex = 0.6, col = adjustcolor("steelblue", alpha.f = 0.5))
      qqline(residuals(model), col = "red", lwd = 2)

    } else if (input$plot_type == "Multiple Regression: Actual vs Fitted") {
      ggplot(regression_data, aes(x = Actual, y = Fitted)) +
        geom_point(alpha = 0.4, color = "steelblue") +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        coord_equal() +
        labs(title = "Multiple Linear Regression", subtitle = "Actual vs fitted Solids",
             x = "Actual Solids", y = "Fitted Solids")

    } else if (input$plot_type == "Multiple Regression: All Diagnostics") {
      old_par <- par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
      on.exit(par(old_par))
      plot(model2, which = c(1, 2, 3, 5), ask = FALSE, id.n = 3,
           pch = 1, cex = 0.6, col = adjustcolor("steelblue4", alpha.f = 0.45))

    } else if (input$plot_type == "Multiple Regression: Residuals vs Fitted") {
      plot(model2, which = 1, ask = FALSE, pch = 1, cex = 0.7,
           col = adjustcolor("steelblue4", alpha.f = 0.45))

    } else if (input$plot_type == "Multiple Regression: Q-Q Plot") {
      plot(model2, which = 2, ask = FALSE, pch = 1, cex = 0.7,
           col = adjustcolor("steelblue4", alpha.f = 0.45))

    } else if (input$plot_type == "Multiple Regression: Scale-Location") {
      plot(model2, which = 3, ask = FALSE, pch = 1, cex = 0.7,
           col = adjustcolor("steelblue4", alpha.f = 0.45))

    } else if (input$plot_type == "Multiple Regression: Residuals vs Leverage") {
      plot(model2, which = 5, ask = FALSE, pch = 1, cex = 0.7,
           col = adjustcolor("steelblue4", alpha.f = 0.45))
    }
  })
}

shinyApp(ui = ui, server = server)
