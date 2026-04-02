lib_path <- file.path(getwd(), "r_lib")
dir.create(lib_path, showWarnings = FALSE)
.libPaths(c(normalizePath(lib_path, winslash = "/", mustWork = TRUE), .libPaths()))

required_packages <- c("openxlsx", "ggplot2")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop(
    sprintf(
      "Missing packages: %s. Install them into '%s' before running this script.",
      paste(missing_packages, collapse = ", "),
      lib_path
    )
  )
}

suppressPackageStartupMessages({
  library(openxlsx)
  library(ggplot2)
})

set.seed(42)

business_name <- "UrbanBrew Cafe"
forecast_horizon <- 6

hist_dates <- seq(as.Date("2024-01-01"), by = "month", length.out = 24)
month_index <- seq_along(hist_dates)

customer_count <- round(2400 + 85 * month_index + rnorm(24, 0, 70))
avg_ticket <- round(6.8 + 0.08 * month_index + rnorm(24, 0, 0.15), 2)
marketing_cost <- round(950 + 25 * month_index + rnorm(24, 0, 55), 0)
other_fixed_cost <- round(4300 + 18 * month_index + rnorm(24, 0, 45), 0)

revenue <- round(customer_count * avg_ticket, 0)
variable_cost <- round(revenue * (0.36 + rnorm(24, 0, 0.015)), 0)
total_cost <- variable_cost + marketing_cost + other_fixed_cost
profit <- revenue - total_cost

hist_data <- data.frame(
  date = hist_dates,
  month_label = format(hist_dates, "%Y-%m"),
  month_index = month_index,
  customer_count = customer_count,
  avg_ticket_eur = avg_ticket,
  marketing_cost_eur = marketing_cost,
  other_fixed_cost_eur = other_fixed_cost,
  revenue_eur = revenue,
  variable_cost_eur = variable_cost,
  total_cost_eur = total_cost,
  profit_eur = profit
)

revenue_model <- lm(revenue_eur ~ month_index, data = hist_data)
cost_model <- lm(total_cost_eur ~ month_index, data = hist_data)
profit_model <- lm(profit_eur ~ month_index, data = hist_data)

hist_data$revenue_fit <- round(predict(revenue_model, newdata = hist_data), 0)
hist_data$cost_fit <- round(predict(cost_model, newdata = hist_data), 0)
hist_data$profit_fit <- round(predict(profit_model, newdata = hist_data), 0)

mape <- function(actual, fitted) {
  mean(abs((actual - fitted) / actual)) * 100
}

model_metrics <- data.frame(
  indicator = c("Revenue", "Total cost", "Profit"),
  r_squared = c(summary(revenue_model)$r.squared, summary(cost_model)$r.squared, summary(profit_model)$r.squared),
  mape_pct = c(
    mape(hist_data$revenue_eur, hist_data$revenue_fit),
    mape(hist_data$total_cost_eur, hist_data$cost_fit),
    mape(hist_data$profit_eur, hist_data$profit_fit)
  )
)

future_dates <- seq(max(hist_dates) + 31, by = "month", length.out = forecast_horizon)
future_index <- (max(month_index) + 1):(max(month_index) + forecast_horizon)

forecast_base <- data.frame(
  date = future_dates,
  month_label = format(future_dates, "%Y-%m"),
  month_index = future_index,
  revenue_realistic = round(predict(revenue_model, newdata = data.frame(month_index = future_index)), 0),
  cost_realistic = round(predict(cost_model, newdata = data.frame(month_index = future_index)), 0)
)
forecast_base$profit_realistic <- forecast_base$revenue_realistic - forecast_base$cost_realistic

scenario_assumptions <- data.frame(
  scenario = c("Pessimistic", "Realistic", "Optimistic"),
  revenue_multiplier = c(0.93, 1.00, 1.08),
  cost_multiplier = c(1.05, 1.00, 0.97)
)

scenario_rows <- lapply(seq_len(nrow(scenario_assumptions)), function(i) {
  s <- scenario_assumptions[i, ]
  data.frame(
    scenario = s$scenario,
    date = forecast_base$date,
    month_label = forecast_base$month_label,
    revenue_eur = round(forecast_base$revenue_realistic * s$revenue_multiplier, 0),
    total_cost_eur = round(forecast_base$cost_realistic * s$cost_multiplier, 0)
  )
})

forecast_scenarios <- do.call(rbind, scenario_rows)
forecast_scenarios$profit_eur <- forecast_scenarios$revenue_eur - forecast_scenarios$total_cost_eur

coefficients_table <- rbind(
  data.frame(
    model = "Revenue ~ month_index",
    term = names(coef(revenue_model)),
    estimate = unname(coef(revenue_model))
  ),
  data.frame(
    model = "Total cost ~ month_index",
    term = names(coef(cost_model)),
    estimate = unname(coef(cost_model))
  ),
  data.frame(
    model = "Profit ~ month_index",
    term = names(coef(profit_model)),
    estimate = unname(coef(profit_model))
  )
)

summary_table <- data.frame(
  section = c(
    "Business",
    "Forecast method",
    "Historical period",
    "Forecast horizon",
    "Key conclusion",
    "Recommendation 1",
    "Recommendation 2",
    "Recommendation 3"
  ),
  value = c(
    "New coffee shop in a city business district",
    "Least squares method (linear regression by time trend)",
    paste(format(min(hist_dates), "%Y-%m"), "to", format(max(hist_dates), "%Y-%m")),
    paste(forecast_horizon, "months"),
    sprintf(
      "Realistic monthly profit increases from %s to %s EUR over the forecast horizon.",
      format(forecast_scenarios$profit_eur[forecast_scenarios$scenario == "Realistic"][1], big.mark = " "),
      format(tail(forecast_scenarios$profit_eur[forecast_scenarios$scenario == "Realistic"], 1), big.mark = " ")
    ),
    "Keep marketing spending stable and tie extra campaigns to high-margin products.",
    "Negotiate supplier contracts to keep variable cost share below 36 percent of revenue.",
    "Use the realistic scenario as the base budget and the pessimistic one as the liquidity stress test."
  )
)

plot_hist_vs_fit <- ggplot(hist_data, aes(x = date)) +
  geom_line(aes(y = revenue_eur, color = "Actual revenue"), linewidth = 1) +
  geom_line(aes(y = revenue_fit, color = "OLS fit"), linewidth = 1, linetype = "dashed") +
  scale_color_manual(values = c("Actual revenue" = "#0b6e4f", "OLS fit" = "#c75000")) +
  labs(
    title = "Revenue dynamics and OLS trend",
    x = "Month",
    y = "EUR",
    color = NULL
  ) +
  theme_minimal(base_size = 11)

plot_scenarios <- ggplot(forecast_scenarios, aes(x = date, y = profit_eur, color = scenario)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Pessimistic" = "#b22222", "Realistic" = "#1f77b4", "Optimistic" = "#228b22")) +
  labs(
    title = "Profit forecast by scenario",
    x = "Month",
    y = "EUR",
    color = NULL
  ) +
  theme_minimal(base_size = 11)

dir.create("output", showWarnings = FALSE)
chart1_path <- file.path("output", "revenue_trend.png")
chart2_path <- file.path("output", "profit_scenarios.png")
workbook_path <- file.path("output", "financial_model_theme2.xlsx")

ggsave(chart1_path, plot_hist_vs_fit, width = 9, height = 5, dpi = 160)
ggsave(chart2_path, plot_scenarios, width = 9, height = 5, dpi = 160)

wb <- createWorkbook()

addWorksheet(wb, "Summary")
addWorksheet(wb, "Historical_Data")
addWorksheet(wb, "OLS_Model")
addWorksheet(wb, "Forecast")
addWorksheet(wb, "Charts")

title_style <- createStyle(textDecoration = "bold", fontSize = 13, halign = "left")
header_style <- createStyle(textDecoration = "bold", fgFill = "#D9EAF7", border = "Bottom")
money_style <- createStyle(numFmt = "#,##0")
percent_style <- createStyle(numFmt = "0.00")
date_style <- createStyle(numFmt = "yyyy-mm")

writeData(wb, "Summary", summary_table, startRow = 2, headerStyle = header_style)
writeData(wb, "Summary", "Financial model for a new business", startRow = 1, startCol = 1)
addStyle(wb, "Summary", title_style, rows = 1, cols = 1, gridExpand = TRUE)
setColWidths(wb, "Summary", cols = 1:2, widths = c(22, 90))

writeData(wb, "Historical_Data", hist_data, headerStyle = header_style)
addStyle(wb, "Historical_Data", date_style, rows = 2:(nrow(hist_data) + 1), cols = 1, gridExpand = TRUE)
addStyle(wb, "Historical_Data", money_style, rows = 2:(nrow(hist_data) + 1), cols = c(5:11, 12:14), gridExpand = TRUE)
setColWidths(wb, "Historical_Data", cols = 1:ncol(hist_data), widths = "auto")
freezePane(wb, "Historical_Data", firstRow = TRUE)

writeData(wb, "OLS_Model", coefficients_table, startRow = 1, headerStyle = header_style)
writeData(wb, "OLS_Model", model_metrics, startRow = nrow(coefficients_table) + 4, headerStyle = header_style)
addStyle(wb, "OLS_Model", percent_style, rows = (nrow(coefficients_table) + 5):(nrow(coefficients_table) + 7), cols = 2:3, gridExpand = TRUE)
setColWidths(wb, "OLS_Model", cols = 1:3, widths = "auto")

writeData(wb, "Forecast", scenario_assumptions, startRow = 1, headerStyle = header_style)
writeData(wb, "Forecast", forecast_scenarios, startRow = 6, headerStyle = header_style)
addStyle(wb, "Forecast", date_style, rows = 7:(nrow(forecast_scenarios) + 6), cols = 2, gridExpand = TRUE)
addStyle(wb, "Forecast", money_style, rows = 7:(nrow(forecast_scenarios) + 6), cols = 4:6, gridExpand = TRUE)
setColWidths(wb, "Forecast", cols = 1:6, widths = "auto")
freezePane(wb, "Forecast", firstActiveRow = 7)

insertImage(wb, "Charts", chart1_path, startRow = 2, startCol = 2, width = 8.5, height = 4.8, units = "in")
insertImage(wb, "Charts", chart2_path, startRow = 28, startCol = 2, width = 8.5, height = 4.8, units = "in")

saveWorkbook(wb, workbook_path, overwrite = TRUE)

cat(sprintf("Workbook created: %s\n", normalizePath(workbook_path, winslash = "/")))
