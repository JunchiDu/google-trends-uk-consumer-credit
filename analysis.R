library(tidyverse)
library(lubridate)
library(tseries)
library(forecast)

# STEP 1: Data Loading & Preparation ---------------------------------------
# Set the working directory to wherever iphone.csv, new iphone.csv,
# apple event.csv, and LPMB3PS.csv live (e.g. this repo's /data folder).
# setwd("path/to/data")

# 1.1 Load Google Trends data
read_trends <- function(file, topic_name) {
  read_csv(file, skip = 2, col_names = c("month", topic_name),
            col_types = cols(month = col_character(), .default = col_double())) %>%
    mutate(month = ym(month)) # converts "2016-01" -> Date (1st of month)
}

iphone <- read_trends("iphone.csv", "iphone")
new_iphone <- read_trends("new iphone.csv", "new_iphone")
apple_event <- read_trends("apple event.csv", "apple_event")

# 1.2 Load Bank of England credit data
credit_raw <- read_csv("LPMB3PS.csv",
                        col_types = cols(.default = col_character()))

net_credit <- credit_raw %>%
  rename(month = 1, net_credit = 2) %>%
  mutate(
    month = dmy(month),
    month = floor_date(month, "month"),
    net_credit = as.numeric(net_credit)
  ) %>%
  arrange(month)

# 1.3 Merge all series into one aligned dataframe
df <- iphone %>%
  left_join(new_iphone, by = "month") %>%
  left_join(apple_event, by = "month") %>%
  left_join(net_credit, by = "month") %>%
  arrange(month)

# STEP 2: Stationarity Testing & Transformation -----------------------------
run_adf <- function(series, name) {
  clean <- na.omit(series) # remove missing values
  result <- adf.test(clean, k = 12) # lag = 12: monthly data
  cat(sprintf("%-22s | ADF stat: %7.3f | p-value: %.4f | %s\n",
              name,
              result$statistic,
              result$p.value,
              ifelse(result$p.value < 0.05, "STATIONARY", "NON-STATIONARY")))
}

cat("-- ADF Tests: Raw levels --\n")
run_adf(df$iphone, "iphone")
run_adf(df$new_iphone, "new_iphone")
run_adf(df$apple_event, "apple_event")
run_adf(df$net_credit, "net_credit")

# First-difference all series: converts levels to month-to-month changes
df <- df %>%
  mutate(
    d_iphone = c(NA, diff(iphone)),
    d_new_iphone = c(NA, diff(new_iphone)),
    d_apple_event = c(NA, diff(apple_event)),
    d_net_credit = c(NA, diff(net_credit))
  )

cat("\n-- ADF Tests: First differences --\n")
run_adf(df$d_iphone, "d_iphone")
run_adf(df$d_new_iphone, "d_new_iphone")
run_adf(df$d_apple_event, "d_apple_event")
run_adf(df$d_net_credit, "d_net_credit")

# STEP 3: Prepare ARIMAX dataset ---------------------------------------------
arimax_df <- df %>%
  select(month, d_net_credit, d_iphone, d_new_iphone, d_apple_event) %>%
  drop_na() %>%
  mutate(
    lag1_d_iphone = lag(d_iphone, 1),
    lag1_d_new_iphone = lag(d_new_iphone, 1),
    lag1_d_apple_event = lag(d_apple_event, 1)
  )

arimax_same <- arimax_df %>%
  select(month, d_net_credit, d_iphone, d_new_iphone, d_apple_event) %>%
  drop_na()
arimax_lag1 <- arimax_df %>%
  select(month, d_net_credit, starts_with("lag1")) %>%
  drop_na()

y_same <- ts(arimax_same$d_net_credit, frequency = 12)
y_lag1 <- ts(arimax_lag1$d_net_credit, frequency = 12)

# STEP 4: Fit all ARIMA / ARIMAX models --------------------------------------
fit_arimax <- function(y, xreg = NULL) {
  auto.arima(y, xreg = xreg, seasonal = FALSE, stepwise = FALSE, approximation = FALSE)
}

model_specs <- list(
  list(name = "ARIMA baseline", y = y_same, xreg = NULL),
  list(name = "ARIMAX iphone", y = y_same, xreg = as.matrix(arimax_same["d_iphone"])),
  list(name = "ARIMAX new_iphone", y = y_same, xreg = as.matrix(arimax_same["d_new_iphone"])),
  list(name = "ARIMAX apple_event", y = y_same, xreg = as.matrix(arimax_same["d_apple_event"])),
  list(name = "ARIMAX all", y = y_same, xreg = as.matrix(arimax_same[c("d_iphone", "d_new_iphone", "d_apple_event")])),
  list(name = "ARIMAX iphone lag1", y = y_lag1, xreg = as.matrix(arimax_lag1["lag1_d_iphone"])),
  list(name = "ARIMAX new_iphone lag1", y = y_lag1, xreg = as.matrix(arimax_lag1["lag1_d_new_iphone"])),
  list(name = "ARIMAX apple_event lag1", y = y_lag1, xreg = as.matrix(arimax_lag1["lag1_d_apple_event"])),
  list(name = "ARIMAX all lag1", y = y_lag1, xreg = as.matrix(arimax_lag1[c("lag1_d_iphone", "lag1_d_new_iphone", "lag1_d_apple_event")]))
)

models <- lapply(model_specs, function(s) {
  cat("\n===", s$name, "===\n")
  m <- fit_arimax(s$y, s$xreg)
  print(summary(m))
  m
})
names(models) <- sapply(model_specs, `[[`, "name")

# STEP 5: Model comparison ----------------------------------------------------
compare_models <- tibble(
  Model = names(models),
  AIC = sapply(models, AIC),
  BIC = sapply(models, BIC)
)
print(compare_models)

# STEP 6: Residual diagnostics -------------------------------------------------
for (nm in c("ARIMA baseline", "ARIMAX all", "ARIMAX all lag1")) {
  cat("\n=== Residual diagnostics:", nm, "===\n")
  checkresiduals(models[[nm]])
}

# STEP 7: Train/test forecast evaluation ---------------------------------------
n <- nrow(arimax_same)
train_size <- floor(0.8 * n)
train_data <- arimax_same[1:train_size, ]
test_data <- arimax_same[(train_size + 1):n, ]

y_train <- ts(train_data$d_net_credit, frequency = 12,
              start = c(year(min(train_data$month)), month(min(train_data$month))))
y_test <- ts(test_data$d_net_credit, frequency = 12,
             start = c(year(min(test_data$month)), month(min(test_data$month))))

x_train <- as.matrix(train_data[c("d_iphone", "d_new_iphone", "d_apple_event")])
x_test <- as.matrix(test_data[c("d_iphone", "d_new_iphone", "d_apple_event")])

fit_arima_train <- fit_arimax(y_train)
fit_arimax_train <- fit_arimax(y_train, x_train)

fc_arima <- forecast(fit_arima_train, h = length(y_test))
fc_arimax <- forecast(fit_arimax_train, xreg = x_test, h = length(y_test))

cat("\n=== Forecast accuracy: baseline ARIMA ===\n"); print(accuracy(fc_arima, y_test))
cat("\n=== Forecast accuracy: ARIMAX all same-month ===\n"); print(accuracy(fc_arimax, y_test))

# STEP 8: Plot forecast comparison ----------------------------------------------
autoplot(fc_arima) + autolayer(y_test, series = "Actual") +
  ggtitle("Baseline ARIMA Forecast vs Actual") +
  xlab("Time") + ylab("Differenced consumer credit")

autoplot(fc_arimax) + autolayer(y_test, series = "Actual") +
  ggtitle("ARIMAX Forecast vs Actual") +
  xlab("Time") + ylab("Differenced consumer credit")
