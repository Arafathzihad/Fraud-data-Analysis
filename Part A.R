

help()
?read.csv

data <- read.csv(file.choose(),header=T)

data

# Check for null values
null_values <- colSums(is.na(data))

# Print columns with null values
print(null_values[null_values > 0])


head(data,n=5)
tail(data,n=5)

null_values <- colSums(is.na(data))


print(null_values[null_values > 0])




colnames(data)


str(data)



summary(data)

###############
# Load necessary libraries
library(ggplot2)
library(forecast)

# Convert 'Date' column to Date type if it's not already
data$Date <- as.Date(data$Date)


# Partial Autocorrelation Plot
ggtsdisplay(data$Price, type = "partial")



# Histogram of Prices
ggplot(data, aes(x = Price)) +
  geom_histogram(binwidth = 10, fill = "skyblue", color = "black") +
  labs(x = "Price", y = "Frequency", title = "Histogram of Cocoa Prices")

# Density Plot of Prices
ggplot(data, aes(x = Price)) +
  geom_density(fill = "skyblue", color = "black") +
  labs(x = "Price", y = "Density", title = "Density Plot of Cocoa Prices")

# Boxplot of Prices by Year
data$Year <- lubridate::year(data$Date)
ggplot(data, aes(x = factor(Year), y = Price)) +
  geom_boxplot(fill = "skyblue", color = "black") +
  labs(x = "Year", y = "Price", title = "Boxplot of Cocoa Prices by Year")





#######







# Load necessary library
library(ggplot2)

# Assuming your dataframe is named 'data'
# Convert 'Date' column to Date type if it's not already
data$Date <- as.Date(data$Date)

# Create the plot
ggplot(data, aes(x = Date, y = Price)) +
  geom_line() +
  labs(x = "Date", y = "Price", title = "Monthly Cocoa Prices (1995 - 2024)")




##############
# Preliminary Assessment: Visualize the raw time series data
ggplot(data, aes(x = Date, y = Price)) +
  geom_line() +
  labs(x = "Date", y = "Price", title = "Monthly Cocoa Prices (1995 - 2024)")

# Model Estimation
# Simple Time Series Models
naive_model <- mean(data$Price)  # Naive model: mean of the training data

# Exponential Smoothing
exponential_model <- forecast::ses(data$Price, h = 6)

# ARIMA/SARIMA
arima_model <- forecast::auto.arima(data$Price, seasonal = TRUE)

# Forecasting and Evaluation
# Use data up to and including September 2023 as training set
training_data <- subset(data, Date <= as.Date('2023-09-30'))
# Forecast for the period October 2023 to March 2024
naive_forecast <- rep(naive_model, 6)
exponential_forecast <- forecast(exponential_model, h = 6)$mean
arima_forecast <- forecast(arima_model, h = 6)$mean

# Actual data for the period October 2023 to March 2024
actual_data <- subset(data, Date >= as.Date('2023-10-01') & Date <= as.Date('2024-03-01'))$Price

# Calculate Mean Squared Error for each forecast
mse_naive <- mean((naive_forecast - actual_data)^2)
mse_exponential <- mean((exponential_forecast - actual_data)^2)
mse_arima <- mean((arima_forecast - actual_data)^2)

# Choice of Optimum Model
# Select model with the lowest MSE
optimum_model <- which.min(c(mse_naive, mse_exponential, mse_arima))

# Print MSE for each model
cat("Mean Squared Error (MSE) for Naive Forecast:", mse_naive, "\n")
cat("Mean Squared Error (MSE) for Exponential Smoothing Forecast:", mse_exponential, "\n")
cat("Mean Squared Error (MSE) for ARIMA Forecast:", mse_arima, "\n")

# Print Optimum Model
cat("Optimum Model:", switch(optimum_model, "1" = "Naive", "2" = "Exponential Smoothing", "3" = "ARIMA"), "\n")

# Provide commentary on the adequacy of the chosen optimal model for forecasting purposes
# Add your commentary here based on the MSE values and other considerations











#############

# Exponential Smoothing - Diagnostic Checks
# Plot residuals against time
autoplot(residuals(exponential_model)) + labs(title = "Exponential Smoothing Residuals")

# Compute AIC/BIC for comparison
summary(exponential_model)

# ARIMA/SARIMA - Diagnostic Checks
# Plot residuals against time
autoplot(residuals(arima_model)) + labs(title = "ARIMA Residuals")

# ACF and PACF of residuals
ggtsdisplay(residuals(arima_model))

# Ljung-Box test for residual autocorrelation
Box.test(residuals(arima_model), lag = 10, type = "Ljung-Box")






#last ans
########################

# Split data into training and test sets
training_data <- subset(data, Date <= as.Date('2023-09-30'))
test_data <- subset(data, Date >= as.Date('2023-10-01'))

# Forecasting using Simple Time Series Model (Naive Approach)
naive_forecast <- rep(mean(training_data$Price), 6)

# Forecasting using Exponential Smoothing
exponential_model <- forecast::ses(training_data$Price, h = 6)
exponential_forecast <- forecast(exponential_model, h = 6)$mean

# Forecasting using ARIMA/SARIMA
arima_model <- forecast::auto.arima(training_data$Price, seasonal = TRUE)
arima_forecast <- forecast(arima_model, h = 6)$mean

# Actual data for the period October 2023 to March 2024
actual_data <- test_data$Price

# Calculate Mean Squared Error for each forecast
mse_naive <- mean((naive_forecast - actual_data)^2)
mse_exponential <- mean((exponential_forecast - actual_data)^2)
mse_arima <- mean((arima_forecast - actual_data)^2)

# Print MSE for each model
cat("Mean Squared Error (MSE) for Naive Forecast:", mse_naive, "\n")
cat("Mean Squared Error (MSE) for Exponential Smoothing Forecast:", mse_exponential, "\n")
cat("Mean Squared Error (MSE) for ARIMA Forecast:", mse_arima, "\n")

# Choose Optimum Model based on lowest MSE
optimum_model <- which.min(c(mse_naive, mse_exponential, mse_arima))
cat("Optimum Model:", switch(optimum_model, "1" = "Naive", "2" = "Exponential Smoothing", "3" = "ARIMA"), "\n")

# Commentary on Optimum Model
# Add your commentary here based on the MSE values and other considerations




# Fit ARIMA model to the entire dataset
final_arima_model <- forecast::auto.arima(data$Price, seasonal = TRUE)

# Forecast average prices for the 6 months from October 2023 to March 2024
forecast_result <- forecast(final_arima_model, h = 6)

# Print the forecasted values
forecast_result$mean




