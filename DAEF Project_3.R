# DAEF:PROJECT
install.packages("readr")
library(readr)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(fpp3)
library(dplyr)
library(slider)
library(forecast)
library(zoo)

# Reading the CSV File
getwd()
PassengerdataRAW <- read.csv("/Users/ludozzi/Bachelor Projects/DA Econ and Finance/Passengers.csv", sep = ";")
head(PassengerdataRAW)


# Creating Date Column
PassengerdataRAW$date <- make_date(PassengerdataRAW$Year, PassengerdataRAW$Month)
head(PassengerdataRAW)

# Creating TS Data and cleaning and selecting relevant Columns
PassengerdataCLEAN <- PassengerdataRAW|>
  as_tsibble(index = date)|>
  select(DOMESTIC, date)|>
  mutate(DOMESTIC = as.numeric(gsub(",", "", DOMESTIC)))

head(PassengerdataCLEAN)

# Plotting TS
ggplot(PassengerdataCLEAN, aes(x=date, y=DOMESTIC/1000000)) +
  geom_line()+
  scale_y_continuous()+
  #geom_smooth()+
  labs(title = "Domestic Air Passengers US", x = "Years", y = "Domestic Passengers (in Millions)") +
  theme_minimal()



# Trend MA
PassengerdataCLEANMA <- PassengerdataCLEAN |>
  mutate(
    MonthlyMA = slide_dbl(DOMESTIC, mean,
                        .before = 5, .after = 6, complete = TRUE),
    "2x12-MA" = slide_dbl(MonthlyMA, mean,
                          .before = 1, .after = 0, .complete = TRUE)
  )

head(PassengerdataCLEANMA)

ggplot(PassengerdataCLEANMA, aes(x=date, y= `2x12-MA`/1000000)) +
  geom_line()+
  scale_y_continuous()+
  labs(title = "Trend of the number of air passengers", x = "Years", y = "Domestic Passengers (in Millions)") +
  theme_minimal()

## Layering Trend over TS
PassengerdataCLEANMA |>
  autoplot(DOMESTIC/1000000) +
  autolayer(PassengerdataCLEANMA, vars(`2x12-MA`/1000000),
            color = "darkorange",
            size = 0.5) +
  labs(title = "Domestic Air Passenger with Trend Component",
       x = "Years",
       y = "Domestic Passengers (in Millions)")+
  theme_minimal()

# Detrending the TS
PassengerdataCLEANMA <- PassengerdataCLEANMA |>
  mutate(minustrend = DOMESTIC - `2x12-MA`)

# Plotting detrended data (Seasonal + Remainder)
ggplot(PassengerdataCLEANMA, aes(x=date, y= minustrend/1000000)) +
  geom_line()+
  labs(title = "Seasonal and Remainder Component", x = "Years", y = "Domestic Passengers (in millions)") +
  theme_minimal()

# Classical Decomposition
class(PassengerdataCLEAN$DOMESTIC)
PassengerdataCLEANMA_ts <- ts(PassengerdataCLEANMA$DOMESTIC, 
                              start = c(2002, 10), 
                              frequency = 12)  
PassengerdataCLEANMA_ts <- PassengerdataCLEANMA_ts/1000000
decomposed_data <- decompose(PassengerdataCLEANMA_ts, type = "additive")
class(decomposed_data)

plot(decomposed_data, 
     col = "black", 
     lwd = 1
     )

grid(col = "grey", lty = "dotted", lwd = 1)

################# Splitting Data until February 2020 ###########################

# Selecting relevant data and creating time series data
beforeCovid <- PassengerdataRAW|>
  filter(date < "2020-02-01")|>
  as_tsibble(index = date)|>
  select(DOMESTIC, date)|>
  mutate(DOMESTIC = as.numeric(gsub(",", "", DOMESTIC)))

head(beforeCovid)
tail(beforeCovid)

# Plotting TS
ggplot(beforeCovid, aes(x=date, y=DOMESTIC/1000000)) +
  geom_line()+
  scale_y_continuous()+
  labs(title = "Domestic Air Passengers US before Covid", 
       x = "Years", 
       y = "Domestic Passengers (in Millions)") +
  theme_minimal()

# --------------------------------------------------------------------------------------- #

                        ### Forecasting the individual components ###

## Adding NAs before the first and after the last observation in the time series;
# We do this in order not to loose values when decomposing with the classical method 
class(beforeCovid)
earliest_date <- min(beforeCovid$date) # Finding the dates when the time series starts and ends
latest_date <- max(beforeCovid$date)
earliest_date
latest_date

# Sequence of dates for the 6 months BEFORE earliest_date
start_pad_seq <- seq(
  from = earliest_date %m-% months(6),  # earliest_date minus 6 months
  to   = earliest_date %m-% months(1),  # earliest_date minus 1 month
  by   = "month"
)
# Create a data frame with NA DOMESTIC - BEFORE
start_pad_df <- data.frame(
  date     = start_pad_seq,
  DOMESTIC = NA
)

# Sequence of dates for the 6 months AFTER latest_date
end_pad_seq <- seq(
  from = latest_date %m+% months(1),   # 1 month after latest_date
  to   = latest_date %m+% months(6),   # 6 months after latest_date
  by   = "month"
)
# Create a data frame with NA DOMESTIC - AFTER
end_pad_df <- data.frame(
  date     = end_pad_seq,
  DOMESTIC = NA
)

# Merging the data frames
beforeCovid_NAs <- bind_rows(
  start_pad_df,
  beforeCovid,
  end_pad_df
)
beforeCovid_NAs

## Forecasting the random component using an ARMA model ##
# Classical Decomposition with the NAs
beforeCovid_decomp_NAs <- ts(beforeCovid_NAs$DOMESTIC/1000000, # Converting into a ts
                         start = c(2002, 10), 
                         frequency = 12)  
decomposed_data_NAs <- decompose(beforeCovid_decomp_NAs, type = "additive")
autoplot(decomposed_data_NAs)

# Imputing missing values in the time series
decomposed_data_NAs$random <- decomposed_data_NAs$random |>
  na.approx(decomposed_data_NAs$random)
sum(is.na(decomposed_data_NAs$random)) 

# Checking ACF and PACF to identify AR and MA orders
acf(decomposed_data_NAs$random, main="ACF of White Noise")
pacf(decomposed_data_NAs$random, main="PACF of White Noise")
# Fitting the ARMA model 
p <- 10
q <- 2
arma_model <- Arima(decomposed_data_NAs$random, order = c(p, 0, q))
summary(arma_model)
checkresiduals(arma_model)

# Forecast using the ARMA model
arma_forecast <- forecast(arma_model, h = 12)
print(arma_forecast)

# Plotting
autoplot(arma_forecast) +
  ggtitle("Random Component Forecasted, h = 12 (1 Year)") +
  ylab("Forecasted Value") +
  xlab("Time")
arma_forecast

## Forecasting the trend ##
# Classical decomposition of the original ts until February
beforeCovid_decomp <- ts(beforeCovid$DOMESTIC/1000000, # Converting into a ts
                             start = c(2002, 10), 
                             frequency = 12)  
decomposed_data <- decompose(beforeCovid_decomp, type = "additive")
autoplot(decomposed_data)

# Imputing missing values in the time series
decomposed_data$random <- decomposed_data$random |>
  na.approx(decomposed_data$random)
sum(is.na(decomposed_data$random))

# Naive Method for the trend
forecast_trend <- rwf(decomposed_data$trend, drift = TRUE, h = 12)
forecast_trend
autoplot(forecast_trend) +
  ggtitle("Seasonal Naive Forecast with Improved Visualization") +
  xlab("Year") +
  ylab("DOMESTIC") +
  theme_minimal() +  # Apply a clean theme
  scale_fill_brewer(palette = "Blues") 

## Forecasting the seasonality ##

## Based on the patterns of the seasonality, we approach the forecast using Fourier terms, 
## i.e. a fully deterministic function

# Defining the Fourier terms and fitting the model
K <- 4
fit <- tslm(decomposed_data$seasonal ~fourier(decomposed_data$seasonal, K = K))
forecast_fourier_terms <- fourier(decomposed_data$seasonal, K = K, h = 12)
seasonality_forecast <- forecast(fit, newdata = data.frame(fourier = forecast_fourier_terms))
plot(seasonality_forecast)
checkresiduals(fit)
seasonality_forecast
# Using a for loop to find the best value for K using the AIC score 
for (K in 1:6) {
  fit_k <- tslm(decomposed_data$seasonal ~ fourier(decomposed_data$seasonal, K = K))
  cat("K =", K, "AIC =", AIC(fit_k), "\n")
}

### Final forecast ###

# Adding the forecasted components 
forecast_random <- arma_forecast$mean
forecast_trend <- forecast_trend$mean
forecast_seasonality <- seasonality_forecast$mean

forecast_final <- forecast_random + forecast_trend + forecast_seasonality

## Plotting
autoplot(forecast_final) +
  labs(title = "Final Forecast (Trend + Seasonality + Random)",
       x = "Year",
       y = "Domestic Passengers (in Millions)") +
  theme_minimal()

## Converting PassengerdataCLEAN into a time series object 
# Identify the earliest date in the dataset
class(PassengerdataCLEAN)

PassengerdataCLEAN_ts <- ts(
  PassengerdataCLEAN$DOMESTIC,
  start = c(2002, 10),
  end = c(2024, 8),
  frequency = 12
)
PassengerdataCLEAN_ts

# We want from 2020-03 to 2021-02 (12 months).
actual_ts <- window(
  PassengerdataCLEAN_ts,
  start = c(2020, 2),
  end   = c(2021, 1)
)
actual_ts <- actual_ts/1000000
autoplot(actual_ts)

# Combine into a multi-column ts object
combined_ts <- cbind(
  Actual   = actual_ts,
  Forecast = forecast_final
)

## Plotting
p <- autoplot(combined_ts) +
  labs(
    title = "Forecasted v. Actual Passengers",
    y = "Passengers (Millions)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Suppose we want monthly ticks from 2020-02 to 2021-01
breaks_vec  <- seq(from = 2020 + 1/12,  # Feb 2020 = 2020.0833
                   to   = 2021 + 0/12, # Jan 2021 = 2021.0
                   by   = 1/12)
labels_vec <- c(
  "Feb 2020", "Mar 2020", "Apr 2020", "May 2020", "Jun 2020", 
  "Jul 2020", "Aug 2020", "Sep 2020", "Oct 2020", "Nov 2020",
  "Dec 2020", "Jan 2021"
)

p + scale_x_continuous(
  breaks = breaks_vec,
  labels = labels_vec
)

# Computing and plotting the difference 
difference_ts <- forecast_final - actual_ts
difference_ts
autoplot(difference_ts) +
  labs(
    title = "Difference of the Passengers",
    x = "Year",
    y = "Passengers (Millions)")
