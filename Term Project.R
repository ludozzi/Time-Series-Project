### Data Analytics in Economics and Finance - Term Project
# Loading packages

library(skimr)
library(dplyr)
library(readr)
library(ggplot2)

# Importing the data and quick overview

df <- read_csv("/Users/ludozzi/DA Econ and Finance/air traffic.csv")
df
summary(df)
str(df)

# Creating and plotting the time series for the variable we are interested in
df$Dom_Pax <- df$Dom_Pax/1000
df$YearMonth <- as.Date(paste(df$Year, df$Month, "01", sep = "-"))
df$YearMonth
ggplot(df, aes(x=YearMonth, y=Dom_Pax)) +
  geom_line()+
  labs(title = "Domestic Passengers US per Year", x = "Year [1]", y = "Domestic Passengers") +
  theme_minimal()
