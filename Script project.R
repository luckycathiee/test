#Loading database
data_url <- "https://archive.ics.uci.edu/static/public/312/dow+jones+index.zip"
temp_zip <- tempfile(fileext = ".zip") 
download.file(data_url, temp_zip, mode = "wb")
zip_contents <- unzip(temp_zip, list = TRUE)
print(zip_contents)
DowJones <- read.csv(unz(temp_zip, "dow_jones_index.data"), 
                     stringsAsFactors = FALSE)

#Exploring the database

names(DowJones)

cat("duplication row: ", sum(duplicated(DowJones)), "\n")
cat("the number of stocks contained: ", length(unique(DowJones$stock)), "\n")
cat("Number of observations: ", nrow(DowJones), "\n")
cat("the range of date: ", range(DowJones$date), "\n")
cat("the number of unique weeks: ", length(unique(DowJones$date)), "\n")

summary(DowJones)
head(DowJones)
tail(DowJones)

#Data cleaning

DowJones$open <- gsub("[\\$]|\\s","",DowJones$open)
DowJones$open<-as.numeric(DowJones$open)
DowJones$high <- gsub("[\\$]|\\s","",DowJones$high)
DowJones$high<-as.numeric(DowJones$high)
DowJones$low <- gsub("[\\$]|\\s","",DowJones$low)
DowJones$low<-as.numeric(DowJones$low)
DowJones$close <- gsub("[\\$]|\\s","",DowJones$close)
DowJones$close<-as.numeric(DowJones$close)
DowJones$next_weeks_open <- gsub("[\\$]|\\s","",DowJones$next_weeks_open)
DowJones$next_weeks_open<-as.numeric(DowJones$next_weeks_open)
DowJones$next_weeks_close <- gsub("[\\$]|\\s","",DowJones$next_weeks_close)
DowJones$next_weeks_close<-as.numeric(DowJones$next_weeks_close)

#Data viz

library(ggplot2)
library(tidyverse)

plot(density(DowJones$percent_change_price))
hist(DowJones$percent_change_price,freq = FALSE,ylim=c(0,0.19))
lines(density(DowJones$percent_change_price))

ggplot(DowJones,aes(x=stock,y=open)) +
  geom_boxplot() +
  theme(
    axis.text.x = element_text(
      angle=45,
      hjust=1,
      vjust=1,
      size=8,
    )
  )

ggplot(DowJones, aes(x = fct_reorder(stock, open, .fun = median), y = open)) +
  geom_boxplot() +
  labs(x = "Stock (ordered by median at opening)") + 
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 8
    )
  )

ggplot(DowJones, aes(x = stock, y = percent_change_price)) +
  geom_boxplot() +
  labs(x = "stock") + 
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 8
    )
  )

#New variables

stock_analysis <- DowJones %>%
  group_by(stock) %>%
  summarise(
    up_weeks = sum(percent_change_price > 0, na.rm = TRUE),
    total_weeks = n(),
    up_ratio = up_weeks / total_weeks * 100,
    avg_return = mean(percent_change_price, na.rm = TRUE)
  )
print(stock_analysis)

ggplot(stock_analysis, aes(x = reorder(stock, up_ratio), y = up_ratio)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  coord_flip() +
  labs(title = "percentage of weeks for price rise for each stock",
       x = "stock code", 
       y = "price rise weeks(%)") +
  theme_minimal()

volume_analysis <- DowJones %>%
  group_by(stock) %>%
  summarise(
    volume_change_up = mean(percent_change_volume_over_last_wk[percent_change_price > 0],
                            na.rm = TRUE),
    volume_change_down = mean(percent_change_volume_over_last_wk[percent_change_price < 0],
                              na.rm = TRUE),
    volume_price_relation = volume_change_up - volume_change_down,
    up_weeks = sum(percent_change_price > 0,
                   na.rm = TRUE)
  ) %>%
  arrange(desc(volume_price_relation))
print(volume_analysis)

ggplot(volume_analysis, aes(x = reorder(stock, volume_price_relation), 
                            y = volume_price_relation)) +
  geom_col(aes(fill = volume_price_relation > 0), alpha = 0.8) +
  scale_fill_manual(values = c("TRUE" = "green", "FALSE" = "red")) +
  coord_flip() +
  labs(title = "Price & volume relation of stocks in DowJones",
       subtitle = "Positive value: Price and volume rise together; 
       Negative value: Price and volume diverge.",
       x = "stock code", 
       y = "volume_price_relation") +
  theme_minimal() +
  theme(legend.position = "none")

#Arima
library(dplyr)
DowJones <- mutate(DowJones, date = as.Date(date, format = "%m/%d/%Y"))
library(ggplot2)
ggplot(DowJones, aes(x = date, y=open,colour = stock))+
  geom_line()+
  labs()+
  theme_light()

DowJones_averageprice <- group_by(DowJones, date)
DowJones_averageprice <- summarise(
  DowJones_averageprice,
  Average_open = mean(open, na.rm = TRUE),
)
ggplot(DowJones_averageprice, aes(x = date, y = Average_open)) +
  geom_line()+
  theme_light()

library(forecast)
Time_series_Analysis <- ts(
  DowJones_averageprice$Average_open)
Arima_model <- auto.arima(Time_series_Analysis)                                     
summary(Arima_model)
Forecast_result <- forecast(Arima_model, h = 5)
plot(Forecast_result)