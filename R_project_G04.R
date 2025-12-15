
# R project with the dataset of " Dow Jones Index"
# Authors: Group 04
# Students' name: Yun HAO, Alexandre MAZELLA



### First step: obtain dataset

data_url <- "https://archive.ics.uci.edu/static/public/312/dow+jones+index.zip"
# Download the dataset and create a temporary file to store the zip file.
temp_zip <- tempfile(fileext = ".zip") 
download.file(data_url, temp_zip, mode = "wb")
# Check the zip file and find the file of our dataset
zip_contents <- unzip(temp_zip, list = TRUE)
print(zip_contents)
# Name the dataset, check the first rows to make sure it is properly read.
DowJones <- read.csv(unz(temp_zip, "dow_jones_index.data"), 
                     stringsAsFactors = FALSE)
print(head(DowJones))


### Second step: check basic information of the data

cat("duplication row: ", sum(duplicated(DowJones)), "\n")
cat("the number of stocks contained: ", length(unique(DowJones$stock)), "\n")
cat("Number of observations: ", nrow(DowJones), "\n")
cat("the range of date: ", range(DowJones$date), "\n")
cat("the number of unique weeks: ", length(unique(DowJones$date)), "\n")
print("Now we know that the dataset contains data of 30 component stocks, 
      on a weekly basis, for the first 2 quarters of 2011.")

### Third step: simple analysis on the data

# We want to track the up and down of each stock in these 2 quarters.
library(dplyr)

stock_analysis <- DowJones %>%
  group_by(stock) %>%
  summarise(
    up_weeks = sum(percent_change_price > 0, na.rm = TRUE),
    total_weeks = n(),
    up_ratio = up_weeks / total_weeks * 100,
    avg_return = mean(percent_change_price, na.rm = TRUE)
  )
print(stock_analysis)

# Then we want to find out the relation of price and volume change of each stock.
volume_analysis <- DowJones %>%
  group_by(stock) %>%
  summarise(
    # The mean volume change when price rise:
    volume_change_up = mean(percent_change_volume_over_last_wk[percent_change_price > 0], na.rm = TRUE),
    # The mean volume change when price fall:
    volume_change_down = mean(percent_change_volume_over_last_wk[percent_change_price < 0], na.rm = TRUE),
    volume_price_relation = volume_change_up - volume_change_down,
    # If the volume_price_relation is positive, it means volume was bigger when price rise. 
    
    # Then we use the number of weeks that stock price rise to refer whether it
    #had a relation between the volume and price change.
    up_weeks = sum(percent_change_price > 0, na.rm = TRUE)
  ) %>%
  # Sort by "volume_price_relation" from highest to lowest
  arrange(desc(volume_price_relation))

print(volume_analysis)

### Last step: we draw a plot to see the relation more clearly.
library(ggplot2)

ggplot(stock_analysis, aes(x = reorder(stock, up_ratio), y = up_ratio)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  coord_flip() +
  labs(title = "percentage of weeks for price rise for each stock",
       x = "stock code", 
       y = "price rise weeks(%)") +
  theme_minimal()

ggplot(volume_analysis, aes(x = reorder(stock, volume_price_relation), 
                            y = volume_price_relation)) +
  geom_col(aes(fill = volume_price_relation > 0), alpha = 0.8) +
  scale_fill_manual(values = c("TRUE" = "green", "FALSE" = "red")) +
  coord_flip() +
  labs(title = "price & volume relation of stocks in DowJones",
       subtitle = "Positive value: Price and volume rise together; 
       Negative value: Price and volume diverge.",
       x = "stock code", 
       y = "volume_price_relation") +
  theme_minimal() +
  theme(legend.position = "none")

### Conclusion: We find that there is no clear relation between the price and 
### volume change for stocks in DowJones Index. It's a too simple and unreasonable
### to clair that when volume rise price will follow.