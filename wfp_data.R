library(tidyverse)
library(janitor)

food_prices <- read_csv("wfp_food_prices_global_2026.csv")
food_prices <- clean_names(food_prices)

# Filter the data to keep only unit == "KG" (for compatibility)
food_prices <- food_prices %>%
  filter(unit == "KG")

# Convert date column from text type to a date type
food_prices <- food_prices %>%
  mutate(date = ymd(date))


#Search all the columns in food_prices for null values as a view

food_prices %>%
  filter(if_any(everything(), is.na))

#Search all the columns in food_prices for null values as a count

food_prices %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  print(width = Inf)

food_prices %>%
  distinct(currency)

#what are the values in currency that correspond to the nulls in usd_price from the food_prices

food_prices %>%
  filter(is.na(usdprice)) %>%
  distinct(currency)

#every null in usdprice is connected to the currency PRB. 

#is there any values for usdprice when currency = PRB  from the food_prices

food_prices %>%
  filter(currency == "PRB") %>%
  summarise(count_non_na_usdprice = sum(!is.na(usdprice)))

#we can either remove all the data associated with PRB or use a current exchange rate to replace the nulls. 

#are the nulls in the admin1, admin2, latitude, and longitude columns in the same rows?

food_prices %>%
  summarise(
    same_rows = sum(is.na(admin1) & is.na(admin2) & is.na(latitude) & is.na(longitude))
  )

#all same rows 

#remove those rows from the food_prices data set.

food_prices <- food_prices %>%
  filter(!(is.na(admin1) & is.na(admin2) & is.na(latitude) & is.na(longitude)))

food_prices %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  print(width = Inf)

# Remove the rows with null usdprice (PRB currency). PRB has no official exchange rate
food_prices <- food_prices %>%
  filter(!is.na(usdprice))

# More cleaning before sampling

# Remove "non-food" items that are sold by the KG 
food_prices <- food_prices %>%
  filter(category != "non-food")

# set seed
set.seed(100)

# Sample whole markets instead of rows, so each market keeps all its commodities and months

# Count the rows for each market and shuffle the markets into a random order
market_counts <- food_prices %>%
  count(market_id, name = "n_rows") %>%
  slice_sample(prop = 1)

# Keep adding markets until the running total reaches 15,000 rows
sampled_markets <- market_counts %>%
  mutate(rows_before = cumsum(n_rows) - n_rows) %>%
  filter(rows_before < 15000) %>%
  pull(market_id)

# Keep every row for the sampled markets
food_prices_sample <- food_prices %>%
  filter(market_id %in% sampled_markets)

# Check the size of the sample
nrow(food_prices_sample)
n_distinct(food_prices_sample$market_id)
n_distinct(food_prices_sample$countryiso3)


#Exploritory Data Analysis
mean(food_prices_sample$usdprice)
sd(food_prices_sample$usdprice)

food_prices_sample %>%
  filter(category == "cereals and tubers") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "cereals and tubers") %>%
  summarise(sd_usdprice = sd(usdprice))

food_prices_sample %>%
  filter(category == "vegetables and fruits") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "vegetables and fruits") %>%
  summarise(sd_usdprice = sd(usdprice))

food_prices_sample %>%
  filter(category == "meat, fish and eggs") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "meat, fish and eggs") %>%
  summarise(sd_usdprice = sd(usdprice))

food_prices_sample %>%
  filter(category == "pulses and nuts") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "pulses and nuts") %>%
  summarise(sd_usdprice = sd(usdprice))

food_prices_sample %>%
  filter(category == "miscellaneous food") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "miscellaneous food") %>%
  summarise(sd_usdprice = sd(usdprice))

food_prices_sample %>%
  filter(category == "oil and fats") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "oil and fats") %>%
  summarise(sd_usdprice = sd(usdprice))

food_prices_sample %>%
  filter(category == "milk and dairy") %>%
  summarise(mean_usdprice = mean(usdprice))
food_prices_sample %>%
  filter(category == "milk and dairy") %>%
  summarise(sd_usdprice = sd(usdprice))


