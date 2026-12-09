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

# Is there a difference in price between the Dili and Ermera?
#Tsihombe and Mahanoro were the most interesting but Mahanoro only has one corresponding value.


#Create a box plot of all the usdprice values where market = "Dili" in food_prices_sample. If possible include indicators for the mean usdprice of each distinct value from the category column from Dili.

food_prices_sample %>%
  filter(market == "Dili") %>%
  ggplot(aes(x = category, y = usdprice)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
  labs(x = "Category", y = "USD Price", title = "Boxplot of USD Price for Dili by Category") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

#Create a box plot of all the usdprice values where market = "Ermera" in food_prices_sample. If possible include indicators for the mean usdprice of each distinct value from the category column from Ermera.

food_prices_sample %>%
  filter(market == "Ermera") %>%
  ggplot(aes(x = category, y = usdprice)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "blue") +
  labs(x = "Category", y = "USD Price", title = "Boxplot of USD Price for Ermera by Category") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


# one independent t-test will be run on two different categories of product due to having so few values the overall ecomemy will be lloked at instead of the categories. They each contain the same categories.
# outliers will be excluded in these samples, but are included in the set since they are interesting. 

#since the counts are quite low and to try and replicate randomness, n counts will be set somewhat lower than would be ideal.

#a = 0.05

#H0  μD = μE (mean prices are the same in Dili and Ermera.)
#H1 μD ≠ μE (mean prices are not the same in Dili and Ermera.)

#from food_prices_sample create a sample of n = 20 where market == "Dili"

set.seed(78)
dili_sample <- food_prices_sample %>%
  filter(market == "Dili") %>%
  slice_sample(n = 20, replace = TRUE)

#adjusted for Ermera

set.seed(30)
ermera_sample <- food_prices_sample %>%
  filter(market == "Ermera") %>%
  slice_sample(n = 25, replace = TRUE)

t.test(dili_sample$usdprice, ermera_sample$usdprice)

t = -1.9474
df = 34
p = 0.05974

#-1.9474 > -2.024 we cannot reject the null hypothesis.

#Difference in prices based on Continents
set.seed(922)
Afghanistan <- food_prices_sample %>%
  filter(category == "cereals and tubers" & countryiso3 == "AFG") %>%
  slice_sample(n = 30) %>%
  pull(usdprice)

Congo <- food_prices_sample %>%
  filter(category == "cereals and tubers" & countryiso3 == "COD") %>%
  slice_sample(n = 30) %>%
  pull(usdprice)

Haiti <- food_prices_sample %>%
  filter(category == "cereals and tubers" & countryiso3 == "HTI") %>%
  slice_sample(n = 30) %>%
  pull(usdprice)

t.test(Afghanistan, Congo)
t.test(Afghanistan, Haiti)
t.test(Congo, Haiti)


