# install.packages("countrycode")

library(tidyverse)
library(janitor)
library(countrycode)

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

# Create a table with the descriptive stats
price_summary_table <- food_prices_sample %>%
  group_by(Category = category) %>%
  summarise(`Mean (USD)` = mean(usdprice), `SD (USD)` = sd(usdprice),
            `Min (USD)` = min(usdprice), `Max (USD)` = max(usdprice), Count = n())

# Create a bar chart of mean price by category
price_summary_table %>%
  filter(Category != "All categories") %>%
  ggplot(aes(x = reorder(Category, `Mean (USD)`), y = `Mean (USD)`)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar) +
  labs(
    title = "Mean Food Price per KG by Category",
    x = "Category",
    y = "Mean Price (USD per KG)"
  ) +
  theme_minimal()

# create a box plot of price distribution by category, to show spread and outliers
food_prices_sample %>%
  mutate(category = str_to_sentence(category)) %>%
  ggplot(aes(x = reorder(category, usdprice, FUN = median), y = usdprice)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6, outlier.alpha = 0.3) +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar) +
  labs(
    title = "Distribution of Food Prices per KG by Category",
    x = "Category",
    y = "Price (USD per KG)"
  ) +
  theme_minimal()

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

# t = -1.9474
# df = 34
# p = 0.05974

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

# from food_prices_sample create a sample of n = 30 where countryiso3 == "HTI"
haiti_cereal_sample <- food_prices_sample %>%
  filter(countryiso3 == "HTI", category == "cereals and tubers") %>%
  slice_sample(n = 30) %>%
  pull(usdprice)

# run t.test of haiti sample vs. pop. mean
haiti_test <- t.test(haiti_cereal_sample, mu = 0.931)
mean(haiti_cereal_sample)

#START OF PART 3

#What are the distinct values of the market column in food_prices_sample

food_prices_sample %>%
  distinct(market) %>%
  print(n = Inf)

#I want to make two new columns in Rstudio. These are the distinct values on the market column in food_prices_sample. I want to make a country column and continent column. Use the countryiso3 column if that helps.

food_prices_sample <- food_prices_sample %>%
  mutate(
    country = countrycode(countryiso3, origin = "iso3c", destination = "country.name"),
    continent = countrycode(countryiso3, origin = "iso3c", destination = "continent")
  )

#create a bar chart of country by count and continent by count in food_prices_sample

food_prices_sample %>%
  count(country) %>%
  ggplot(aes(x = country, y = n)) +
  geom_col() +
  labs(x = "Country", y = "Count", title = "Count by Country") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

food_prices_sample %>%
  count(continent) %>%
  ggplot(aes(x = continent, y = n)) +
  geom_col() +
  labs(x = "Continent", y = "Count", title = "Count by Continent") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


# MARCO - ARE PRICES RISING OVER 2026

# Add a month number and a "price index" (price as a proportion to January) for each market and commodity
price_index_data <- food_prices_sample %>%
  mutate(month_number = month(date)) %>%
  group_by(market_id, commodity) %>%
  filter(any(month_number == 1)) %>%
  mutate(price_index = price / price[month_number == 1][1]) %>%
  ungroup()

# H0: mean difference (September - January) = 0
# H1: mean difference != 0

# Create a new dataframe with one average price per market + commodity + month and pair January with September
jan_sep <- price_index_data %>%
  filter(month_number %in% c(1, 9)) %>%
  group_by(market_id, commodity, month_number) %>%
  summarise(usdprice = mean(usdprice), .groups = "drop") %>%
  pivot_wider(names_from = month_number, values_from = usdprice, names_prefix = "month_") %>%
  drop_na(month_1, month_9)

nrow(jan_sep)

# Add the September - January difference for each pair
jan_sep <- jan_sep %>%
  mutate(difference = month_9 - month_1)

# Create a histogram of the differences of the pairs
jan_sep %>%
  ggplot(aes(x = difference)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  scale_x_continuous(labels = scales::dollar) +
  labs(
    title = "Change in Price per KG, January to September 2026",
    x = "September Price - January Price (USD per KG)",
    y = "Number of Market-Commodity Pairs"
  ) +
  theme_minimal()

# Run a paired t-test January vs. September prices for the same market & commodity
jan_sep_t_test <- t.test(jan_sep$month_9, jan_sep$month_1, paired = TRUE)
jan_sep_t_test

# Create a scatterplot of the price index by month with a regression line
price_index_data %>%
  ggplot(aes(x = month_number, y = price_index)) +
  geom_jitter(width = 0.2, alpha = 0.2, color = "steelblue") +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  scale_x_continuous(breaks = 1:11, labels = month.abb[1:11]) +
  labs(title = "Price Index by Month (January = 1)", x = "Month", y = "Price Index") +
  theme_minimal()

# H0: slope = 0 (prices are not changing over time)
# H1: slope != 0
price_trend_model <- lm(price_index ~ month_number, data = price_index_data)
summary(price_trend_model)

# Finn - Are there any significant associations between the Continent and the top 20% of prices?

#Make a column in food_prices_sample called top20 that labels usdprice as being in the top 20 (yes) or not (no)

food_prices_sample <- food_prices_sample %>%
  mutate(top20 = if_else(usdprice >= quantile(usdprice, 0.8, na.rm = TRUE), "yes", "no"))

#H0  continent and the top 20% of prices are independent.
#H1  continent and the top 20% of prices are not independent.

#create samples where n = 50 for each continent from food_prices_sample
set.seed(20)
continent_sample <- food_prices_sample %>%
  group_by(continent) %>%
  slice_sample(n = 50, replace = TRUE) %>%
  ungroup()

#Make a contingency table between continent_sample continents and top20.

contop20 <- table(continent_sample$continent, continent_sample$top20)

contop20

chisq_contop20 <- chisq.test(contop20)

chisq_contop20$expected

chisq.test(contop20)

#create a scatter plot of usdprice by continent. make the continents different colors and place a line at the top 20% of prices

continent_sample %>%
  ggplot(aes(x = continent, y = usdprice, color = continent)) +
  geom_point() +
  geom_hline(yintercept = quantile(food_prices_sample$usdprice, 0.8, na.rm = TRUE), linetype = "dashed") +
  scale_color_manual(values = colorRampPalette(c("red", "blue"))(n_distinct(continent_sample$continent))) +
  labs(x = "Continent", y = "USD Price", color = "Continent", title = "Scatter Plot of USD Price by Continent") +
  theme_minimal()

#H0  categories and the top 20% of prices are independent.
#H1  categories and the top 20% of prices are not independent.

#Create a sample of n = 50 from each category in food_prices_sample.

set.seed(500)
category_sample <- food_prices_sample %>%
  group_by(category) %>%
  slice_sample(n = 50, replace = TRUE) %>%
  ungroup()

cattop20 <- table(category_sample$category, category_sample$top20)

cattop20

chisq_cattop20 <- chisq.test(cattop20)

chisq.test(cattop20)$expected

chisq.test(cattop20)

category_sample %>%
  ggplot(aes(x = category, y = usdprice, color = category)) +
  geom_point() +
  geom_hline(yintercept = quantile(food_prices_sample$usdprice, 0.8, na.rm = TRUE), linetype = "dashed") +
  scale_color_manual(values = colorRampPalette(c("red", "blue"))(n_distinct(category_sample$category))) +
  labs(x = "Category", y = "USD Price", color = "Category", title = "Scatter Plot of USD Price by Category") +
  theme_minimal()

# Finding the difference between Markets in Syria
syria_data <- food_prices_sample %>%
  filter(countryiso3 == "SYR")
syria_data <- syria_data |> 
  filter(date == "2026-01-15")
syria_data <- syria_data |> 
  filter(category == "vegetables and fruits")

syria_data <- syria_data %>%
  mutate(market_number = as.numeric(factor(market_id)))

syria_price_trend <- lm(usdprice ~ market_number, data = syria_data)
syria_data %>%
  ggplot(aes(x = market_number, y = usdprice)) +
  geom_jitter(width = 0.2, alpha = 0.2, color = "blue") +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Syria Market Prices", x = "Market", y = "Price") +
  theme_minimal()

al_hasakeh_prices <- syria_data %>%
  filter(market == "Al-Hasakeh") %>%
  pull(usdprice)
quamishli_prices <- syria_data %>%
  filter(market == "Quamishli") %>%
  pull(usdprice)
masyaf_prices <- syria_data %>%
  filter(market == "Masyaf") %>%
  pull(usdprice)

t.test(al_hasakeh_prices, quamishli_prices)
t.test(al_hasakeh_prices, masyaf_prices)
t.test(quamishli_prices, masyaf_prices)
syria_price_trend

