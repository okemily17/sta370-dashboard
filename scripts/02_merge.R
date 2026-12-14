# load in clean data 
net_earnings_euro <- read.csv("data/net_earnings_euro_clean.csv")
net_earnings_pps <- read.csv( "data/net_earnings_pps_clean.csv")
rent_percent <- read.csv("data/rent_percent_clean.csv")
employment_rates <- read.csv ("data/employment_rates_clean.csv")

# merge 
# check country and year key 
net_earnings_euro %>%
  count(country,year) %>%
  filter(n > 1)
net_earnings_pps %>%
  count(country,year) %>%
  filter(n > 1)
rent_percent %>%
  count(country,year) %>%
  filter(n > 1)
employment_rates %>%
  count(country,year) %>%
  filter(n > 1)

# anti joins find what will have na in rent_percent
employment_rates %>% 
  anti_join(rent_percent,by=c("country","year"))
# find what will have na in net_earnings
employment_rates %>%
  anti_join(net_earnings_euro,by=c("country","year"))

# check if anything will get dropped 
net_earnings_euro %>% 
  anti_join(employment_rates,by=c("country","year"))

rent_percent %>%
  anti_join(employment_rates,by=c("country","year"))


# left join with employment rates since it contains data for highest number of observations
eu_data <- employment_rates %>% 
  left_join(rent_percent, by = c("country","year")) %>%
  left_join(net_earnings_euro, by = c("country","year")) %>%
  left_join(net_earnings_pps, by = c("country","year"))

# run three checks, expect 280 rows 6 columns 
print(dim(eu_data))
print(names(eu_data))
print(summary(eu_data))
print(glimpse(eu_data))

write_csv(eu_data,"data/eu_data_clean.csv")
write_csv(eu_data, "app/data/eu_data_clean.csv")

