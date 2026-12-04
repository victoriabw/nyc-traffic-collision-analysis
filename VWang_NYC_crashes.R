## Data Visualization Spring 2025
##
## Name: Victoria Wang
## Date: Jun 12, 2025

library(dplyr)
library(ggplot2)
library(lubridate)
library(readr)
library(stringr)
library(tidyverse)
library(patchwork)

crashes <- read_csv(file.choose())

# Note: Be sure to run code top to bottom because for different sections, I kept the same name for plots.
# So if a 2019 plot is changed but all the others are not, then when patchworked together, the plots may not
# appear how they were designed to.

# Key takeaways from the data
# 1. There is a shape/trend to number of crashes depending on the time of day. 
        # Eg. highest at 8 am when people go to work, 4 pm when people go off work. Dips at 3 am ish.
# 2. Starting in 2020, there was a decrease in annual number of crashes.
# 3. However, at around that time or 2021 ish, there was a rise in fatalities.


# My final plot is at the very bottom.


### For first two patchwork graphs (crashes by time of day, scaled/unscaled) of 6 plots
crashes_cleaned <- crashes %>%
  rename(time = "CRASH TIME", # rename columns so they don't have whitespace
         date = "CRASH DATE") %>%
  mutate(hours = as.numeric(str_extract(time, "^\\d{1,2}")), # pull out the hour from the time
         minutes = as.numeric(str_extract(time, "(?<=:)\\d{2}")), # pull out the minute from the time
         decimal.hrs = hours+minutes/60, # manipulate time into decimal form
         bins.hrs = cut(decimal.hrs, breaks = seq(0, 24, by = 1), right = FALSE), # create 24-h bins, 1 bin per hour
         bin_start = as.numeric(str_extract(as.character(bins.hrs), "(?<=\\[)[0-9.]+")), # select the first number from the bins 
         date = mdy(date), # manipulate dates
         year = year(date)) 

# create datasets from 2019 to 2024. 
# count average crashes per day by finding total number of crashes per bin hour and diving by number of days in a year

crashes_19 <- crashes_cleaned %>%
  filter(year==2019) 
crash_counts_19 <- crashes_19 %>%
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n),
         avg_per_day = n / 365)
crashes_20 <- crashes_cleaned %>%
  filter(year==2020) 
crash_counts_20 <- crashes_20 %>%
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n),
         avg_per_day = n / 365)
crashes_21 <- crashes_cleaned %>%
  filter(year==2021) 
crash_counts_21 <- crashes_21 %>%
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n),
         avg_per_day = n / 365)
crashes_22 <- crashes_cleaned %>%
  filter(year==2022) 
crash_counts_22 <- crashes_22 %>%
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n),
         avg_per_day = n / 365)
crashes_23 <- crashes_cleaned %>%
  filter(year==2023) 
crash_counts_23 <- crashes_23 %>%
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n),
         avg_per_day = n / 365)
crashes_24 <- crashes_cleaned %>%
  filter(year==2024) 
crash_counts_24 <- crashes_24 %>%
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n),
         avg_per_day = n / 365)


#### Plots by YEAR (2018-2024) #### 
# Y-axis is SCALED. We can see that from 2020-21, there
# was a decrease in the number of crashes
# I checked 2018 just to see. And it looks like around/after the years of the pandemic,
# there was an association with decreased crash rates 

crashes19 <- ggplot(crash_counts_19, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2019)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  scale_y_continuous(limits = c(0, 45)) +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes20 <- ggplot(crash_counts_20, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2020)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  scale_y_continuous(limits = c(0, 45)) +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes21 <- ggplot(crash_counts_21, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2021)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  scale_y_continuous(limits = c(0, 45)) +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes22 <- ggplot(crash_counts_22, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2022)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  scale_y_continuous(limits = c(0, 45)) +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes23 <- ggplot(crash_counts_23, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2023)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  scale_y_continuous(limits = c(0, 45)) +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes24 <- ggplot(crash_counts_24, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2024)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  scale_y_continuous(limits = c(0, 45)) +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 

  
# Plotted together with patchwork to demonstrate yearly trends
(crashes19 + crashes20 + crashes21) / (crashes22 + crashes23 + crashes24) +
  plot_annotation(
    title = "Crashes by Time of Day, SCALED",
    theme = theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5)))
  
  
  

#### Plots by YEAR (2019-2024) #### 
# Same plots as above, except Y-axes are NOT SCALED.
# I wanted to assess the general shape of the graphs, based on slope not count
# (removed scale_y_continuous)

crashes18 <- ggplot(crash_counts_19, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "Crashes by Time of Day (2019)",
       x = "Time of Day (0.5-hour bins)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes19 <- ggplot(crash_counts_19, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2019)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes20 <- ggplot(crash_counts_20, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2020)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes21 <- ggplot(crash_counts_21, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2021)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes22 <- ggplot(crash_counts_22, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2022)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes23 <- ggplot(crash_counts_23, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2023)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 
crashes24 <- ggplot(crash_counts_24, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black") +
  labs(title = "(2024)",
       x = "Time of Day (24-hour time)",
       y = "Number of Crashes") +
  theme_minimal() +
  theme(axis.title.x = element_text(size=8.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.y = element_text(size=8.5),
        plot.title = element_text(hjust=0.5)) 

# Plotted together to demonstrate the yearly trend through GENERAL SHAPE
(crashes19 + crashes20 + crashes21) / (crashes22 + crashes23 + crashes24) +
  plot_annotation(
    title = "Crashes by Time of Day, UNSCALED",
    theme = theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5)))



#### 2024 Average Crashes Per Day, by Hour. ####
# Experimenting with different x-axis breaks

#1: 2-hour increments
crashes24 <- ggplot(crash_counts_24, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black", size=0.7) +
  labs(title = "Average Number of Crashes Per Day (2024)",
       x = "Time of Day",
       y = "Number of Crashes") +
  scale_x_continuous(breaks = c(0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22),     # positions of ticks
                     labels = c("Midnight", "2 AM", "4 AM", "6 AM ", "8 AM", "10 AM", 
                                "Noon", "2 PM", "4 PM", "6 PM", "8 PM", "10 PM")) +
  theme_minimal() +
  theme(axis.title.x = element_text(color="black", size=13),
        axis.text.x = element_text(color="black", size=10),
        axis.title.y = element_text(color="black", size=13),
        axis.text.y = element_text(color="black"),
        plot.title = element_text(hjust=0.5, size=15),
        panel.grid.minor = element_blank())
crashes24

# 2: 3-hour increments
crashes24 <- ggplot(crash_counts_24, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black", size=0.7) +
  labs(title = "Average Number of Crashes Per Day (2024)",
       x = "Time of Day",
       y = "Number of Crashes") +
  scale_x_continuous(breaks = c(0, 3, 6, 9, 12, 15, 18, 21, 23),     # positions of ticks
                     labels = c("12 AM", "3 AM", "6 AM", "9 AM", 
                                "Noon", "3 PM", "6 PM", "9 PM", "11:59 PM")) +
  theme_minimal() +
  theme(axis.title.x = element_text(color="black", size=13),
        axis.text.x = element_text(color="black", size=10),
        axis.title.y = element_text(color="black", size=13),
        axis.text.y = element_text(color="black"),
        plot.title = element_text(hjust=0.5, size=15),
        panel.grid.minor = element_blank()) 
crashes24

#3: 4-hour increments
crashes24 <- ggplot(crash_counts_24, aes(x = bin_start, y = avg_per_day)) +
  geom_line(color="black", size=0.7) +
  labs(title = "Average Number of Crashes Per Day (2024)",
       x = "Time of Day",
       y = "Number of Crashes") +
  scale_x_continuous(breaks = c(0, 4, 8, 12, 16, 20, 23),     # positions of ticks
                     labels = c("12 AM", "4 AM", "8 AM", "Noon", "4 PM", "8 PM", "11 PM")) +
  theme_minimal() +
  theme(axis.title.x = element_text(color="black", size=13),
        axis.text.x = element_text(color="black", size=10),
        axis.title.y = element_text(color="black", size=13),
        axis.text.y = element_text(color="black"),
        plot.title = element_text(hjust=0.5, size=15),
        panel.grid.minor = element_blank()) 
crashes24



##### Examine total annual fatalities by year (2013-2024) ####
# Not looking at temporal aspect in a 24-hour day cycle for this
# Using a bar plot

fatalities_by_year <- crashes %>%
  rename(date = "CRASH DATE",
         fatalities = "NUMBER OF PERSONS KILLED") %>% # renaming columns
  mutate(date = mdy(date),
         year = as.numeric(as.character(year(date)))) %>%
  filter(year >= 2013 & year <= 2024) %>% 
  group_by(year) %>%
  summarize(
    total_fatalities = sum(fatalities, na.rm = TRUE)) %>% # calculate total number of fatalities 
  ungroup()

bar_fatalities <- ggplot(fatalities_by_year, aes(x = factor(year), y = total_fatalities)) +
  geom_bar(stat = "identity", fill = "blue4") +
  labs(title = "NYC Total Crash Fatalities by Year (2013-2024)",
       x = "Year",
       y = "Total Fatalities") +
  theme_minimal() +
  theme(axis.text.x = element_text(size=12, color="black"),
        axis.text.y = element_text(size=12, color="black"),
        axis.title.x = element_text(size=13, color="black"),
        axis.title.y = element_text(size=12, color="black"),
        plot.title = element_text(size=16, hjust=0.5))
bar_fatalities

#### Fatalities and Crashes by Year #### 
# My final project runner-up 

# I discovered that although the crash rate has decreased, fatality rate increased in 2022. 
# That was an interesting and important story

# fatalities_by_year dataset is in the section above

crashes_by_year <- crashes %>%
  rename(date = "CRASH DATE") %>%
  mutate(date = mdy(date),
         year = year(date)) %>%
  filter(year>=2013 & year<=2024) %>%
  group_by(year) %>%
  summarise(total_crashes = n()) %>% # calculate the total number of crashes per year
  ungroup()

total_fatalities <- ggplot(fatalities_by_year, aes(x = year, y = total_fatalities)) +
  geom_line(color = "#d62728", size=1) +
  labs(title = "Fatalities",
       x = "Year",
       y = "Total Fatalities") +
  scale_x_continuous(breaks = c(2014, 2016, 2018, 2020, 2022, 2024),     # positions of ticks
                     labels = c("2014", "2016", "2018", "2020", "2022", "2024")) +
  theme_minimal() +
  theme(axis.text.x = element_text(size=12, color="black"),
        axis.text.y = element_text(size=12, color="black"),
        axis.title.x = element_text(size=12, color="black"),
        axis.title.y = element_text(size=12, color="black"),
        plot.title = element_text(size=17, hjust=0.5, face = "bold", color="black"),
        panel.grid.minor = element_blank())
total_fatalities


total_crashes <- ggplot(crashes_by_year, aes(x = year, y = total_crashes)) +
  geom_line(color = "#d62728", size=1) +
  labs(title = "Crashes",
       x = NULL,
       y = "Total Crashes") +
  theme_minimal() +
  scale_x_continuous(breaks = c(2014, 2016, 2018, 2020, 2022, 2024),     # positions of ticks
                     labels = c("2014", "2016", "2018", "2020", "2022", "2024")) +
  scale_y_continuous(breaks = c(120000, 160000, 200000), 
                     labels = c("120K", "160K", "200K")) +
  theme_minimal() +
  theme(axis.text.x = element_text(size=12, color="black"),
        axis.text.y = element_text(size=12, color="black"),
        axis.title.x = element_text(size=12, color="black"),
        axis.title.y = element_text(size=12, color="black"),
        plot.title = element_text(size=17, hjust=0.5, face = "bold", color="black"),
        panel.grid.minor = element_blank())
total_crashes

# Patchwork
total_crashes / plot_spacer() /  total_fatalities +
  plot_layout(heights = c(1, 0.001, 1)) +  # add a little bit of breathing room between the graphs
  plot_annotation(
    title = "NYC Total Crashes and Fatalities by Year (2013-2024)",
    theme = theme(plot.title = element_text(size = 16, hjust = 0.5)))



#### Plots by the HOUR (2019-2024) #### 
# My final project final plot #

crashes_hourly_data <- crashes %>%
  rename(time = "CRASH TIME",
         date = "CRASH DATE") %>% # same process as the beginning of turning date into numbers to manipulate
  mutate(date = mdy(date),
         year = as.numeric(as.character(year(date)))) %>%
  filter(year>=2013 & year <=2024) %>% # don't want 2012 or 2025 data
  mutate(hours = as.numeric(str_extract(time, "^\\d{1,2}")),
         minutes = as.numeric(str_extract(time, "(?<=:)\\d{2}")),
         decimal.hrs = hours+minutes/60,
         bins.hrs = cut(decimal.hrs, breaks = seq(0, 24, by = 1), right = FALSE), # create bins of 1-hour increments, 24 bins total
         bin_start = as.numeric(str_extract(as.character(bins.hrs), "(?<=\\[)[0-9.]+")),
         group_color = if_else(year < 2020, "Years 2013 to 2020", "Years 2020 to 2024")) %>% # cluster lines together to make them only two separate colors
  group_by(year, group_color) %>% # group by year to calculate to total number of crashes for each hour, using bins
  # note: have to include group_color or else I lose the variable
  count(bin_start) %>%
  arrange(bin_start) %>%
  mutate(proportion = n / sum(n), # calculate total crashes per hour of the day for each year
         avg_per_day = n / 365) %>% # calculate average crashes per day
  ungroup()

crashes_hourly_plot <- ggplot(crashes_hourly_data, # create plot
                              aes(x = bin_start, y = avg_per_day, 
                                  group = factor(year), color = group_color)) + # graph 1 line per year, but color the lines based on grouping (before/after 2020)
  geom_line(size=0.8) +
  labs(title = "Number of NYC Crashes Before and After 2020: Patterns by Time of Day", # set labels
       x = "Time of Day (24-hour time)",
       y = "Average Daily Crashes",
       color = "Year",
       caption = "Source: https://catalog.data.gov/dataset/motor-vehicle-collisions-crashes") +
  scale_y_continuous(limits = c(0, 50)) +
  scale_x_continuous(breaks = c(0, 4, 8, 12, 16, 20, 23),     # positions of ticks
                     labels = c("Midnight", "4 AM", "8 AM",  # set labels to increments I like
                                "Noon", "4 PM", "8 PM", "11:59 PM")) +
  scale_color_manual(values = c("Years 2013 to 2020" = "#005D9F",    
                                "Years 2020 to 2024" = "#d62728")) +
  theme_minimal() +
  theme(axis.text.x = element_text(size=13, color="black"), # modify colors, sizing, and all, for labels
        axis.title.x = element_text(size=14.5, hjust = 0.5, color="black"),
        axis.text.y = element_text(size=13, color="black"),
        axis.title.y = element_text(size=14.5, hjust = 0.5, color="black"),
        plot.title = element_text(size=18, hjust=0.5, face="bold"),
        panel.grid.minor = element_blank()) +
  guides(color = "none") +  # remove legend
  # label the lines in the graph instead of using legend
  annotate("text", x = 7, y = 37.9, label = "Years from 2013 to 2020", color = "#005D9F", size = 5) +
  annotate("text", x = 17, y = 11, label = "Years 2020 to 2024", color = "#d62728", size = 5) 

crashes_hourly_plot
