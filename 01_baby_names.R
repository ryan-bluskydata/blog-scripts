# Author: RN
# Date: 12/10/2025
# Description:  What is a Name?

rm(list = ls(all.names = TRUE))
gc()

# Load Packages
library(scales)
library(ggplot2)
library(dplyr)
library(ggthemes)
library(ggokabeito)

# Import the data for all the years and smash them into one data frame ---------
years <- seq(from = 1880, to = 2024, by = 1)
df_list = list()

for (i in years) {
  
  df <- read.table(file = paste0('/Users/ryannicholson/Desktop/blu-sky-data-blog/data/in/names/', i, '.txt'),
                   header = FALSE,
                   sep = ",") %>% 
    rename(c(name = 'V1', gender = 'V2', number_of_babies = 'V3')) %>% 
    mutate(yr = i)
  
  df_list[[i]] <- df
  
}

combined_df <- bind_rows(df_list)

# Specific Names ----------------------------------------

name_var <- 'Mateo'

plot_df <- combined_df %>% 
  filter(name == name_var) %>% 
  group_by(yr, name) %>% 
  summarise(total_count = sum(number_of_babies))

# Create a plot of the babies named [x] over time
p <- ggplot(plot_df) +
  geom_line(aes(x = yr, y = total_count)) +
  scale_y_continuous(expand = c(0, 0),
                     labels = scales::comma) +
  scale_x_continuous(expand = c(0, 0),
                     breaks = c(1880, 1900, 1920, 1940, 1960, 1980, 2000, 2020)) +
  # scale_x_date(date_breaks = '12 weeks') +
  labs(title = paste0('Number of Babies named ', name_var, ' over time'),
       x = "Year",
       y = "Number of Babies") +
  theme_economist_white() +
  theme(panel.background = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = 'bottom',
        legend.title = element_blank(),
        axis.ticks.length.x = unit(0.2, "cm"),
        axis.line.y = element_line(color = "black", linewidth = 0.5),
        axis.ticks.length.y = unit(0.2, "cm")) +
  # scale_color_okabe_ito()
  scale_color_viridis_d(option = 'plasma')

p

# Get Top baby names by year for males and females -----------------------------
top_names_by_year <- combined_df %>% 
  group_by(yr, gender) %>% 
  slice_max(order_by = number_of_babies, n = 1) %>% 
  ungroup()

unique_names <- top_names_by_year %>% 
  select(name, gender) %>% 
  distinct()

# Create Male streak table -----------------------------------------------------
male_streaks <- top_names_by_year %>% 
  filter(gender == 'M') %>% 
  mutate(new_streak = coalesce(lag(name, 1) != name, TRUE),
         streak_id = cumsum(new_streak)) %>% 
  group_by(streak_id, name, gender) %>% 
  summarise(first_year = min(yr),
            last_year = max(yr),
            streak_length = last_year - first_year + 1,
            total_babies = sum(number_of_babies))

male_streaks %>% write.csv(file = '/Users/ryannicholson/Desktop/blu-sky-data-blog/data/out/01a_male_streaks.csv')

# Create Female streak table -----------------------------------------------------
female_streaks <- top_names_by_year %>% 
  filter(gender == 'F') %>% 
  mutate(new_streak = coalesce(lag(name, 1) != name, TRUE),
         streak_id = cumsum(new_streak)) %>% 
  group_by(streak_id, name, gender) %>% 
  summarise(first_year = min(yr),
            last_year = max(yr),
            streak_length = last_year - first_year + 1,
            total_babies = sum(number_of_babies))

female_streaks %>% write.csv(file = '/Users/ryannicholson/Desktop/blu-sky-data-blog/data/out/01b_female_streaks.csv')

top_names_over_time <- combined_df %>% 
  inner_join(unique_names, by = c('name', 'gender'))

# Top baby names for men over time ---------------------------------------------
p <- ggplot(top_names_over_time %>% filter(gender == 'M')) +
  geom_line(aes(x = yr, y = number_of_babies, color = name),
            linewidth = 0.8) +
  scale_y_continuous(expand = c(0, 0),
                     labels = scales::comma) +
  scale_x_continuous(expand = c(0, 0),
                     breaks = c(1880, 1900, 1920, 1940, 1960, 1980, 2000, 2020)) +
  labs(title = "Top Male Baby Names Over Time",
       subtitle = "1880-2024",
       x = 'Year',
       y = 'Number of Babies',
       color = 'Name') +
  # theme_fivethirtyeight() +
  theme_economist_white() +
  theme(panel.background = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = 'bottom',
        legend.title = element_blank(),
        axis.ticks.length.x = unit(0.2, "cm"),
        axis.line.y = element_line(color = "black", linewidth = 0.5),
        axis.ticks.length.y = unit(0.2, "cm")) +
  # scale_color_okabe_ito()
  scale_color_viridis_d(option = 'plasma')

p

# Top baby names for women over time -------------------------------------------
p <- ggplot(top_names_over_time %>% filter(gender == 'F')) +
  geom_line(aes(x = yr, y = number_of_babies, color = name),
            linewidth = 0.8) +
  scale_y_continuous(expand = c(0, 0),
                     labels = scales::comma) +
  scale_x_continuous(expand = c(0, 0),
                     breaks = c(1880, 1900, 1920, 1940, 1960, 1980, 2000, 2020)) +
  labs(title = "Top Female Baby Names Over Time",
       subtitle = "1880-2024",
       x = 'Year',
       y = 'Number of Babies',
       color = 'Name') +
  # theme_fivethirtyeight() +
  theme_economist_white() +
  theme(panel.background = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = 'bottom',
        legend.title = element_blank(),
        axis.ticks.length.x = unit(0.2, "cm"),
        axis.line.y = element_line(color = "black", linewidth = 0.5),
        axis.ticks.length.y = unit(0.2, "cm")) +
  # scale_color_okabe_ito() +
  scale_color_viridis_d(option = 'plasma')

p

# Scratch ------
names_2024 <- combined_df %>% 
  group_by(name, gender) %>% 
  arrange(yr) %>% 
  mutate(yoy_change = (number_of_babies - lag(number_of_babies)) / lag(number_of_babies)) %>% 
  ungroup() %>% 
  filter(yr == 2024 & gender == 'M')
