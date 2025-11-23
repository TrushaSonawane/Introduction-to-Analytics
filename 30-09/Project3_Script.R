#Author: Trusha
#Created On: 2024-10-01
#Edited: 2024-10-05
#Course: ALY6000


cat("\014") # clears console
rm(list = ls()) # clears global environment
try(dev.off(dev.list()["RStudioGD"]), silent = TRUE) # clears plots
try(p_unload(p_loaded(), character.only = TRUE), silent = TRUE) #clears packages
options(scipen = 100) # disables scientific notion for entire R session

library(pacman)
p_load(tidyverse)
p_load(janitor)
p_load(lubridate)
p_load(ggthemes)
p_load(ggeasy)
p_load(dplyr)
p_load(ggplot2)

#cleaning the data-set

# Step 1: Read the dataset
books <- read.csv("books.csv")

# Step 2: Clean column names
books <- clean_names(books)

# Step 3: Convert first_publish_date to Date format
books$first_publish_date <- mdy(books$first_publish_date)

# Check for remaining NA values after conversion and handle
books <- books %>% filter(!is.na(first_publish_date))

# Step 4: Extract year from first_publish_date and create a new column
books <- books %>%
  mutate(year = year(first_publish_date))

# Step 5: Filter for books published between 1990 and 2020
books <- books %>%
  filter(year >= 1990 & year <= 2020)

# Step 6: Remove unnecessary columns
books <- books %>%
  select(-publish_date, -edition, -characters, -price, -genres, -setting, -isbn)

# Step 7: Keep only books with fewer than 1200 pages
books <- books %>%
  filter(pages < 1200)


#1
glimpse(books)

#2
summary(books)

#3
ggplot(books, aes(x = rating)) +
  geom_histogram(binwidth = 0.25, fill = "red") +
  labs(
    x = "Rating",                   # x-axis label
    y = "Number of Books",           # y-axis label
    title = "Histogram of Book Ratings"  # Title of the graph
  ) + theme_bw()

#4
ggplot(books, aes(x = pages)) +
  geom_boxplot(fill = "magenta") +
  labs(
    x = "Pages",                   # x-axis label
    title = "Box Plot of Page Counts."  # Title of the graph
  ) + theme_economist()

#5
book_publishers <- books %>%
  group_by(publisher) %>%
  summarise(total_books = n()) %>%
  filter(!is.na(publisher), total_books >= 250) %>%
  arrange(desc(total_books)) %>%
  mutate(publisher = factor(publisher, levels = publisher),
         cum_count = cumsum(total_books),
         rel_freq = total_books / sum(total_books),
         cum_freq = cumsum(rel_freq))

book_publishers

#6
ggplot(book_publishers, aes(x = publisher, y = total_books)) +
  geom_bar(stat = "identity", fill = "cyan") + 
  geom_line(aes(y = cum_count), color = "black", group = 1, size = 1) +  
  geom_point(aes(y = cum_count), color = "black", size = 2) +  
  labs(
    x = "Publisher",  # X-axis label
    y = "Number of Books",  # Y-axis label
    title = "Pareto and Ogive of Publisher Book Counts (1990 - 2020)"  # Title
  ) +
  theme_clean() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#7
ggplot(books, aes(x = pages, y = rating, color = year)) +
  geom_point() +
  labs(title = "Scatter Plot of Pages vs. Rating", x = "Pages", y = "Rating") +
  theme_tufte()


#8
by_year <- books %>%
  group_by(year) %>%
  summarise(total_books = n(), avg_rating = mean(rating, na.rm = TRUE))
by_year

#9
ggplot(by_year, aes(x = year, y = total_books, color = avg_rating)) +
  geom_line() +
  geom_point() +
  labs(title = "Total Number of Books Rated Per Year") +
  theme_excel_new()

#10-11
# Custom function to calculate mean
my_mean <- function(x) {
  sum(x) / length(x)
}

# Custom function to calculate population variance
pop_var <- function(x) {
  n <- length(x)
  mean_x <- my_mean(x)
  sum((x - mean_x)^2) / n
}

# Custom function to calculate population standard deviation
sd_var <- function(x) {
  sqrt(pop_var(x))
}

# Compute population statistics for book ratings
population_mean <- my_mean(books$rating)
population_variance <- pop_var(books$rating)
population_sd <- sd_var(books$rating)

# Combine into a tibble
population_stats <- tibble(
  avg_rating = population_mean,
  variance = population_variance,
  sd = population_sd
)

# Display the results
print(population_stats)


#12
# Set seed for reproducibility
set.seed(123)

# Function to compute statistics for a sample
sample_stats <- function(sample_data) {
  tibble(
    avg_rating = my_mean(sample_data$rating),
    variance = pop_var(sample_data$rating),
    sd = sd_var(sample_data$rating)
  )
}

# Create three samples of size 100 from the books data frame
sample1 <- sample_n(books, 100)
sample2 <- sample_n(books, 100)
sample3 <- sample_n(books, 100)

# Compute sample statistics for each sample
sample1_stats <- sample_stats(sample1)
sample2_stats <- sample_stats(sample2)
sample3_stats <- sample_stats(sample3)

# Display sample statistics
sample1_stats
sample2_stats
sample3_stats

# Print all sample stats together for comparison
samples_stats <- bind_rows(
  sample1_stats %>% mutate(sample = "Sample 1"),
  sample2_stats %>% mutate(sample = "Sample 2"),
  sample3_stats %>% mutate(sample = "Sample 3"),
  population_stats %>% mutate(sample = "Population")
)

# Print the combined statistics for comparison
print(samples_stats)


#13
# Scatter plot of pages vs. rating, colored by year
ggplot(books, aes(x = pages, y = rating, color = year)) +
  geom_point(alpha = 0.7) +  # Use transparency for overlapping points
  labs(title = "Scatter Plot of Pages vs. Rating",
       x = "Pages",
       y = "Rating") +
  scale_color_gradient(low = "blue", high = "red") +  # Color by year
  theme_tufte()  # Apply a clean, minimal theme




p_load(testthat)
testthat::test_file("project3_tests.R")



