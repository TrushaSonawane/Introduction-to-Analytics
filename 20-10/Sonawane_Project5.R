#This is the script for Project 5
#Author: Trusha S
#Created On: 2024-10-14
#Last Edited: 2024-10-
#Class: ALY6000

cat("\014") # clears console
rm(list = ls()) # clears global environment
try(dev.off(dev.list()["RStudioGD"]), silent = TRUE) # clears plots
try(p_unload(p_loaded(), character.only = TRUE), silent = TRUE) #clears packages
options(scipen = 100) # disables scientific notation for entire R session

# Loading necessary libraries
library(pacman)
p_load(tidyverse)
p_load(testthat)

# Using the ball-dataset

# Problem 1
# Read in the ball dataset
ball_data <- read_csv("ball-dataset.csv")

# Problem 2: Create a frequency table for colors
freq_color <- ball_data %>%
  count(color, name = "counts")

# Problem 3: Create a frequency table for labels
freq_label <- ball_data %>%
  count(label, name = "counts")

# Problem 4: Bar chart for color counts
ggplot(freq_color, aes(x = color, y = counts, fill = color)) +
  geom_bar(stat = "identity") +
  labs(title = "Frequency of Ball Colors", x = "Color", y = "Counts")

# Problem 5: Bar chart for label counts
ggplot(freq_label, aes(x = label, y = counts, fill = label)) +
  geom_bar(stat = "identity") +
  labs(title = "Frequency of Ball Labels", x = "Label", y = "Counts")

# Total number of balls
total_balls <- nrow(ball_data)

# Problem 6: Probability of drawing a green ball
prob6_result <- nrow(filter(ball_data, color == "green")) / total_balls

# Problem 7: Probability of drawing a blue or red ball
prob7_result <- nrow(filter(ball_data, color %in% c("blue", "red"))) / total_balls

# Problem 8: Probability of drawing a ball with a label of A or C
prob8_result <- nrow(filter(ball_data, label %in% c("A", "C"))) / total_balls

# Problem 9: Probability of drawing a yellow ball with a D
prob9_result <- nrow(filter(ball_data, color == "yellow", label == "D")) / total_balls

# Problem 10: Probability of drawing a yellow ball or a ball with a D
prob10_result <- nrow(filter(ball_data, color == "yellow" | label == "D")) / total_balls

# Problem 11: Probability of drawing a blue ball followed by a red ball without replacement
prob11_result <- (nrow(filter(ball_data, color == "blue")) / total_balls) *
  (nrow(filter(ball_data, color == "red")) / (total_balls - 1))

# Problem 12: Probability of drawing four green balls in a row without replacement
prob12_result <- (nrow(filter(ball_data, color == "green")) / total_balls) *
  (nrow(filter(ball_data, color == "green")) - 1) / (total_balls - 1) *
  (nrow(filter(ball_data, color == "green")) - 2) / (total_balls - 2) *
  (nrow(filter(ball_data, color == "green")) - 3) / (total_balls - 3)

# Problem 13: Probability of drawing a red ball followed by a ball with a B without replacement
prob13_result <- (nrow(filter(ball_data, color == "red")) / total_balls) *
  (nrow(filter(ball_data, label == "B")) / (total_balls - 1))

# Problem 14: Custom factorial function
my_factorial <- function(n) {
  if (n == 0) return(1)
  return(prod(1:n))
}

# Problem 15: Create a data frame for all outcomes of flipping a coin 4 times
coin_outcomes <- expand.grid(
  first = c("H", "T"),
  second = c("H", "T"),
  third = c("H", "T"),
  fourth = c("H", "T")
)

# Problem 16: Compute the probability of each coin outcome
coin_outcomes$probability <- apply(coin_outcomes, 1, function(row) {
  sum(row == "H") * log(0.6) + sum(row == "T") * log(0.4)
}) %>% exp()

# Problem 17: Compute the probability of each possible number of heads
num_heads_prob <- coin_outcomes %>%
  mutate(num_heads = rowSums(. == "H")) %>%
  group_by(num_heads) %>%
  summarize(probability = sum(probability))

# Problem 18: Probability of an outcome of three heads
prob18_result <- num_heads_prob %>% filter(num_heads == 3) %>% pull(probability)

# Problem 19: Probability of an outcome of two heads or four heads
prob19_result <- num_heads_prob %>% filter(num_heads %in% c(2, 4)) %>%
  summarize(probability = sum(probability)) %>%
  pull(probability)

# Problem 20: Probability of an outcome of less than or equal to three heads
prob20_result <- num_heads_prob %>% filter(num_heads <= 3) %>%
  summarize(probability = sum(probability)) %>%
  pull(probability)

# Problem 21: Create a bar chart for coin outcome probabilities
ggplot(num_heads_prob, aes(x = num_heads, y = probability)) +
  geom_bar(stat = "identity", fill = "blue") +
  labs(title = "Probability of Number of Heads", x = "Number of Heads", y = "Probability")

# Optional Soccer Problems
# Probability for the team to win 5 home and 5 away games
p_home_win <- 0.75
p_away_win <- 0.50

# Problem 22: Probability of winning exactly 10 games (5 home, 5 away)
prob22_result <- p_home_win^5 * p_away_win^5

# Problem 23: Probability of winning more than one game
prob23_result <- 1 - (1 - p_home_win)^5 * (1 - p_away_win)^5

# Problem 24: Different ways to pick 3 home wins and 2 away wins from 5 games each
prob24_result <- choose(5, 3) * choose(5, 2)