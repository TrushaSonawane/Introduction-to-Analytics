library(pacman)
p_load(tidyverse)

video_game_df <- read_csv("vgsales-2024.csv")

ggplot(video_game_df, aes(critic_score, total_sales)) + 
  geom_point() +
  labs(y = "Copies Sold(millions)",
       x = "Critic Score (out of 10)",
       title = "Sales vs Rating"
       ) + theme_classic()

vg_by_genre <- group_by(video_game_df, genre)

ggplot(vg_by_genre)+geom_bar(aes(genre), stat='count')

ggplot(vg_by_genre)+geom_histogram(aes(genre), stat = 'count')

vg_count<-video_game_df%>% group_by(genre)%>%count(genre)

ggplot(vg_count)+geom_col(aes(n,genre), fill='purple')+
  labs(x='number of units produced', y='')+
  theme_classic()


ggplot(vg_by_genre, aes(genre, total_sales)) + geom_histogram(stat = 'mean')


