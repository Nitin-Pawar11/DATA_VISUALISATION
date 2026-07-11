library(ggplot2)
library(dplyr)


matches %>% 
  count(winner) %>% 
  ggplot(aes(x = reorder(winner, n), y = n, fill = winner)) +
  geom_col() +
  coord_flip() +
  labs(title = "Total Wins by Team", x = "Team", y = "Number of Wins")
