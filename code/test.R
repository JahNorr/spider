library(pcards)
library(dplyr)

source(here::here("code/libs/r6_spider.R"))

spider <- SpiderGame$new()


deck <- spider$deck
piles <- spider$piles

deck$shuffle()

pile <- piles$pile(1)

pile

pile$is_empty
pile$remove_cards()

spider$new_game()


