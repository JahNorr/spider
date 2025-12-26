

require(dplyr)
require(pcards)

deck <- get_decks()

deck$shuffle()


piles <- SpiderPiles$new()


hidden_index<-rep(4,10)

piles <- init_piles(deck)

print_piles(piles = piles, hidden = hidden_index)


piles



str(deck)


