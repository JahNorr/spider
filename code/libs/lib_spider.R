require(pcards)

get_decks <- function(clr4 = T) {
  
  deck1 <- pcards::StandardDeck$new(clr4 = clr4, ace_lo = TRUE)
  deck2 <- pcards::StandardDeck$new(clr4 = clr4, ace_lo = TRUE)
  
  deck1$add_cards(deck2)
  
  deck1
  
}

init_piles <- function(deck, piles) {
  
  piles$reset_piles()
  ipiles <- 1:10
  
  purrr::walk(ipiles, function(ipile) {
    crds <- seq(from = ipile, to= 50, by =10)
    #assign(pname, deck$get_card(crds),envir = parent.env())
    piles$pile(ipile)$add_cards(deck$get_card(crds))
  })
  
  deck$deck_index <- 51
}

next_deal <- function(deck, piles) {
  
  ncards <- min(deck$remaining, 10)
  
  if(ncards > 0) {
    purrr::walk(1:ncards, \(ipile) {
      pile <- piles$pile(ipile)
      pile$add_cards_from_deck(deck)
    } ) 
    
  }
  
}

get_card <- function(piles,ipile,icard){
  
  piles[[ipile]]$get_card(icard)
  
}

print_piles <- function(piles,hidden) {
  
  ##    get the maximum number of cards in any pile
  
  pmax <- 0
  sapply(1:10, function(ipile) {
    pmax <<- max(pmax,piles[[ipile]]$n_cards)
  } )
  
  x<-sapply(1:pmax, function(irow) {
    y<-sapply(1:10, function(ipile) {
      
      pile <- piles[[ipile]]
      show_at <- hidden[ipile] + 1
      if(irow > pile$n_cards) {
        return ("  ")
      } else if(irow < show_at) {
        return("[]")
      } else {
        crd<-pile$get_card(irow)
        return(crd$text())
      }
    })
    
    return(c(y,"\n"))
  })
  
  cat(c("",x))
  
}
