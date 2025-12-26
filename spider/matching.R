

visible_card_values <- function(ipile) {
  
  pile <- piles$pile(ipile)
  
  if(pile$is_empty) return(data.frame())
  
  face <- pile$values(level = 2)
  suit <- pile$values(level = 2)
  data.frame(ipile, 
             face = pile$values(level = 1), 
             suit = pile$values(level = 2)) %>% 
    mutate(icrd = row_number()) %>% 
    relocate(ipile, icrd) %>% 
    filter(icrd > pile$nhidden)
  
}


group_match <- function(ipile) {
  
  x <- pile_match_status(ipile) 
  
  x_ok <- x %>% 
    filter(!ok) 
  
  if(nrow(x_ok) == 0) {
    
    return(x %>% pull(icrd) %>% min())
  }
  
  x_ok %>% 
    summarise(max(icrd)) %>%  
    {as.integer(.) + 1}
  
}


suited_run <- function(ipile) {
  
  start = group_match(ipile)
  
  pile <- piles$pile(ipile)
  
  ncards  <- pile$n_cards
  
  nc <- ncards - start + 1
  
  nc
}

pile_match_status <- function(ipile) {
  
  cv<- visible_card_values(ipile) 
  
  if(nrow(cv) == 0) return(data.frame())
  
  x <- cv %>% 
    mutate(suit_ok = lead(suit) == suit) %>% 
    mutate(face_ok = (face - lead(face)) == 1) %>% 
    mutate(ok = face_ok & suit_ok) %>% 
    select(-ends_with("_ok"))%>% 
    arrange(desc(icrd))%>% 
    replace(is.na(.), TRUE)
  
  x
}
