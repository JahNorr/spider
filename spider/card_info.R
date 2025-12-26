

piles_info <- reactive({
  
  x <- updated_piles()

  map(1:10, \(ipile) {
 
    card_info(ipile)
  }) %>% 
    bind_rows()
})

card_info <- function(ipile) {

  pile <- piles$pile(ipile)
  
  ncards <- pile$n_cards
  
  if(ncards == 0) {
    return(data.frame())  
  }
  
  is_selected <- ipile == from_selected()
  
  if(is_selected) {
    matched <- group_match(ipile)

  }
  else {
    matched <- ncards
  }
  
  nhidden <- pile$nhidden
  nshown <- ncards - pile$nhidden
  
  hts_disp <- c(rep(card_ht_hidden, nhidden), rep(card_ht, nshown))
  hts <- c(rep(card_ht_hidden, nhidden), rep(card_ht_shown, nshown))
  shown <- c(rep(FALSE, nhidden), rep(TRUE, nshown))
  
  
  dims <- data.frame(ipile, shown, hts_disp, hts) %>% 
    mutate(icrd = row_number()) %>% 
    relocate(ipile, icrd) %>% 
    mutate(y = cumsum(hts)) %>% 
    mutate(yn = lag(y)) %>% 
    replace(., is.na(.), 0) %>% 
    mutate(top = y_row0 - yn)%>% 
    mutate(bottom = top - hts_disp) %>% 
    mutate(left = card_start + (ipile - 1) * (card_space + card_width))%>% 
    mutate(right =  left + card_width)  %>% 
    
    mutate(fill = if_else(shown, card_fill["shown"], card_fill["hidden"])) %>% 
    mutate(border = if_else(shown, card_border["shown"], card_border["hidden"]))
  
  if(is_selected) {
    dims <- dims %>% 
      mutate(fill = if_else(icrd >= matched, card_fill["selected"], fill))
  }
  
  hr <- hint_row()
  
  if(hr > 0) {
    

    match <- move_matches() %>% slice(hr)
    
    if(match$to == ipile) {
  
      end_card_to <- match %>% pull(end_card_to) 
      dims <- dims %>% 
        mutate(fill = if_else(icrd == {{end_card_to}},card_fill["matches_to"] ,fill))
    } else if(match$from == ipile) {
      
      end_card_fm <- match %>% pull(end_card_fm) 
      start_card_fm <- match %>% pull(start_card_fm)
      
      dims <- dims %>% 
        mutate(fill = if_else(
          between(icrd ,{{start_card_fm}},{{end_card_fm}}),
          card_fill["matches_from"] ,fill))
    }
  }
  
  dims
  
}
