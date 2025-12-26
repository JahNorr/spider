
valid_stack <- function(ipile, browse = FALSE) {
  
  x <- pile_match_status(ipile)
  
  if(browse) browser()
  
  if(nrow(x) == 0) return(list())
  
  x_not_ok <-  x %>%
    filter(!ok)
  
  if(nrow(x_not_ok) == 0) {
    df_ok <- x
  } else {
    first_F <- x_not_ok  %>%
      summarise(max(icrd)) %>%
      {as.integer(.)}
    
    df_ok <- x %>% filter(icrd > first_F)
  }
  
  df_start <- tail(df_ok, 1)
  df_end <- head(df_ok, 1)
  
  list(
    ipile = ipile,
    suit = df_start %>% pull(suit),
    start = df_start %>% pull(face),
    end = df_end %>% pull(face),
    start_card = df_start %>% pull(icrd),
    end_card = df_end %>% pull(icrd)
  )
  
}

stack_compare <- function() {
  
  map(1:10, \(ipile) {
    valid_stack(ipile) %>% as.data.frame()
  }) %>% bind_rows()
}


move_matches <- reactive({
  
  x <- updated_piles()
  
  df <- stack_compare()
  
  ret <- pmap(df,\(ipile, suit, start, end, start_card, end_card) {
    
    iend <- start + 1
    
    # find rows where the 
    df0 <- df %>% filter(end == {{iend}})
    
    if(nrow(df0) == 0) return(NULL)
    
    df0 <- df0 %>% rename(to = ipile) %>% 
      mutate(from = {{ipile}}) %>% 
      relocate(from) %>% 
      mutate(suits = suit == {{suit}}) %>% 
      rename_with(.fn = ~paste0(.x,"_to"), .cols = ends_with("card")) %>% 
      mutate(start_card_fm = {{start_card}}) %>% 
      mutate(end_card_fm = {{end_card}})
    
    df0
  }) %>% 
    bind_rows() 
  
  if(nrow(ret) > 0) ret <- ret %>% 
    arrange(desc(suits), from)
  
  ret
  
})
