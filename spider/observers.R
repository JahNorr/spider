

observeEvent(input$cex_dec, {
  
  cex(cex() - .1)
  redraw(!redraw())
  
})

observeEvent(input$cex_inc, {
  
  cex(cex() + .1)
  redraw(!redraw())
  
})

observeEvent(input$window_size, {
  
  redraw(!redraw())
  
})

observeEvent(input$new_btn, {
  
  spider$new_game()
  updated_piles(FALSE)
  
  from_selected(0)
  
  hint_row(0)
  
  
  redraw(!redraw())
})

observeEvent(input$hint_btn, {
  
  matches <- move_matches()
  nm <- matches %>% nrow()
  if(nm == 0) return()
  
  hr <- (hint_row() %% nm) + 1
  hint_row(hr)
  
  
})

observeEvent(input$game_click, {
  pos <- input$game_click
  
  # get the x and y
  #  right now using only the x to figure out which pile was selected
  
  x <- pos$x
  y <- pos$y
  
  df_x <- x_dims() %>% filter(left <= x & right >= x)
  
  if(nrow(df_x) == 0) return(NULL)
  
  # calculate the pile 
  
  ipile <- df_x %>% pull(ipile)
  
  # see if one pile is already selected 
  #   if one is already selected, then this is the 'to' part of a move
  #   unless it's the same pile, which results in deselection
  #   if none are previously selected, this is the 'from' part of the move
  
  sel <- from_selected()
  
  if(sel == ipile) {
    # -----  same pile ... deselect  ----
    from_selected(0)
  } else if(sel == 0) {
    
    # -----  none selected .. this is the from  ----
    
    from_selected(ipile)
    hint_row(0)
    #redraw(!redraw())
    #my_pile(ipile)
    
  } else {
    
    # -----  something already selected .. this is the 'to' for the move  ----
    
    #  move it
    
    piles$move(sel,ipile)
    
    # ---------------------------------------------------------------------
    # see if we have a full run (A - K same suit) and remove if so
    n <- suited_run(ipile)
    
    if(n==13) {
      pile <- piles$pile(ipile)
      pile$trim(-13)
    }
    
    # ---------------------------------------------------------------------
    
    # redraw the board and set some reactives
    
    #redraw(!redraw())
    from_selected(0)
    
    # set the reactive that tracks a change in the piles
    updated_piles(!updated_piles())
    
    # reset the help row since the piles have changed
    hint_row(0)
  }
  redraw(!redraw())
  
})

observeEvent(input$deal_btn, {
  
  spider$next_deal()
  updated_piles(!updated_piles())
  from_selected(0)
  
  hint_row(0)
  
  deck_remaining(deck$remaining)
  

  redraw(!redraw())
})

