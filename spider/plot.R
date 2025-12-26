


output$gamePlot <- renderPlot({
  
  x <- redraw()
  
  par(bg = "#337733", mar = c(0, 0, 0, 0))
  plot(0, 0,
       type = "n",
       xlim = c(0, 100),
       ylim = c(0, 100),
       xlab = "", ylab = "",
       axes = FALSE)
  
  irow = 1
  
  walk(1:10, \(ipile) {
    
    plot_pile(ipile)  
  })
})



plot_pile <- function(ipile) {
  
  # -------  for each pile  --------------
  pile <- piles$pile(ipile)
  
  
  if(pile$n_cards > 0) {
    
    #my_pile(ipile)
    dims <- piles_info() %>% filter(ipile == {{ipile}})
    
    walk(1:pile$n_cards, \(icrd){
      
      # -------  for each card in this pile  --------------
      
      crd <- pile$get_card(icrd)
      
      plot_card(dims = dims, icrd = icrd, crd = crd)
      
    })
  }
}

plot_card <- function(dims, icrd, crd) {
  
  # -------  for each card in this pile  --------------
  
  
  shown <- dims[icrd, "shown"]#  > nhidden
  
  xlft <- dims[icrd, "left"] 
  xrgt <- dims[icrd, "right"] 
  ytop <- dims[icrd, "top"] 
  ybot <- dims[icrd, "bottom"]
  
  fill <- dims[icrd, "fill"]
  bord <- dims[icrd, "border"]
  
  # ----  make the card shape  -------
  
  rounded_rect(xleft = xlft, ybottom = ybot, 
               xright = xrgt, ytop = ytop, 
               col = fill, border = bord)
  
  tryCatch({
    if(shown) {
      
      
      # ----  it's visible so add the decorations (face, suit)  -------
      
      cex <- cex()
      
      fc <- crd$face$char2
      fc_x <- xlft + 0.5
      
      st_x <- fc_x + strwidth(fc) * cex
      
      text(x = fc_x, y = ytop - 2, labels = fc,  
           col = crd$suit$color, cex = cex, adj = c(0, 0.5))
      
      text(x = st_x, y = ytop - 2, labels = crd$suit$char,  
           col = crd$suit$color, cex = cex, adj = c(0, 0.5))
      
      fc_x <- xrgt - 0.5
      st_x <- fc_x - strwidth(fc) * cex
      
      text(x = fc_x, y = ybot + 2, labels = fc,  
           col = crd$suit$color, cex = cex, adj = c(0, 0.5), srt = 180)
      
      text(x = st_x, y = ybot + 2, labels = crd$suit$char,  
           col = crd$suit$color, cex = cex, adj = c(0, 0.5), srt = 180)
      
    }
  },
  error = function(e) {
    browser()
  })
  
}
