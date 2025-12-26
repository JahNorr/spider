
rounded_rect <- function(xleft, ybottom, xright, ytop, r = 0.5, n = 20, ...) {
  theta <- seq(0, pi/2, length.out = n)
  
  corners <- list(
    cbind(xright - r + r*cos(theta), ytop - r + r*sin(theta)),
    cbind(xleft + r - r*sin(theta), ytop - r + r*cos(theta)),
    cbind(xleft + r - r*cos(theta), ybottom + r - r*sin(theta)),
    cbind(xright - r + r*sin(theta), ybottom + r - r*cos(theta))
  )
  
  poly <- do.call(rbind, corners)
  polygon(poly, ...)
}


x_dims <- function() {
  
  map(1:10, \(ipile) {c
    
    data.frame(ipile) %>% 
      mutate(left = card_start + (ipile - 1) * (card_space + card_width))%>% 
      mutate(right =  left + card_width) 
  }) %>% bind_rows()
}

