

SpiderGame <- 
  R6::R6Class(classname = "SpiderGame", 
              
              private = list(
                deck_pvt = NULL,
                piles_pvt = NULL
              ), 
              
              public = list(
                
                initialize = function() {
                  
                  private$deck_pvt <- self$get_decks()
                  private$piles_pvt <- SpiderPiles$new()
                  
                  
                  self$new_game()
                  
                },
                
                get_decks = function(clr4 = T) {
                  
                  deck1 <- pcards::StandardDeck$new(clr4 = clr4, ace_lo = TRUE)
                  deck2 <- pcards::StandardDeck$new(clr4 = clr4, ace_lo = TRUE)
                  
                  deck1$add_cards(deck2)
                  
                  deck1
                  
                },
                
                new_game = function() {
                  
                  private$deck_pvt$shuffle()
                  
                  private$piles_pvt$reset_piles()
                  
                  ipiles <- 1:10
                  
                  purrr::walk(ipiles, function(ipile) {
                    crds <- seq(from = ipile, to= 50, by =10)
                    private$piles_pvt$pile(ipile)$add_cards(private$deck_pvt$get_card(crds))
                  })
                  
                  private$deck_pvt$deck_index <- 51
                },
                
                next_deal = function() {
                  
                  ncards <- min(private$deck_pvt$remaining, 10)
                  
                  if(ncards > 0) {
                    purrr::walk(1:ncards, \(ipile) {
                      pile <- private$piles_pvt$pile(ipile)
                      pile$add_cards_from_deck(private$deck_pvt)
                    } ) 
                    
                  }
                  
                },
                
                get_card = function(ipile,icard){
                  
                  private$piles_pvt[[ipile]]$get_card(icard)
                  
                }
                
              ), 
              
              active = list(
                
                deck = function(value) {
                  
                  if(!missing(value)) {
                    message("deck is readonly")
                    return(NULL)
                  }
                  
                  return(private$deck_pvt)
                },
                
                piles = function(value) {
                  
                  if(!missing(value)) {
                    message("piles is readonly")
                    return(NULL)
                  }
                  
                  return(private$piles_pvt)
                }
              )
              
  )


SpiderPile <- 
  R6::R6Class(classname = "SpiderPile", 
              inherit = Cards,
              
              public = list(
                
                pile_num = 0,
                
                initialize = function(pnum) {
                  self$pile_num = pnum
                },
                
                trim = function(ncards) {
                  
                  super$trim(ncards)
                  
                  if(super$n_cards == private$n_hidden && private$n_hidden > 0) 
                    private$n_hidden <- private$n_hidden - 1
                  
                },
                
                get_connected = function(to_val = NULL) {
                  
                  if(is.null(to_val)) to_val <- (-1)
                  
                  c0 <- self$n_cards
                  c1 <- private$n_hidden + 1
                  
                  crds <- seq(c0, c1)
                  
                  if(c0 == c1) return(self$get_cards(c0))
                  
                  end <- FALSE
                  
                  val <- self$get_card(c0)$face$value
                  suit <- self$get_card(c0)$suit$value
                  
                  cd <- c0 - 1
                  
                  while (cd >= c1 && !end ) {
                    off <- c0 - cd
                    crd <- self$get_card(cd)
                    v <- self$get_card(cd)$face$value
                    st <- self$get_card(cd)$suit$value
                    
                    if(st != suit ||  v != val+off || v == to_val) {
                      
                      end <- TRUE
                    } else cd <- cd - 1
                  }
                  cd <- cd + 1
                  
                  self$get_cards(cd:c0)
                }
                
                
                
              ),
              
              private =  list(
                n_hidden = 4
                
              ),
              
              active = list(
                
                is_empty = function(value) {
                  
                  if(!missing(value)) {
                    message("Can't set nhidden ... readonly.")
                    return(NULL)
                  }
                  
                  super$n_cards == 0
                },
                
                nhidden = function(value) {
                  
                  if(!missing(value)) {
                    message("Can't set nhidden ... readonly.")
                    return(NULL)
                  }
                  
                  private$n_hidden
                }
              )
  )

SpiderPiles <- 
  R6::R6Class(classname = "SpiderPiles", 
              
              public = list(
                initialize = function() {
                  
                  self$reset_piles()
                  
                },
                
                items = function() {
                  private$piles_pvt
                },
                
                reset_piles = function() {
                  
                  x <- purrr::map(1:10, ~ SpiderPile$new(.x) )
                  private$piles_pvt <- x
                  
                },
                
                print = function() {
                  
                  gstyle <- crayon::make_style(rgb(0.93, 0.93, 0.93), bg = TRUE)
                  max_crds <- purrr::map_int(private$piles_pvt, ~.x$n_cards) %>% max()
                  
                  cat(paste0("[",sprintf("%02d",1:10),"]", collapse = " "), "\n")
                  if(max_crds == 0) return()
                  
                  purrr::walk(1:max_crds, \(irow) {
                    
                    x <- purrr::map_chr(private$piles_pvt, \(pile) {
                      ncrds <- pile$n_cards
                      if(ncrds > 0) {
                        show <- pile$nhidden + 1
                        
                        if(ncrds < irow) {
                          return("    ")
                        } else {
                          c <- pile$get_card(irow)$text()
                          if(irow < show) c <- gstyle(c)
                          return(paste0(" ",c, " "))
                        }
                      }
                    })
                    cat(x, "\n")
                  })
                },
                
                pile = function(ipile) {
                  private$piles_pvt[[ipile]]
                },
                
                # ========   move a section to another pile  ===============
                
                move = function(from, to) { #, browse = FALSE) {
                  
                  # if(browse) browser()
                  
                  f <- private$piles_pvt[[from]]
                  t <- private$piles_pvt[[to]]
                  
                  if(t$n_cards > 0) {
                    to_crd <- t$get_card(t$n_cards)
                    to_val <- to_crd$face$value
                  } else {
                    to_val <- NULL
                  }
                  
                  fms <- f$get_connected(to_val)
                  
                  if(inherits(fms, "Card")) 
                    v_top <- fms$face$value
                  else
                    v_top <- fms$get_card(1)$face$value
                  
                  if(!is.null(to_val)) {
                    
                    if((to_val - v_top) == 1) {
                      t$add_cards(fms)
                      
                      f$trim(-fms$n_cards)
                      
                    }
                  } else {
                    t$add_cards(fms)
                    f$trim(-fms$n_cards)
                    
                  }
                }
              ),
              
              private =  list(
                piles_pvt = NULL
                
              ), 
              active = list(
                
                piles = function(value) {
                  if(!missing(value)) {
                    message("Can't set piles ... readonly.")
                    return(NULL)
                  }
                  
                  return(private$piles_pvt)
                  
                  
                }
                
              )
  )

