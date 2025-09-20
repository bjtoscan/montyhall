#' @title
#'   Create a new Monty Hall Problem game.
#'
#' @description
#'   `create_game()` generates a new game that consists of two doors 
#'   with goats behind them, and one with a car.
#'
#' @details
#'   The game setup replicates the game on the TV show "Let's
#'   Make a Deal" where there are three doors for a contestant
#'   to choose from, one of which has a car behind it and two 
#'   have goats. The contestant selects a door, then the host
#'   opens a door to reveal a goat, and then the contestant is
#'   given an opportunity to stay with their original selection
#'   or switch to the other unopened door. There was a famous 
#'   debate about whether it was optimal to stay or switch when
#'   given the option to switch, so this simulation was created
#'   to test both strategies. 
#'
#' @param ... no arguments are used by the function.
#' 
#' @return 
#' The function returns a length 3 character vector
#' indicating the positions of goats and the car.
#'
#' @examples
#'   create_game()
#'
#' @export
create_game <- function()
{
    a.game <- sample( x=c("goat","goat","car"), size=3, replace=F )
    return( a.game )
} 



#' @title
#'  Samples a random numerical element from 1 to 3.
#'    
#' @description
#'  `select_door()` randomly selects a number from 1 to 3 that
#'  corresponds with a specific door from the `create_game()` function. 
#'  
#' @details
#'  The `select_door()` function creates a vector of numerical
#'  elements from 1 to 3 called 'doors'. 'a.pick' serves to
#'  pick a random element from 'doors', ultimately picking a
#'  number from 1 to 3.
#'  
#' @param ... no arguments are used by the function.
#' 
#' @return 
#' The function returns a single numerical element 
#' that ranges from 1 to 3.
#'  
#' @examples
#' select_door()
#'    
#' @export
select_door <- function( )
{
  doors <- c(1,2,3) 
  a.pick <- sample( doors, size=1 )
  return( a.pick )  # number between 1 and 3
}



#' @title
#'  Opens a door that has a goat behind it.
#'  
#' @description
#'  `open_goat_door(game, a.pick)` searches for and reveals a door that has
#'  a goat behind it.
#'  
#' @details
#' `open_goat_door(game, a.pick)` replicates the host opening a predetermined
#'  door that yields a goat after the contestant selects a door.
#'  `doors` is once again generated as a numerical vector. The
#'  arguments for this function are supplied by the previous 
#'  function, `create_game()`, as numerical and character vectors. 
#'  If the return from `select_door()` is the door with a car 
#'  behind it,the opened door, `opened.door` returns one of the
#'  two goat doors.If the selected door is a goat door, `opened.door`
#'  returns the other goat door. 
#'  
#' @param game Character vector of length 3 with values "goat" or "car".
#' 
#' @param a.pick Integer (1–3). The door number chosen by the player.
#' 
#' @return The function returns a number from 1 to 3 that characterizes
#' a door containing a goat.
#' 
#' @examples
#' game <- create_game()
#' a.pick <- select_door()
#' open_goat_door(game, a.pick)
#' 
#' @export
open_goat_door <- function( game, a.pick )
{
   doors <- c(1,2,3)
   # if contestant selected car,
   # randomly select one of two goats 
   if( game[ a.pick ] == "car" )
   { 
     goat.doors <- doors[ game != "car" ] 
     opened.door <- sample( goat.doors, size=1 )
   }
   if( game[ a.pick ] == "goat" )
   { 
     opened.door <- doors[ game != "car" & doors != a.pick ] 
   }
   return( opened.door ) # number between 1 and 3
}



#' @title
#' Simulates the contestant changing doors after the goat door was opened.
#' 
#' @description
#' `change_door(stay=T, opened.door, a.pick)` makes a decision on whether
#' or not to switch doors or not after the goat door was revealed.
#' 
#' @details
#' This function uses `stay` to make a decision as to what the contestant's
#' final pick is. The return `final.pick` exists to be compared to the car's
#' location in the following function.
#' 
#' @param stay Logical. If TRUE, the contestant keeps their original door.
#' 
#' @param opened.door Integer (1–3). The door number revealed by the host.
#' 
#' @param a.pick Integer (1–3). The door number chosen by the player.
#' 
#' @return 
#' An integer (1,2,or 3) representing the contestant's final door choice, 
#' depending on whether they chose to stay or switch.
#' 
#' @examples
#' game <- create_game()
#' a.pick <- select_door()
#' opened.door <- open_goat_door(game, a.pick)
#' change_door(stay = TRUE, opened.door, a.pick)
#' change_door(stay = FALSE, opened.door, a.pick)
#' 
#' @export
change_door <- function( stay=T, opened.door, a.pick )
{
   doors <- c(1,2,3) 
   
   if( stay )
   {
     final.pick <- a.pick
   }
   if( ! stay )
   {
     final.pick <- doors[ doors != opened.door & doors != a.pick ] 
   }
  
   return( final.pick )  # number between 1 and 3
}



#' @title
#' Determines if the contestant won the car or a goat.
#' 
#' @description
#' `determine_winner(final.pick, game)` returns the result of the game.
#' 
#' @details
#' Uses `final.pick` to return whether the contestant won or lost the game
#' by matching it with the element in the character vector, 'game'.
#' 
#' @param game Character vector of length 3 with values "goat" or "car".
#' 
#' @param final.pick Numeric Index from 1 to 3 that corresponds to
#'"goat" or "car". 
#'
#' @return 
#' A string, either `"WIN"` if the final door reveals the car, 
#' or `"LOSE"` if it reveals a goat.
#' 
#' @examples
#' game <- create_game()
#' a.pick <- select_door()
#' opened.door <- open_goat_door(game, a.pick)
#' final.pick <- change_door(stay = TRUE, opened.door, a.pick)
#' determine_winner(final.pick, game)
#' 
#' @export
determine_winner <- function( final.pick, game )
{
   if( game[ final.pick ] == "car" )
   {
      return( "WIN" )
   }
   if( game[ final.pick ] == "goat" )
   {
      return( "LOSE" )
   }
}





#' @title
#' Creates and runs a full-length Monty Hall Problem game.
#' 
#' @description
#' `play_game()` encapsulates the entire Monty Hall Problem
#' as a game and simulates it.
#' 
#' @details
#' Uses the previous functions to run the game and display its results
#' along with the strategy used, being whether the contestant stayed
#' with their initial door or switched doors.
#' 
#' @param ... no arguments are used by the function.
#' 
#' @return 
#' A data frame with two rows and two columns:
#' `strategy`: the strategy used, `"stay"` or `"switch"`.
#' `outcome`: the result of the game, `"WIN"` or `"LOSE"`.
#' 
#' @examples
#' play_game()
#' 
#' @export
play_game <- function( )
{
  new.game <- create_game()
  first.pick <- select_door()
  opened.door <- open_goat_door( new.game, first.pick )

  final.pick.stay <- change_door( stay=T, opened.door, first.pick )
  final.pick.switch <- change_door( stay=F, opened.door, first.pick )

  outcome.stay <- determine_winner( final.pick.stay, new.game  )
  outcome.switch <- determine_winner( final.pick.switch, new.game )
  
  strategy <- c("stay","switch")
  outcome <- c(outcome.stay,outcome.switch)
  game.results <- data.frame( strategy, outcome,
                              stringsAsFactors=F )
  return( game.results )
}






#' @title
#' Creates and plays a specified number of Monty Hall Problem games.
#' 
#' @description
#' `play_n_games(n)` uses a loop to run `play_game()` n times.
#' 
#' @details 
#' Runs the game n times and displays the results of all games,
#' as well as whether the contestant won or lost with their strategy
#' rounded to 2 decimal points. This is done by looping `play_game()`
#' n times.
#' 
#' @param n is a numeric value that represents the number of loops.
#' 
#' @return 
#' A data frame with two rows and two columns:
#' `strategy`: the strategy used, `"stay"` or `"switch"`.
#' `outcome`: the result of the game, `"WIN"` or `"LOSE"`.
#' There is also a table printed with relative proportions by strategy 
#' used.
#' @examples
#' play_n_games(100)
#' play_n_games(n=100)
#' @export
play_n_games <- function( n=100 )
{
  
  library( dplyr )
  results.list <- list()   # collector
  loop.count <- 1

  for( i in 1:n )  # iterator
  {
    game.outcome <- play_game()
    results.list[[ loop.count ]] <- game.outcome 
    loop.count <- loop.count + 1
  }
  
  results.df <- dplyr::bind_rows( results.list )

  table( results.df ) %>% 
  prop.table( margin=1 ) %>%  # row proportions
  round( 2 ) %>% 
  print()
  
  return( results.df )

}
