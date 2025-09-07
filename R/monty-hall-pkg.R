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
#' @return The function returns a length 3 character vector
#'   indicating the positions of goats and the car.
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

#' @title Select Door
#' @description Select a door
#' @details Randomly selects one of the three doors at the start of the game.
#' @return An integer (1, 2, or 3) representing the chosen door number.
#' @examples select_door()
#' @export
select_door <- function( )
{
  doors <- c(1,2,3)
  a.pick <- sample( doors, size=1 )
  return( a.pick )  # number between 1 and 3
}

#' @title Open Goat Door
#' @description Open a goat door
#' @details Opens one of the not picked doors that hides a goat, following Monty Hall rules.
#' @param game Character vector of length 3
#' @param a.pick Integer for the contestant's selected door.
#' @return Integer for the opened door which will always be goat.
#' @examples
#' game <- create_game()
#' a.pick <- select_door()
#' open_goat_door(game, a.pick)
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

#' @title Change Door
#' @description Change door selection
#' @details Switches the contestant's choice to the other unopened door.
#' @param stay Logical. If TRUE, keep the original pick; if FALSE, switch.
#' @param opened.door Integer for the host opened door.
#' @param a.pick Integer for the contestant's initial pick.
#' @return Integer for final chosen door.
#' @examples
#' game <- create_game()
#' a.pick <- select_door()
#' opened.door <- open_goat_door(game, a.pick)
#' # Stay:
#' change_door(stay = TRUE, opened.door, a.pick)
#' # Switch:
#' change_door(stay = FALSE, opened.door, a.pick)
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

#' @title Determine Winner
#' @description Determine if the contestant is a winner
#' @details Checks whether the contestant's final door choice contains the car
#' @param final.pick Integer of the final chosen door.
#' @param game Character vector of the game.
#' @return "WIN" if the door hides the car, otherwise "LOSE".
#' @examples
#' game <- create_game()
#' a.pick <- select_door()
#' opened.door <- open_goat_door(game, a.pick)
#' final.pick <- change_door(stay = FALSE, opened.door, a.pick)
#' determine_winner(final.pick, game)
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

#' @title Play Monty Hall Game
#' @description Plays one game of Monty Hall
#' @details Plays one game using either the "stay" or "switch" strategy..
#' @return A list with components
#' @examples  play_game()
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

#' @title Play Monty Hall Game
#' @description Play many games of Monty Hall
#' @details Repeats the Monty Hall game `n` times for a given strategy and summarizes the win rate
#' @param n Integer > 0, number of games to play.
#' @return A list with the raw outcomes
#' @examples 
#' set.seed(1)
#' play_n_games(10)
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
