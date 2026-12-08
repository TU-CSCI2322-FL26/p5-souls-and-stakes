-- need to hook this up to main.hs and flags
-- Interactive flag should contain an integer for size. Ignoring player count for now.
-- For now, the user goes first by default. So player 1 is user and player 2 is computer.

import System.IO
import Game
import Data.Maybe

-- create game: newGame size 2
-- BASIC LOOP:
-- prettyPrint game 
-- get input (move) (can we already read a string as a move?)
-- make that move (if valid, do error handling)
-- check if player won
-- if not, call whoMightWinGood and have the computer make its move.
-- check if the computer won. 

-- on winner, pretty print the game again

--basic recursive structure: 
interactiveTurns :: Game -> Game 
interactiveTurns game = undefined

{-
interactiveTurns game = 
  do 
    prettyPrint game
    move -> getStr move -- figure this out with flags
-}



directNextMove :: Game -> Int -> Game
directNextMove game@(_,_, player, _,_) cutoff = 
    if (player == 1)
        then undefined
    else 
        case (whoMightWinGood cutoff game) of -- gotta figure out cutoff situation; is this function only for when using the -d flag?
            (rating, Just line) -> makeMove game line
            (rating, Nothing)   -> error "figure out error handling here"


interactiveStep :: Game -> IO Line -- ?
interactiveStep game = undefined

-- should we check valid moves for every move? Or pass the error handling over to makemove and, 
-- if that returns a game error, try again? Since makemove already checks if a move is valid, 
--I don't want to do that check multiple times per turn.

