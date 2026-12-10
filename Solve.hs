module Solve where
import Game
import Show
import Data.List
import Data.Maybe (mapMaybe)

possibleGames :: Game -> [Game]
possibleGames gamer = [gamer' | move <-availableMoves gamer, Right gamer' <- [makeMove gamer move]]

-- TODO Optimize this

whoWillWin :: Game -> Winner
whoWillWin game@(_, _, player, _, _) =
    case callWinner game of
        Just winner -> winner
        Nothing -> choose (map whoWillWin (possibleGames game))
    where 
        choose [] = error "No possible games to evaluate"
        choose ending
            | Won player `elem` ending = (Won player)
            | Tied `elem` ending = Tied
            | otherwise = (head ending)

bestMove :: Game -> Maybe Line
bestMove game@(_, _, player, _, _) =
    -- case potentialMoves of
      case (lookup (Won player) potentialMoves, lookup Tied potentialMoves) of
        (Nothing, Nothing) -> Nothing
        (Nothing, Just move) -> Just move
        (Just move, _) -> Just move
    where
        potentialMoves = [(w, m) | m <- availableMoves game, Right gamer' <- [makeMove game m], w <- [whoWillWin gamer']]
        -- win = filter ((== Won player) . fst) potentialMoves
        -- tie = filter ((== Tied) . fst) potentialMoves
        


testGameC :: Game
testGameC = either error id (readGame "[((0,0),East),((0,1),South),((1,0),South),((1,1),East),((2,1),South),((0,2),East)]\n[]\n1\n2\n2")

testGameB:: Game
testGameB = either error id (readGame "[((0,0),East),((0,0),South),((0,1),East),((0,1),South),((1,0),East),((1,0),South),((1,1),East),((2,0),South),((2,1),South),((0,2),East)]\n[((0,0), 2), ((1,0), 1)]\n1\n2\n2")

testGameA :: Game
testGameA = either error id (readGame "[((0,0),East),((0,0),South),((0,1),East),((0,1),South),((1,0),East),((1,0),South),((1,1),East), ((1,1), South), ((2,0),South),((2,1),South),((0,2),East), ((1,2), East)]\n[((0,0), 2), ((1,0), 1), ((0,1), 2)]\n1\n2\n2")