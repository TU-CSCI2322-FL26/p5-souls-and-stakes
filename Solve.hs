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
            
--_ is for cases where the game is not over (so callWinner returns Nothing)
-- +1 if it's player one's turn, -1 otherwise (so player 2's turn)
rateGame :: Game -> Rating
rateGame g@(_, _, currentPlayer, _, size) =
    case winSituation of
        Just (Won 1) -> size*size*100
        Just (Won 2) -> size*size*(-100)
        Just Tied -> 0
        _ -> case sort $ scores g of
                 [(1,s1),(2,s2)] -> s1 - s2 + turnBonus
                    where turnBonus
                            | (currentPlayer == 1) = 1
                            | otherwise = -1
                 _ -> error "Not 2 players"
    where winSituation = callWinner g


testGameC :: Game
testGameC = either error id (readGame "[((0,0),East),((0,1),South),((1,0),South),((1,1),East),((2,1),South),((0,2),East)]\n[]\n1\n2\n2")

testGameB:: Game
testGameB = either error id (readGame "[((0,0),East),((0,0),South),((0,1),East),((0,1),South),((1,0),East),((1,0),South),((1,1),East),((2,0),South),((2,1),South),((0,2),East)]\n[((0,0), 2), ((1,0), 1)]\n1\n2\n2")

testGameA :: Game
testGameA = either error id (readGame "[((0,0),East),((0,0),South),((0,1),East),((0,1),South),((1,0),East),((1,0),South),((1,1),East), ((1,1), South), ((2,0),South),((2,1),South),((0,2),East), ((1,2), East)]\n[((0,0), 2), ((1,0), 1), ((0,1), 2)]\n1\n2\n2")