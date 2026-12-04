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
            

--whoWillWin :: Game -> Winner
--whoWillWin game@(lines, claimedSqs, player, maxP, size) =
--  case callWinner game of
--    Just winner -> winner
--    Nothing -> let possible = map whoWillWin (possibleGames game) 
--               in  if Won player `elem` possible then Won player
--                    else if Tied `elem` possible then Tied else Won ((player `mod` maxP) +1)

--bestMove :: Game -> Maybe Line
--bestMove game@(lines, claimedSqs, player, maxP, size) =
--  case availableMoves game of
--    [] -> Nothing
--    ms -> let possible = (map (\m -> (whoWillWin (makeMove game m), m)) ms)
--      in case lookup (Won player) possible of
--        Just l -> Just l
--        Nothing -> case lookup Tied possible of
--          Just l -> Just l
--          Nothing -> Just $ snd $ head possible
-- want to check winner first, then possible moves

--possibleGames :: Game -> [Game]
--possibleGames g@(lines, sqsP, p, maxp, size) = [makeMove g l | l <- availableMoves g]

--from the persepctive of p (currentPlayer)
-- evaluateGameState :: Game -> PlayerState
-- evaluateGameState g@(lines, sqsP, p, maxp, size)
--     | (fst currentPlayerStats) > (size*size `div` 2) = Winner --this checks if over half of the boxes have been won
--     | (length lines) == 2*size*size+2*size = Tied --this is the number of lines in a game
--     | otherwise = Ongoing
--         where currentPlayerStats = if length (winsPerPerson sqsP) > 0 then (winsPerPerson sqsP) !! (p-1) else (0,0)


testGameC :: Game
testGameC = either error id (readGame "[((0,0),East),((0,1),South),((1,0),South),((1,1),East),((2,1),South),((0,2),East)]\n[]\n1\n2\n2")

testGameB:: Game
testGameB = either error id (readGame "[((0,0),East),((0,0),South),((0,1),East),((0,1),South),((1,0),East),((1,0),South),((1,1),East),((2,0),South),((2,1),South),((0,2),East)]\n[((0,0), 2), ((1,0), 1)]\n1\n2\n2")

testGameA :: Game
testGameA = either error id (readGame "[((0,0),East),((0,0),South),((0,1),East),((0,1),South),((1,0),East),((1,0),South),((1,1),East), ((1,1), South), ((2,0),South),((2,1),South),((0,2),East), ((1,2), East)]\n[((0,0), 2), ((1,0), 1), ((0,1), 2)]\n1\n2\n2")