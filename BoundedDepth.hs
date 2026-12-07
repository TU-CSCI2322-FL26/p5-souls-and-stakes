module BoundedDepth where
import Game
import Data.List
import Data.Maybe (mapMaybe)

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


--does this work. i have no idea if this works. it compiles! but does it work. NASA scientists still unsure
--i mean it works with A and C? at least to some extent????
whoMightWinGood :: Game -> Int -> (Rating, Maybe Line)
whoMightWinGood g@(lines, _, currentPlayer, _, size) cutOff
    | (null possibleMoves) || (callWinner g /= Nothing) = (rateGame g, Nothing) --no more moves or has a decided winner
    | (currentPlayer == 1) = maximize scoredMoves size
    | otherwise = minimize scoredMoves size
    where possibleMoves = availableMoves g
          scoredMoves = [(score (nextG move), Just move) | move <- possibleMoves]
          nextG move = case makeMove g move of
            Right newG -> newG
            Left err -> error (show err) --if it's a gameError display what error it is
          score newG
              | cutOff <= 0 = rateGame newG
              | otherwise   = fst (whoMightWinGood newG (cutOff - 1))

maximize :: (Num a, Ord a) => [(a, b)] -> a -> (a, b)
maximize [] _ = error "cannot have a maximum in an empty list"
maximize [x] _ = x
maximize (x:xs) size = if (fst x >= size * size * 100)
    then x
    else
        if fst x >= fst curr then x else curr
        where curr = maximize xs size

minimize :: (Num a, Ord a) => [(a, b)] -> a -> (a, b)
minimize [] _ = error "cannot have a minimum in an empty list"
minimize [x] _ = x
minimize (x:xs) size = if (fst x <= size * size * (-100))
    then x
    else
        if fst x <= fst curr then x else curr
        where curr = minimize xs size