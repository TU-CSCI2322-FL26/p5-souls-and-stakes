module Game where
  
import Data.Maybe
import Data.List
import Debug.Trace

-- Core Data Types
--story 1: defining data types and whatnot

--lines in the game, mapping from a square to its player, current player, max players, square size
type Game = ([Line], [(Square, Player)], Player, Int, Size)
-- data Game = Game {lines :: [Line], squares :: [(Square, Player)]...}
type Size = Int
type Player = Int
type Corner = (Int, Int)
type Square = Corner --top left corner
type Line = (Corner, Direction)
data Direction = East | South deriving (Read, Show, Eq)
--refractor player to account for this
-- data PlayerState = Winner | Tied | Ongoing deriving (Read, Show, Eq)
data Winner = Tied | Won Player deriving (Read, Show, Eq)

-- example game start for testing
exGameStart, exFillSquareGame :: Game
exGameStart = ([],[], 1, 2, 2)
exLine :: Line
exLine = ((0,0),East)
exFillSquareGame = ([((0,1),East),((0,0),South),((1,0),South)],[],1,2,2)
exSquare :: Square
exSquare = (0,0)
squareOfLines, notSquare :: [Line]
squareOfLines = [((0,1),East),((0,0),South),((1,0),South),exLine]
notSquare = [((0,1),East),((0,0),South),((1,0),South)]

-- size, number of players
newGame :: Int -> Int -> Game
newGame x y 
    |(x > 0 && y > 1) = ([], [], 1, y, x)
    |otherwise = error (message1 ++ message2)
    where message1 = 
            if (x <= 0) 
                then "Board size must be a positive integer. " 
                else ""
          message2 = 
            if (y<=1) 
                then "A game must have at least two players." 
                else ""

--story 2: call winner
--only triggers when length legalMoves == 0
-- it returns 
callWinner :: Game -> Maybe Winner
callWinner (a, filled, b, c, d) = 
    if (isFull (a, filled, b, c, d))
            then if detectTie playerWins 
                then Just Tied --deal with ties at some point
                else Just (Won $ snd (maximum playerWins))
            else Nothing
    where playerWins = winsPerPerson filled

--check whether there are any more legal moves by checking whether all squares are filled.
-- There are size^2 squares.
isFull :: Game -> Bool
isFull (_,claimedSquares,_,_,size) = ((length claimedSquares) == size^2)


winsPerPerson :: [(Square, Player)] -> [(Int, Player)] 
winsPerPerson claimed = map personToSquares playerList
    where playerList = nub [p | (_, p) <- claimed]
          personToSquares x = (length [sq | (sq, pl) <- claimed, pl == x], x)
    
-- Deal with ties
-- Possibly make this a list of winners (who's tied for first)
detectTie :: [(Int, Player)] -> Bool
detectTie lst = length (filter (==bestScore) [x | (x, _) <- lst]) > 1
    where bestScore = fst (maximum lst)


--story 3: making a move

-- ISSUE: Currently, the way we represent the game makes it so we cannot represent the lines that made up the bottom and
-- right borders of the grid. See text message for visual representation. This, as you can imagine, is bad! Need to speak
-- to Dr. Fogarty about this soon.

-- Check if the move was already made
makeMove :: Game -> Line -> Game
makeMove (lines, claimedSqs, currentPlayer, maxP, size) move =
  ((move:lines), (newSquares ++ claimedSqs), nextPlayer, maxP, size)
  where nextPlayer = if newSquares == [] then (currentPlayer `mod` maxP) +1 else currentPlayer
  -- check if there is a new square to give the current player another go.
        newSquares = updateSquares currentPlayer (lines) move

-- we have to decide if there is a player 0. If not, we use nextPlayer = (currentplayer `mod` maxP) +1.
-- otherwise, (currentPlayer + 1) `mod` maxP

updateSquares :: Player -> [Line] -> Line -> [(Square, Player)]
updateSquares player currentLines newLine = newSquares
  where newSquares = case newLine of
                      ((x,y), East)  -> [(s, player) | s <- [(x,y), (x,y-1)], checkSquare s (newLine:currentLines)]
                      ((x,y), South) -> [(s, player) | s <- [(x,y), (x-1,y)], checkSquare s (newLine:currentLines)]

checkSquare :: Square -> [Line] -> Bool
checkSquare square lines = length [ line | line <- lines, partOfSquare square line ] == 4
  where partOfSquare (sx,sy) ((lx,ly), dir) = (sx,sy) == (lx,ly) ||
                                              (sx == lx && sy+1 == ly && dir == East) ||
                                              (sx+1 == lx && sy == ly && dir == South)
-- partsOfSquare return the lines that would make up a square, use subset with that.

--story 4: computes legal moves
--legal moves must be made of a valid square and a direction + must not already be in the game

--2x2
testGame :: Game
testGame = ([], [], 6, 7, 3)
-- Don't call this every time we call checkWinner or makeMove
legalMoves :: Game -> [Line]
legalMoves (_, _, _, _, size) = [line | line <- allLines]
    where allSquares = [(x, y) | x <- [0..size-1], y <- [0..size-1]]
          possibleLines = [(corner, direction) | corner <- allSquares, direction <- [East, South]]
          bottomBorderLines = [((size, y), South) | y <- [0..size-1]]
          rightBorderLines = [((x, size), East) | x <- [0..size-1]]
          allLines = possibleLines ++ bottomBorderLines ++ rightBorderLines

availableMoves :: Game -> [Line]
availableMoves g@(lines, _, _, _, _) = (legalMoves g) \\ lines


--need it for both Solve and Show
readGame :: String -> Game
readGame s =
    case lines s of
        [lines, claimedSqs, currentPlayer, maxP, size] -> (read lines, read claimedSqs, read currentPlayer, read maxP, read size)
        _ -> error "[incoherent screaming]"

--size of the game is a square, so 3x3 means we have squares (0,0) through (2,2)
--so legal moves would be like ((0,0), East), ((0,0), South), etc; aka moves not owned by anyoneanyone