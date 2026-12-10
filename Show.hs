module Show where
import Game
import BoundedDepth
import Text.Read
import Data.List
import Control.Exception (try, IOException)
--


readGame :: String -> Either String Game
readGame s = 
    case lines s of
        [lineStr, css, cps, mps, szs] -> do
            lines <- field "lines" lineStr
            claimedSquares <- field "claimed squares" css
            currentPlayer <- field "current player" cps
            maxPlayers <- field "number of players" mps
            size <- field "board size" szs
            validGame (lines, claimedSquares, currentPlayer, maxPlayers, size)
        other -> Left ("Expected 5 lines, got " ++ show (length other))
    where 
        field name string = maybe (Left (" Failed to read " ++ name)) Right (readMaybe string)

validGame :: Game -> Either String Game
validGame g@(lines, claimedSquares, currentPlayer, maxPlayers, size)
    | size <= 0 = Left "Board size must be a positive integer"
    | maxPlayers <= 1 = Left " A game must have at least two players"
    | currentPlayer < 1 || currentPlayer > maxPlayers = Left "Current player must be between 1 and the number of players"
    | not (all (bounded size) lines) = Left "Some lines are out of bounds"
    | length (nub lines) /= length lines = Left "Some lines are repeated"
    | any badSq claimedSquares = Left "Some claimed squares are not valid"
    | otherwise = Right g
    where 
        badSq ((x,y), player) = x < 0 || x >= size || y < 0 || y >= size || player < 1 || player > maxPlayers


--readGame :: String -> Game
--readGame s =
--    case lines s of
--        [lines, claimedSqs, currentPlayer, maxP, size] -> (read lines, read claimedSqs, read currentPlayer, read maxP, read size)
--        _ -> error "[incoherent screaming]"

showGame :: Game -> String
showGame (lines, claimedSqs, currentPlayer, maxP, size) = 
  intercalate "\n" [show lines, show claimedSqs, show currentPlayer, show maxP, show size]

--gtyay :: Game
--gtyay = ([((0,1),East),((0,0),South),((1,0),South)],[],1,2,2)
--writeGame gtyay "testyay.txt"

writeGame :: Game -> FilePath -> IO (Either String ())
writeGame g fp = do
    result <- try (writeFile fp (showGame g)) :: IO (Either IOException ())
    return (either (Left . show) Right result)

loadGame :: FilePath -> IO (Either String Game)
loadGame fp = do
    result <- try (readFile fp) :: IO (Either IOException String)
    return (either (Left . show) readGame result)

--writeGame g fp = writeFile fp (showGame g)

--just story12_b.txt, no need to put "" around it or anything
--

{-
main :: IO ()
main = 
  do args <- getArgs
     let (flags, inputs, errors) = getOpt Permute options args
     dispatch flags inputs errors

dispatch flags inputs errors 
     |  Help `elem` flags 
     || not (null errors)       = printHelp errors
     |  PrintModel `elem` flags = printModel flags inputs 
     | otherwise                = tellFortune flags inputs -}

{-
main :: IO ()
main = do
    putStr "Enter the name of the game file! "
    gameFile <- getLine
    gameToPrint <- loadGame gameFile
    print $ bestMove gameToPrint


loadGame :: FilePath -> IO Game
loadGame ft = do
    content <- readFile ft
    return $ readGame content-}


--a is for a finished game
--b is two moves away from a win; 1 can either tie or lose
--c & d are six moves away but that's just how it goes

--story 20:
--e is a 3x3. player 2 can trigger a chain reaction of square claims with ((1,0),East)
--f plays a losing move at depth of 1-3 and a win at depth 4+
--g is early game