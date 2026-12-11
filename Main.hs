module Main where
import Game
import BoundedDepth
import Show
import Solve
import Control.Monad (when)
import System.Console.GetOpt
import System.Environment
import System.Exit
import PrettyPrint

data Flag = Winner | Depth String | Move String | Help | Verbose | Interactive deriving (Eq, Show)

options :: [OptDescr Flag]
options = [ Option ['w'] ["winner"] (NoArg Winner) "Prints out the best move, without cutoff depth."
          , Option ['d'] ["depth"] (ReqArg Depth "<num>") "Specify <num> as the cutoff depth for the program."
          , Option ['m'] ["move"] (ReqArg Move "<move>") "Make <move> and print the resulting board state."
          , Option ['h'] ["help"] (NoArg Help) "Prints usage information and exits out of the program."
          , Option ['v'] ["verbose"] (NoArg Verbose) "Prints out the best move and its description"
          , Option ['i'] ["interactive"] (NoArg Interactive) "Play against the computer."
          ]


isDepthFlag :: Flag -> Bool
isDepthFlag (Depth _) = True
isDepthFlag _ = False

isMoveFlag :: Flag -> Bool
isMoveFlag (Move _) = True
isMoveFlag _ = False

--isInteractiveFlag :: Flag -> Bool
--isInteractiveFlag (Interactive _) = True
--isInteractiveFlag _ = False

getMove :: [Flag] -> Line
getMove flags = read (last [s | Move s <- flags])

--getInteractive :: [Flag] -> Int
--getInteractive flags = read (last [s | Interactive s <- flags])

--reads as an int
getDepth :: [Flag] -> Int
getDepth flags = read (last [s | Depth s <- flags])

main :: IO ()
main = do
    args <- getArgs
    let (flags, inputs, errors) = getOpt Permute options args
    dispatch flags inputs errors

dispatch :: [Flag] -> [String] -> [String] -> IO ()
dispatch flags inputs errors
    | Help `elem` flags
    || not (null errors) = printHelp errors
    | (length inputs /= 1) = printHelp ["ERROR!!! Single file expected."]
    | Winner `elem` flags = printWinner flags fileName
    | any isDepthFlag flags = printDepth flags fileName
    | any isMoveFlag flags = printMove flags fileName
    | Verbose `elem` flags = printVerbose fileName
    | otherwise = printDefault fileName
    where [fileName] = inputs

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "Show [options] [file]" options)

printWinner :: [Flag] -> FilePath -> IO ()
printWinner flags gf = do
    when (any isDepthFlag flags) $ putStrLn "WARNING! No effect when combined with -d"
    gameFile <- loadGame gf
    case gameFile of
        Left err -> putStrLn $ "ERROR!!! " ++ err
        Right gameFile -> print $ bestMove gameFile

printDepth :: [Flag] -> FilePath -> IO ()
printDepth flags gf = do
    gameFile <- loadGame gf
    case gameFile of
        Left err -> putStrLn $ "ERROR!!! " ++ err
        Right gameFile ->
            case snd (whoMightWinGood gameFile depth) of
                Just move -> print move
                Nothing   -> putStrLn "No moves to perform!"
    where depth = getDepth flags

printMove :: [Flag] -> FilePath -> IO ()
printMove flags gf = do 
    gameFile <- loadGame gf
    case gameFile of
        Left err -> putStrLn $ "ERROR!!! " ++ err
        Right gameFile -> case (makeMove gameFile (case getMove flags of
            ((x, y), dir) -> ((x-1, y-1), dir))) of
          Left err -> print err
          Right game -> print (show game ++ "\n" ++ prettyString game)
                        

{-ok so note: a lot of moves get rated as bad moves because theyre -1. this is because theres a -1 penalty when you
don't perserve your turn, which you simply can't do with sparse dots (eg. in the beginning). so yeah!
-}
printVerbose :: FilePath -> IO ()
printVerbose gf = do
    gameFile <- loadGame gf
    case gameFile of
        Left err -> putStrLn $ "ERROR!!! " ++ err
        Right game ->
            case bestMove game of
                Nothing -> putStrLn "NO VALID MOVES!!!"
                Just topMove -> putStrLn $ show topMove ++ " (" ++ rateMove game topMove ++ ")"

printInteractive :: FilePath -> IO() -- printeractive
{- printInteractive gf = 
    do  
        gameFile <- loadGame gf
        args <- getArgs 
        let (flags, inputs, errors) = getOpt Permute options args
        case gameFile of
            Left err -> putStrLn $ "ERROR!!! " ++ err
            Right gameFile -> case (makeMove gameFile (case getMove flags of 
                    ((x, y), dir) -> ((x-1, y-1), dir))) of
                Left err -> print err
                Right game -> 
                                prettyPrint game -}
    -- how can we recursively call printMove while recieving consecutive moves as flags? 
    -- also, I want to pretty print because it makes playing much easier

printInteractive gf =


rateMove :: Game -> Line -> String
rateMove game@(_, _, _, _, size) line = case (game `makeMove` line) of
                        Left err -> "ERROR!!! " ++ (show err)
                        Right newGame -> auxLabel (rateGame newGame)
                        where winScore  = size * size * 100
                              loseScore = size * size * (-100)

                              auxLabel score
                                  | score == winScore = "Winning Move :D"
                                  | score == loseScore = "Losing Move :C"
                                  | (score == 1) = "Good Move :)"
                                  | (score == (-1)) = "Bad Move :("
                                  | otherwise = "Neutral Move :|"


printDefault :: FilePath -> IO ()
printDefault gf = do
    gameFile <- loadGame gf
    case gameFile of
        Left err -> putStrLn $ "ERROR!!! " ++ err
        Right gameFile -> print (snd $ whoMightWinGood gameFile 5) --5 feels reasonable