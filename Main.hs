module Main where
import Game
import Show
import Solve

main :: IO ()
main = do
    putStr "Enter the name of the game file! "
    gameFile <- getLine
    res <- loadGame gameFile
    case res of
        Left problem -> putStrLn ("Not able to load game: " ++ problem)
        Right game -> print (bestMove game)
