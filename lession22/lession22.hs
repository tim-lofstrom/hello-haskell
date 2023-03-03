{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Fuse mapM_/map" #-}
import Control.Monad
import System.Environment
import GHC.IO.Handle (hSetBuffering)
import System.IO

exampleMain :: IO ()
exampleMain = do
  vals <- mapM (\_ -> getLine) [1 .. 3]
  mapM_ putStrLn vals

myReplicateM :: Monad m => Int -> m a -> m [a]
myReplicateM n func = mapM (\_ -> func) [1 .. n]

main2 :: IO ()
main2 = do
  args <- getArgs
  mapM_ putStrLn args

main3 :: IO ()
main3 = do
  args <- getArgs
  let linesToRead =
        if length args > 0
          then read (head args)
          else 0 :: Int
  print linesToRead

main4 :: IO ()
main4 = do
  args <- getArgs
  let linesToRead =
        if length args > 0
          then read (head args)
          else 0 :: Int
  numbers <- replicateM linesToRead getLine
  let ints = map read numbers :: [Int]
  print (sum ints)

main5 :: IO ()
main5 = do
  userInput <- getContents
  mapM_ print userInput

reverser :: IO ()
reverser = do
  input <- getContents
  let reversed = reverse input
  putStrLn reversed

toInts :: String -> [Int]
toInts = map read . lines











echo :: String -> String
echo xs = "Echo: " ++ xs

mappa :: String -> [String]
mappa line = map echo (words line)

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  userInput <- getContents
  mapM_ putStrLn $ mappa userInput
  print "Klar"
