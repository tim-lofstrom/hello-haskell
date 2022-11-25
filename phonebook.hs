import Data.Map
import qualified Data.Map as Map
import GHC.IO.Handle (hSetBuffering)
import System.IO

prompt = "phonebook>"

myPrint :: Show a => Maybe a -> IO ()
myPrint (Just x) = print x
myPrint n = print n

perform :: String -> [String] -> State -> IO State
perform "add" (name : number : _) state = pure (insert name number state)
perform "lookup" (name : _) state = do myPrint (Map.lookup name state); pure state
perform _ args state = do
  putStrLn "No such command!"
  pure state

process :: State -> [String] -> IO State
process state (command : args) = perform command args state
process state [] = pure state

type State = Map [Char] [Char]

program :: State -> IO State
program state = do
  putStr prompt
  line <- getLine
  if line == "exit"
    then do
      putStrLn "Godbye!"
      pure state
    else do
      newState <- process state (words line)
      program newState

initialState :: State
initialState = Map.empty

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  program initialState
  pure ()
