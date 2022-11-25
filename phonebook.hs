import Data.Map
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import GHC.IO.Handle (hSetBuffering)
import System.IO

type State = Map [Char] [Char]

prompt :: [Char]
prompt = "phonebook>"

myPrint :: Maybe String -> IO ()
myPrint (Just x) = putStrLn x
myPrint Nothing = pure ()

perform :: String -> [String] -> State -> IO State
perform "add" (name : number : _) state = pure (insert name number state)
perform "lookup" (name : _) state = do myPrint (Map.lookup name state); pure state
perform _ args state = do putStrLn "No such command!"; pure state

process :: State -> [String] -> IO State
process state (command : args) = perform command args state
process state [] = pure state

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
