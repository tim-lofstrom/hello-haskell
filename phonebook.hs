import Data.Map
import qualified Data.Map as Map

prompt = "phonebook>"

perform :: String -> [String] -> State -> IO State
perform "add" (name : number : _) state = pure (insert name number state)
perform "lookup" (name : _) state = do
  print (show state)
  pure state
perform _ args state = do
  print "No such command!"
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
      print "Godbye!"
      pure state
    else do
      newState <- process state (words line)
      program newState

initialState :: State
initialState = Map.empty

main :: IO ()
main = do
  program initialState
  pure ()
